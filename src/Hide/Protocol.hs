-- SPDX-License-Identifier: BSD-2-Clause OR Apache-2.0
{-# LANGUAGE OverloadedStrings #-}
-- |
-- Module      : Hide.Protocol
-- Copyright   : (c) 2026 Edward Kmett
-- License     : BSD-2-Clause OR Apache-2.0
-- Maintainer  : Edward Kmett <ekmett@gmail.com>
-- Stability   : experimental
-- Portability : OverloadedStrings
--
-- Shared input schema, cell-frame compression and transport packet framing.
--
-- Input origin is assigned by the host. Frame compression uses the reconstructed
-- previous screen as its dictionary, regardless of the preceding packet encoding;
-- full-frame and changed-row candidates compete by encoded size. Byte-stream
-- framing is separate from frontend validation of decoded cells.
module Hide.Protocol where

import Data.Aeson (Value(..))
import qualified Data.ByteString as BS
import qualified Codec.Compression.Zlib.Raw as Z
import Control.Exception (evaluate)
import Control.Monad (unless, when)
import Data.Aeson hiding (Value)
import Data.Aeson.Types (Parser, Pair, parseEither)
import Data.Bits ((.&.), shiftR)
import Data.Char (toLower)
import Data.Foldable (toList)
import Data.List (nub)
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Graphics.Vty as V
import System.IO (Handle, hFlush)
import Hide.Accessibility (SemanticAudience(OwnerSemantics), sidebarSemantics, dialogSemantics, menuSemantics, sourceSemantics)
import Hide.GuestAccess
import Hide.Model hiding (Paste)
import qualified Hide.Model as Model
import Hide.Buffer (selectedText)
import Hide.TextStyle
import Hide.Font
import Hide.Render (renderCursor, renderCellRowsAndCanvas)
import Hide.Plugin.Canvas
import qualified Data.ByteString.Base64 as B64
import qualified Data.Vector as Vec
import qualified Hide.Plugin.Menu as Plugin
import Hide.Commands (commandIdentifier)
import Hide.Unicode (Script(..), CellSpan(..), clusterWidth)

data WebInput = Key T.Text [V.Modifier] | Paste T.Text | CommittedText T.Text | CommittedKey Char | PasteReply T.Text T.Text | NativeCut T.Text | Mouse T.Text Int Int Int Int [V.Modifier]
              | ImageControlAction ImageControl ImageAction | Wheel Int Int Int [V.Modifier] | SystemTheme Bool | FocusWindow Int | BrowserCommand Command | MenuCommand Command | ContributedMenu T.Text T.Text Integer | UploadFile T.Text BS.ByteString | Frontend (Maybe Int) Bool | OpenPath FilePath | Resize Int Int | SuspendSession | Blur | Modifiers [V.Modifier] deriving (Eq,Show)

-- | The gesture receipt belongs to the prepared offer, not the later send frame.
fileExportHeader :: FileExport -> Value
fileExportHeader (ExportFileCopy name _ row view)=object
  ["type" .= ("download"::T.Text),"purpose" .= ("file-export"::T.Text),"name" .= name,
   "row" .= [left row,top row,width row,height row],"view" .= view]

-- | The requested read has one required, bounded host-issued identity.
parseClipboardRequest :: Value -> Parser T.Text
parseClipboardRequest=withObject "clipboard request" $ \o->do
  token<-o .: "request"
  unless (validClipboardRequest token) (fail "Invalid clipboard request identity")
  pure token

validClipboardRequest :: T.Text -> Bool
validClipboardRequest token=T.length token==48 && T.all (`elem` ("0123456789abcdef"::String)) token

-- | Native/TUI requested reads use the same distinct reply schema and bounds.
-- Direct user paste retains its ordinary input packet and has no receipt.
clipboardReplyInput :: T.Text -> T.Text -> Maybe Value
clipboardReplyInput token text
  | validClipboardRequest token && T.length text<=1048576=Just (object ["type" .= ("paste-reply"::T.Text),"request" .= token,"text" .= text])
  | otherwise=Nothing

-- | Validate an input packet and its bounds. Upload metadata starts with an empty
-- payload that transport code fills from the following binary packet.
parseInput :: Value -> Parser WebInput
parseInput = withObject "browser event" $ \o -> do
  kind <- o .: "type" :: Parser T.Text
  let mods = do
        values <- o .:? "mods" .!= [] :: Parser [T.Text]
        traverse (\v -> case v of "shift" -> pure V.MShift; "ctrl" -> pure V.MCtrl; "alt" -> pure V.MAlt; "cmd" -> pure V.MMeta; _ -> fail "Unknown modifier") values
  case kind of
    "menu" -> do
      name <- o .: "command"
      generation <- o .:? "generation" :: Parser (Maybe Int)
      case generation of
        Nothing -> maybe (fail "Unknown menu command") (pure . MenuCommand) (lookup name protocolMenuCommands)
        Just value -> do
          registry <- o .: "registry"
          unless (not (T.null name) && T.length name<=128 && T.all (>= ' ') name && value>0 && toInteger value<=9007199254740991 &&
            T.length registry==48 && T.all (`elem` ("0123456789abcdef"::String)) registry) (fail "Invalid contributed menu lifetime")
          pure (ContributedMenu name registry (toInteger value))
    "canvas-action" -> uncurry ImageControlAction <$> parseImageActionPacket (Object o)
    "focus-window" -> do
      ident<-o .: "id"
      unless (ident>0 && ident<=2147483647) (fail "Invalid window identity")
      pure (FocusWindow ident)
    "theme" -> SystemTheme <$> o .: "dark"
    "command" -> do
      name <- o .: "command"
      maybe (fail "Unknown browser command") (pure . BrowserCommand) (lookup (name::T.Text) protocolBrowserCommands)
    "upload" -> do
      name <- o .: "name"
      unless (not (T.null name) && T.length name<=255 && T.all (\c -> c>=' ' && c/='/' && c/='\\') name && name/="." && name/="..") (fail "Invalid filename")
      pure (UploadFile name BS.empty)
    "key" -> do
      key <- o .: "key"
      unless (T.length key<=24) (fail "Invalid key")
      Key key <$> mods
    "paste-reply" -> do
      request<-o .: "request"
      text<-o .: "text"
      unless (validClipboardRequest request && T.length text<=1048576) (fail "Invalid requested paste reply")
      pure (PasteReply request text)
    "native-cut" -> do
      receipt<-o .: "receipt"
      unless (validClipboardRequest receipt) (fail "Invalid native cut receipt")
      pure (NativeCut receipt)
    "text-input" -> do
      text <- o .: "text"
      asKey <- o .:? "asKey" .!= False
      if asKey then case T.uncons text of
        Just (ch,rest) | T.null rest -> pure (CommittedKey ch)
        _ -> fail "Expected one committed key"
      else do
        unless (T.length text<=1048576) (fail "Committed text too large")
        pure (CommittedText text)
    "paste" -> do
      text <- o .: "text"
      unless (T.length text<=1048576) (fail "Paste too large")
      pure (Paste text)
    "frontend" -> do
      mode <- o .:? "mode"
      unless (maybe True (`elem` [3,259]) mode) (fail "Invalid screen mode")
      Frontend mode <$> o .:? "mac" .!= False
    "open" -> do
      path <- o .: "path"
      unless (not (null path) && length path<=8192 && all (>=' ') path) (fail "Invalid file path")
      pure (OpenPath path)
    "resize" -> do
      w <- o .: "width"; h <- o .: "height"
      unless (w>=40 && w<=512 && h>=12 && h<=256) (fail "Invalid dimensions")
      pure (Resize w h)
    "mouse" -> do
      action <- o .: "action"; x <- o .: "x"; y <- o .: "y"
      button <- o .:? "button" .!= 0; clicks <- o .:? "clicks" .!= 1
      unless (action `elem` ["down","up","move","wheel-up","wheel-down"] && x>=(-1) && x<512 && y>=(-1) && y<256 && (button>=0 || action=="up" && button==(-1)) && button<=2 && clicks>=0 && clicks<=3) (fail "Invalid mouse event")
      steps <- o .:? "steps" .!= 1
      unless (steps>=1 && steps<=256) (fail "Invalid wheel distance")
      if action `elem` ["wheel-up","wheel-down"] && steps/=1
        then Wheel x y (if action=="wheel-up" then steps else -steps) <$> mods
        else Mouse action x y button clicks <$> mods
    "suspend" -> pure SuspendSession
    "blur" -> pure Blur
    "modifiers" -> Modifiers <$> mods
    _ -> fail "Unknown event"

-- | Ordinary human input is a pure model transition.
applyInput :: WebInput -> Desktop -> (Desktop,[Effect])
applyInput input d
  | maskedDialogSelection d
  , fst (clipboardExport next)/=fst (clipboardExport d) || any clipboardWrite effects=(d,[])
  | otherwise=result
  where
    result@(next,effects)=applyInputUnchecked input d
    -- The model's clipboard serial covers both mapped and fallback shortcuts,
    -- including Cut's field edit. Only inspect the intent, never its text.
    clipboardWrite WriteBrowserClipboard{}=True
    clipboardWrite _=False

maskedDialogSelection :: Desktop -> Bool
maskedDialogSelection d=streamerMode d && case dialog d of
  Just dg | field:_<-drop (focus dg) (fields dg)->privateDialogField d dg field
  _->False

-- | Apply host-attributed agent input with policy refusals. The host brackets
-- the whole batch with beginGuestInput/endGuestInput under desktop serialization.
-- Identity validation is shallow IO and finishes before effects are dispatched.
-- Origin is assigned by the host, never parsed from JSON.
applyGuestInput :: WebInput -> Desktop -> IO (Either T.Text (Desktop,[Effect]))
applyGuestInput input d
  | not allowed = pure (Left "This editor control requires human input.")
  | otherwise = do
      valid<-guestTransitionAllowed d updated effects
      pure (if valid then Right (updated,effects) else Left "This editor action requires human input.")
  where
    (updated,rawEffects)=applyInputUnchecked input d
    effects=map (\effect->case effect of InvokeMenu reference _ target->InvokeMenu reference Plugin.AgentMenu target; LoadTree request _->LoadTree request Plugin.AgentMenu; InvokeTree trace reference _->InvokeTree trace reference Plugin.AgentMenu; OpenFile _ path->OpenFile Plugin.AgentMenu path; OpenChoice _ base name pattern->OpenChoice Plugin.AgentMenu base name pattern; _->effect) rawEffects
    allowed=not (guestModalBlocked d) && case input of
      Key name mods -> maybe False (\key->guestKeyAllowed d key mods) (inputKey name mods)
      Paste _ -> guestKeyboardAllowed d
      CommittedText _ -> guestKeyboardAllowed d
      CommittedKey ch -> guestKeyAllowed d (V.KChar ch) []
      Mouse _ x y _ _ _ -> pointerAllowedAt d x y
      Wheel x y _ _ -> pointerAllowedAt d x y
      Blur -> True
      Modifiers _ -> guestKeyboardAllowed d
      BrowserCommand cmd -> guestKeyboardAllowed d && guestCommandAllowedIn d cmd
      MenuCommand cmd -> guestKeyboardAllowed d && guestCommandAllowedIn d cmd
      ContributedMenu name epoch generation -> guestKeyboardAllowed d && maybe False (guestCommandAllowedIn d) (contributedCommand name epoch generation d)
      _ -> False

applyInputUnchecked :: WebInput -> Desktop -> (Desktop,[Effect])
applyInputUnchecked input d = case input of
  SuspendSession -> (d,[]) -- The session owner checkpoints and stops, not the UI model.
  ImageControlAction target action -> (applyImageAction target action d,[])
  FocusWindow ident -> (activateEditorWindow ident d,[])
  SystemTheme value -> (d {systemDark=value},[])
  BrowserCommand cmd | dialogCommandAllowed cmd d ->
    let (next,effects)=runCommand cmd d {browserFrontend=True}
    in (next {browserFrontend=browserFrontend d},effects)
  BrowserCommand cmd | dialog d/=Nothing -> (d,[WriteBrowserClipboard "" | cmd `elem` [Copy,Cut]])
                     | menuCommandAvailable d cmd -> runCommand cmd d
                     | otherwise -> (d,[])
  MenuCommand cmd | menuCommandAvailable d cmd -> runCommand cmd d
  MenuCommand _ -> (d,[])
  ContributedMenu name epoch generation -> case contributedCommand name epoch generation d of
    Just cmd | menuCommandAvailable d cmd -> runCommand cmd d
    _ -> (d {status="Menu action is stale or unavailable."},[])
  UploadFile name bytes -> (d,[OpenFileBytes name bytes])
  Key name mods -> maybe (d,[]) (\key -> handleEvent (V.EvKey key mods) d) (inputKey name mods)
  PasteReply _ _ -> (d,[]) -- Only the serialized human owner can consume a receipt.
  NativeCut _ -> (d,[])
  Paste text -> handleEvent (V.EvPaste (TE.encodeUtf8 text)) d
  CommittedText text | vimSourceMode d/=Just VimNormal -> handleEvent (V.EvPaste (TE.encodeUtf8 text)) d
  CommittedKey ch | vimSourceMode d/=Just VimNormal -> handleEvent (V.EvKey (V.KChar ch) []) d
  CommittedText _ -> (d,[])
  CommittedKey _ -> (d,[])
  Frontend mode mac -> (d {videoMode=mode,nativeMac=mac && mode/=Nothing},[])
  OpenPath path -> (d,[OpenFile Plugin.HumanMenu path])
  Resize w h -> handleEvent (V.EvResize w h) d
  Blur -> let (released,effects)=cancelTerminalDrag d
              (blurred,hoverEffects)=hoverAt (-1) (-1) released {drag=Nothing,dragOriginal=Nothing,dragTabs=Nothing,tabDropTarget=Nothing,prefix=Nothing,buttonPressed=Nothing,heldModifiers=[],pendingFileExport=(fst (pendingFileExport d)+1,Nothing)}
          in (blurred,effects++hoverEffects)
  Modifiers mods -> (d {heldModifiers=mods},[])
  Wheel x y steps mods -> wheelEvent x y steps mods d
  Mouse action x y button clicks mods -> case action of
    "move" -> mouseMotion x y mods d
    "down" | button==0 && clicks>=2 && (V.MShift `elem` mods || not (terminalMouseAt x y d)) -> handleDoubleClick x y d
           | otherwise -> handleEvent (V.EvMouseDown x y (case button of 2->V.BRight; 1->V.BMiddle; _->V.BLeft) mods) d
    "up" -> handleEvent (V.EvMouseUp x y (case button of -1->Nothing; 2->Just V.BRight; 1->Just V.BMiddle; _->Just V.BLeft)) d {heldModifiers=mods}
    "wheel-up" -> handleEvent (V.EvMouseDown x y V.BScrollUp mods) d
    "wheel-down" -> handleEvent (V.EvMouseDown x y V.BScrollDown mods) d
    _ -> (d,[])

inputKey :: T.Text -> [V.Modifier] -> Maybe V.Key
inputKey name keyMods = case T.unpack name of
  [ch] -> Just (V.KChar (if V.MCtrl `elem` keyMods || V.MAlt `elem` keyMods then toLower ch else ch))
  _ -> lookup name ([ ("F"<>T.pack (show n),V.KFun n) | n<-[1..24]] ++
    [("ArrowUp",V.KUp),("ArrowDown",V.KDown),("ArrowLeft",V.KLeft),("ArrowRight",V.KRight),
     ("Home",V.KHome),("End",V.KEnd),("PageUp",V.KPageUp),("PageDown",V.KPageDown),
     ("Enter",V.KEnter),("Escape",V.KEsc),("Backspace",V.KBS),("Delete",V.KDel),
     ("Insert",V.KIns),("Tab",if V.MShift `elem` keyMods then V.KBackTab else V.KChar '\t')])

-- Complete row-major snapshots feed DEFLATE in a stable order, refreshing its
-- history with unchanged cells as well as edits. No application-level move search.
frameRows :: Desktop -> [Value]
frameRows=fst . frameRowsAndCanvas

-- | Share the compositor result: ownership and text come from the same pass.
frameRowsAndCanvas :: Desktop -> ([Value],CanvasScene)
frameRowsAndCanvas d=let (rows,scene)=renderCellRowsAndCanvas d in (encodeCellRows rows,scene)

encodeCellRows :: Vec.Vector (Vec.Vector CellSpan) -> [Value]
encodeCellRows rows = map (toJSON . spans 0 . toList) (toList rows)
  where
    spans _ []=[]
    spans x (cell:rest)=
      let (a,width,run)=case cell of
            CellText paint text -> (paint,T.length text,String text)
            CellGlyph paint text full start visible -> (paint,visible,toJSON (text,full,full/=clusterWidth text,start,visible))
            CellScript paint text natural script -> (paint,1,toJSON (text,natural,case script of Superscript -> "sup"::T.Text; Subscript -> "sub"))
          style=textStyleFromAttr a
      in toJSON (x,textForeground style,textBackground style,textFlags style,[run]):spans (x+width) rest

-- Both encodings use the reconstructed previous screen, never the previous
-- packet, as their dictionary. Screen rows contain only arrays, bounded integer
-- coordinates/colors, and Unicode strings: JSON.stringify reproduces this encoding.
frameDictionary :: [Value] -> BS.ByteString
frameDictionary rows = let bytes=BL.toStrict (encode rows)
                       in BS.drop (max 0 (BS.length bytes-32768)) bytes

frameCandidates :: Bool -> [Value] -> [Value] -> [Pair] -> [BL.ByteString]
frameCandidates reset old rows metadata =
  [packet (if reset then 0 else 1) allRows] ++ [packet 2 changed | not reset]
  where
    allRows=zip [0::Int ..] rows
    changed=[(y,r) | ((y,r),previous)<-zip allRows (map Just old++repeat Nothing), Just r/=previous]
    params=Z.defaultCompressParams {Z.compressLevel=Z.compressionLevel 8,
      Z.compressDictionary=if reset then Nothing else Just (frameDictionary old)}
    packet tag selected=BL.cons tag (Z.compressWith params (encode (object
      (["type" .= ("frame"::T.Text),"reset" .= reset,
        "rows" .= selected]++metadata))))

-- | Choose a compressed representation against the reconstructed previous frame.
framePacket :: Bool -> [Value] -> [Value] -> [Pair] -> BL.ByteString
framePacket reset old rows metadata = foldl1 smaller (frameCandidates reset old rows metadata)
  where smaller a b=if BL.length b<BL.length a then b else a

webDirty :: Desktop -> Bool
webDirty d = any documentModified (M.elems (buffers d)) || conversationHasDraft d


protocolVersion :: Int
protocolVersion = 1

protocolCommands :: [Command]
protocolCommands = [cmd | (_,_,items)<-menus, MenuItem _ _ cmd<-items]

-- Only named menu actions are remotely invocable through this route; no
-- arbitrary Read input and no positional command identities.
protocolMenuCommands :: [(T.Text,Command)]
protocolMenuCommands = [(name,cmd) | cmd<-nub protocolCommands, cmd/=Help, Just name<-[commandIdentifier cmd]]

-- Browser-owned clipboard/search shortcuts use the same identities as menus.
protocolBrowserCommands :: [(T.Text,Command)]
protocolBrowserCommands = [(name,cmd) | cmd<-[Quit,Model.Paste,Download,Copy,Cut,SelectAll,Undo,Redo,Find,Replace,Conversation,AgentNew,FindNext,FindPrevious], Just name<-[commandIdentifier cmd]]

editableDialogField :: Desktop -> Maybe Field
editableDialogField d=case dialog d of
  Just dg | field@TextArea{}:_<-drop (focus dg) (fields dg),editableArea field,
    not (maskedDialogSelection d) -> Just field
  _ -> Nothing

-- | Connection-local residency records only immutable identities and sent offsets.
-- Resource payloads remain in the current scene, never in this transfer state.
data CanvasSender = CanvasSender !T.Text !(M.Map T.Text Int)

canvasReset :: T.Text -> Value
canvasReset epoch=object ["type" .= ("canvas-reset"::T.Text),"epoch" .= epoch]

canvasMetadata :: T.Text -> Int -> CanvasScene -> Pair
canvasMetadata epoch columns scene="canvas" .= object
  ["epoch" .= epoch,"mask" .= TE.decodeUtf8 (B64.encode (canvasMask scene)),
   "surfaces" .= [object ["id" .= canvasId surface,"slot" .= canvasSlot surface,
     "resource" .= imageResourceId (canvasImage surface),"rect" .= canvasRect surface,
     "target" .= canvasTarget surface,"name" .= canvasName surface,"description" .= canvasDescription surface,
     "controls" .= canvasControls visible surface]
     | surface<-canvasSurfaces scene]]
  where visible=canvasVisibleCells scene columns

-- | Send at most one 256 KiB chunk after the current interactive frame. Release
-- obsolete resources first; a late chunk cannot survive removal from this scene.
canvasTransfer :: CanvasSender -> CanvasScene -> (CanvasSender,[WirePacket],Bool)
canvasTransfer (CanvasSender epoch resident) scene=(CanvasSender epoch next,retired++packets,pending)
  where
    images=M.fromList [(imageResourceId image,image) | surface<-canvasSurfaces scene,let image=canvasImage surface]
    retained=M.intersection resident images
    retired=[JsonPacket (control "canvas-release" ["id" .= ident]) | ident<-M.keys (resident `M.difference` images)]
    unfinished=[(ident,image,offset) | (ident,image)<-M.toAscList images,
      Just offset<-[M.lookup ident retained],offset<BS.length (imageRGBA image)]++
      [(ident,image,0) | (ident,image)<-M.toAscList images,M.notMember ident retained]
    (next,packets)=case unfinished of
      []->(retained,[])
      (ident,image,offset):_->
        let bytes=imageRGBA image
            chunk=BS.take 262144 (BS.drop offset bytes)
            begin=[JsonPacket (control "canvas-resource" ["id" .= ident,"width" .= imageWidth image,
              "height" .= imageHeight image,"bytes" .= BS.length bytes]) | M.notMember ident retained]
        in (M.insert ident (offset+BS.length chunk) retained,begin++
          [JsonPacket (control "canvas-chunk" ["id" .= ident,"offset" .= offset,"length" .= BS.length chunk]),BinaryPacket chunk])
    pending=any (\(ident,image)->M.findWithDefault 0 ident next<BS.length (imageRGBA image)) (M.toList images)
    control kind fields=object (["type" .= (kind::T.Text),"epoch" .= epoch]++fields)

frameMetadata :: FilePath -> Desktop -> [Pair]
frameMetadata cwd d =
  ["title" .= applicationTitle cwd d,"size" .= screenSize d,"mode" .= videoMode d,
   "dirty" .= webDirty d,"cursor" .= cursor,"blink" .= blinkCursor d,
   "crt" .= crtFilter d,"pixelated" .= pixelateUnicode d,"hapticFeedback" .= hapticFeedback d,
   "selection" .= clipboardSelection,
   "terminal" .= (activeTerminal d/=Nothing && dialog d==Nothing && menu d==Nothing),
   "wordstar" .= wordStar d,"fileExportView" .= fileExportView d,
   "semanticSidebar" .= sidebarSemantics OwnerSemantics d,
   "semanticDialog" .= dialogSemantics OwnerSemantics d,
   "semanticMenu" .= menuSemantics OwnerSemantics d,
   "semanticSource" .= sourceSemantics OwnerSemantics d,
   "bindingsActive" .= (bindingInputAvailable d && maybe False (const True) (effectiveBindings d)),
   "bindings" .= (focusedBindingChords d),
   "editorWindows" .= [object ["id" .= ident,"title" .= title,"selected" .= selected,"enabled" .= enabled] | (ident,title,selected,enabled)<-editorWindowEntries d],
   "menuState" .= [(ident,menuCommandAvailable d cmd) | (ident,cmd)<-protocolMenuCommands],
   "menuContributions" .= [object ["id" .= Plugin.menuName reference,"registry" .= Plugin.menuEpoch reference,"generation" .= Plugin.menuGeneration reference,
      "slot" .= Plugin.menuSlot item,"group" .= Plugin.menuGroup item,"order" .= Plugin.menuOrder item,
      "title" .= Plugin.menuTitle item,"key" .= menuShortcut d (MenuItem (Plugin.menuTitle item) (Plugin.menuKey item) (contributionCommand d item)),"enabled" .= menuCommandAvailable d (contributionCommand d item)]
      | item<-contributedMenus d,let reference=Plugin.menuReference item]]
  where
    cursor=case renderCursor d of V.Cursor x y -> Just (x,y); _ -> Nothing
    clipboardSelection=case editableDialogField d of
      Just (TextArea _ True b sel _ _) -> selectedText sel b
      _ | dialog d==Nothing
        , not (streamerMode d && (maybe False (Model.privateDocument d) (activeDocument d) ||
            maybe False (privatePreparedWindow d) (activePluginWindow d)))
        , (copied,[])<-runCommand Copy d {browserFrontend=False}
        , fst (clipboardExport copied)/=fst (clipboardExport d) -> clipboard copied
      _ -> ""

assetsPacket :: Font -> Double -> Value
assetsPacket font scale = object ["type" .= ("assets"::T.Text),"version" .= protocolVersion,"scale" .= scale,"menuCommands" .= map fst protocolMenuCommands,
  "glyphs" .= [(T.singleton c,glyphWidth g,glyphRows g) | (c,g)<-bitmapAtlas font]]

maxPacketSize :: Int
maxPacketSize = 16777217

-- | Write four-byte big-endian length, kind byte and payload.
-- The length includes the kind byte, making arbitrary binary data unambiguous.
-- Concurrent writers must provide external serialization.
writePacket :: Handle -> WirePacket -> IO ()
writePacket h packet = do
  let bytes=case packet of JsonPacket value -> BS.cons 0 (BL.toStrict (encode value)); BinaryPacket value -> BS.cons 1 value
      n=BS.length bytes
  unless (n<=maxPacketSize) (ioError (userError "Remote packet exceeds 16 MiB"))
  BS.hPut h (BS.pack [fromIntegral (n `shiftR` shift .&. 255) | shift<-[24,16,8,0]])
  BS.hPut h bytes
  hFlush h

-- | Read one framed packet. Clean boundary EOF is Nothing; truncation or an
-- invalid packet kind fails.
readPacket :: Handle -> IO (Maybe WirePacket)
readPacket h = readPacketWith (BS.hGet h)

-- | Read one packet with the transport owner's chunk reader. For each positive
-- requested count, the reader returns at most that many bytes; an empty chunk
-- means EOF. Arbitrary short chunks preserve the same framing and size limits
-- as 'readPacket'. The caller serializes reads for the entire packet.
readPacketWith :: (Int -> IO BS.ByteString) -> IO (Maybe WirePacket)
readPacketWith receive = do
  header<-exact 4
  if BS.null header then pure Nothing else do
    unless (BS.length header==4) (bad "Truncated remote packet header")
    let n=BS.foldl' (\a b->a*256+fromIntegral b) (0::Integer) header
    unless (n>=1 && n<=fromIntegral maxPacketSize) (bad "Invalid remote packet length")
    bytes<-exact (fromIntegral n)
    unless (BS.length bytes==fromIntegral n) (bad "Truncated remote packet")
    case BS.uncons bytes of
      Just (0,payload) -> Just . JsonPacket <$> either (bad . ("Invalid remote JSON: "++)) pure (eitherDecodeStrict' payload)
      Just (1,payload) -> pure (Just (BinaryPacket payload))
      _ -> bad "Unknown remote packet kind"
  where
    bad = ioError . userError
    exact count = go count []
    go 0 chunks = pure (BS.concat (reverse chunks))
    go n chunks = do
      chunk<-receive n
      if BS.null chunk then pure (BS.concat (reverse chunks)) else go (n-BS.length chunk) (chunk:chunks)

-- | Reconstruct a bounded frame and validate row indices/completeness.
-- Native/frontend cell validation remains a separate boundary. Seed the raw
-- DEFLATE dictionary with a prepended stored block of previous-screen bytes,
-- then discard that prefix from the decompressed output.
decodeFrame :: [Value] -> BS.ByteString -> IO (Value,[Value])
decodeFrame old packet = do
  (tag,compressed)<-maybe (bad "Empty display packet") pure (BS.uncons packet)
  unless (tag<=2) (bad "Unknown display encoding")
  when (tag/=0 && null old) (bad "Display update has no previous frame")
  let dictionary=if tag==0 then BS.empty else frameDictionary old
      n=BS.length dictionary
      prefix=BL.pack (map fromIntegral [0,n .&. 255,n `shiftR` 8,(65535-n) .&. 255,(65535-n) `shiftR` 8])<>BL.fromStrict dictionary
      decoded=BL.take (67108864+1) (BL.drop (fromIntegral n) (Z.decompress (prefix<>BL.fromStrict compressed)))
  count<-evaluate (BL.length decoded)
  unless (count<=67108864) (bad "Display frame exceeds 64 MiB")
  value<-either (bad . ("Invalid display JSON: "++)) pure (eitherDecodeStrict (BL.toStrict decoded))
  rowPairs<-either bad pure (parseEither (withObject "frame" (\o -> o .: "rows")) value :: Either String [(Int,Value)])
  unless (all (\(y,_)->y>=0 && y<256) rowPairs && length rowPairs==M.size (M.fromList rowPairs)) (bad "Invalid display row indices")
  let rows=M.union (M.fromList rowPairs) (if tag==2 then M.fromList (zip [0..] old) else M.empty)
  unless (not (M.null rows) && M.keys rows==[0..M.size rows-1]) (bad "Incomplete display frame")
  pure (value,M.elems rows)
  where bad=ioError . userError

data WirePacket = JsonPacket Value | BinaryPacket BS.ByteString deriving (Eq,Show)
