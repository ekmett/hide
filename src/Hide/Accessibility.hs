-- SPDX-License-Identifier: BSD-2-Clause OR Apache-2.0
{-# LANGUAGE OverloadedStrings #-}
-- |
-- Module      : Hide.Accessibility
-- Copyright   : (c) 2026 Edward Kmett
-- License     : BSD-2-Clause OR Apache-2.0
-- Maintainer  : Edward Kmett <ekmett@gmail.com>
-- Stability   : experimental
-- Portability : OverloadedStrings
--
-- Read-only sidebar, modal and source semantics from current host presentation. A complete
-- bounded projection accompanies a frame; it adds no action authority and never
-- reads unrelated document payloads. Resource annotations enter central privacy policy but
-- are never serialized.
module Hide.Accessibility
  ( SemanticAudience(..)
  , sidebarSemantics
  , menuSemantics
  , dialogSemantics
  , sourceSemantics
  ) where

import Data.Aeson (Value, object, (.=))
import qualified Data.IntMap.Strict as IM
import qualified Data.List as List (foldl',sortOn,mapAccumL)
import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import qualified Data.Sequence as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Unsafe as TU
import qualified Data.Vector as V
import Hide.GuestAccess (protectedFilePath,privateDialogFieldWith,readableAtWith,streamerReadableAtWith)
import Hide.Model (Desktop(..), Dialog(..), Field(..), Purpose(..), Rect(..), problemsHeight, treeContentRows,
  Command(..),MenuItem(..),menus,menuLayoutFor,menuCommandAvailable,
  dialogRect,fieldRects,fileListRows,buttonRects,textAreaRect,openComboBox,comboBoxRect,inside,
  Document(..),Window(..),activeWindow,windowFocused,bufferId,windowDocument,
  syntaxDocument,windowPresentation,windowTitle,windowContentRows,windowTextPosition,treeWidthOf,privateDocument,privateFilePaths)
import Hide.Commands (commandIdentifier)
import qualified Hide.Plugin.Menu as Menu
import Hide.BufferView (BufferView(..))
import qualified Hide.Buffer as Buffer
import Hide.Buffer (caret,displayColumn,bufferContent,contentSourceLinesFrom,sourceLineWindow,sourceLineLength)
import Hide.Browser (Entry(..))
import Hide.Unicode (DisplayItem,itemScalarCount,itemOverflow,displayItems,itemDisplayText,itemSourceText,itemWidth,sourceItemAdvance)
import Data.Char (isControl)
import Hide.Plugin.Tree
import Hide.Sidebar
import qualified Hide.TextLayout as Layout

-- | Owner display metadata follows streamer mode. Agent screen metadata always
-- applies the same centralized protected-path policy, independently of that mode.
data SemanticAudience = OwnerSemantics | GuestSemantics deriving (Eq,Show)

-- | /O(v * h * log n)/ with at most 256 viewport rows, 65 ancestors per row and
-- 512 emitted nodes, including the host root. IDs survive viewport/selection
-- changes and expire with their actual provider registration/pane lifetime. Private ancestry
-- is omitted as a whole; covered sidebars publish an empty projection.
--
-- Revision tracks provider metadata, while layout also tracks selection, focus
-- and geometry. Consumers replace the complete field whenever it arrives: equal
-- revisions do not imply equal layout or privacy. Offscreen ancestors carry no
-- bounds; there is no offscreen-read API or callable semantic action.
sidebarSemantics :: SemanticAudience -> Desktop -> Value
sidebarSemantics audience d=case sideTree d of
  Nothing->snapshot 0 [cols,rows,0,0,0,0,bottom] 0 0 0 []
  Just tree
    | covered || listWidth<=0 || visible<=0->snapshot (revision tree) (layout tree) 0 0 0 []
    | otherwise->snapshot (revision tree) (layout tree) start visible (M.size (treeRows tree))
        (host tree:map (node tree) (List.sortOn (stateAddress . snd) (M.toList accepted)))
    where
      start=max 0 (treeScroll tree)
      visible=min 256 (min (max 0 (rows-2-bottom)) (treeContentRows d))
      listWidth=max 0 (min (cols-1) (treeWidth tree-if treeFocused tree then 3 else 2))
      listing=visibleRows start visible tree
      positions=M.fromList [(key,(index,2+index-start)) | (index,row)<-listing,NodeRow key<-[rowKey row]]
      -- Check only prepared ancestry for viewport rows. Whole-tree equality or
      -- scans would read unrelated payloads and lose the viewport bound.
      accepted=List.foldl' (include tree) M.empty (map (keyOf . rowHit . snd) listing)
      include current retained key=case reverse (hitTrace key current) of
        []->retained
        trace@(top:_)
          | not (maybe False ((==Nothing) . stateParent) (nodeAt top current))->retained
          | otherwise->case traverse (\hit->(,) (keyOf hit) <$> nodeAt hit current) trace of
              Just chain | all (\(_,state)->allowed (stateInfo state) && maybe True (allowed . rowInfo) (M.lookup (stateAddress state) (treeRows current))) chain,
                let combined=M.union retained (M.fromList chain),M.size combined<=511->combined
              _->retained
      privatePath=protectedFilePath (privateFilePaths d)
      allowed info=not maskPrivate || maybe True (not . privatePath) (infoResource info)
      maskPrivate=audience==GuestSemantics || streamerMode d
      host current=object
        ["id" .= (["sidebar"]::[Text]),"parent" .= (Nothing::Maybe [Text]),"role" .= ("tree"::Text),
         "name" .= ("Sidebar"::Text),"bounds" .= ([1,2,listWidth,visible]::[Int]),
         "selected" .= False,"focused" .= treeFocused current,"expanded" .= (Nothing::Maybe Bool),
         "loading" .= False,"childrenKnown" .= S.length (treeRoots current),"moreChildren" .= False,
         "index" .= (Nothing::Maybe Int),"generation" .= (0::Int),
         "level" .= (0::Int),"posInSet" .= (0::Int),"setSize" .= S.length (treeRoots current)]
      node current (key,state)=object
        ["id" .= identity current key state,"parent" .= Just (maybe ["sidebar"] parentIdentity (stateParent state)),
         "role" .= ("treeitem"::Text),"name" .= infoLabel info,
         "bounds" .= fmap (\(_,y)->[1,y,listWidth,1]) position,
         "selected" .= selected,"focused" .= (selected && treeFocused current),
         "expanded" .= (if infoBranch info then Just (maybe (stateExpanded state) rowExpanded cached) else Nothing),
         "loading" .= (case stateLoad state of Loading{}->True; _->False),
         "childrenKnown" .= S.length (stateChildren state),"moreChildren" .= incomplete state,
         "index" .= M.lookupIndex (stateAddress state) (treeRows current),
         "generation" .= safeInteger (stateGeneration state),
         "level" .= length address,"posInSet" .= (case reverse address of i:_->i+1; _->1),
         "setSize" .= siblingCount current state]
        where
          parentIdentity parent=case M.lookup parent (treeNodes current) of
            Just value->identity current parent value
            Nothing->["sidebar"]
          position=M.lookup key positions
          selected=maybe False ((==treeSelected current) . fst) position
          cached=M.lookup (stateAddress state) (treeRows current)
          info=maybe (stateInfo state) rowInfo cached
          address=take 65 (stateAddress state)
  where
    (cols,rows)=screenSize d
    bottom=problemsHeight d
    covered=isJust (dialog d) || isJust (menu d) || isJust (contextMenu d)
    revision=safeInteger . treeRevision
    layout tree=[cols,rows,treeWidth tree,treeScroll tree,treeSelected tree,if treeFocused tree then 1 else 0,bottom]
    snapshot :: Integer -> [Int] -> Int -> Int -> Int -> [Value] -> Value
    snapshot rev geometry start count total nodes=object
      ["revision" .= rev,"layout" .= geometry,"visibleStart" .= start,"visibleCount" .= count,
       "logicalRows" .= total,"readOnly" .= True,"nodes" .= nodes]
    identity tree (NodeKey ref _) state=["tree",treeIdentity ref,T.pack (show (treeEpoch tree))<>"."<>T.pack (show (stateWireId state))]
    incomplete state=case stateLoad state of Loaded Nothing->False; _->infoBranch (stateInfo state)
    siblingCount tree _ | treeProjectionRevision tree/=treeRevision tree= -1
    siblingCount tree state=case stateParent state of
      Nothing->S.length (treeRoots tree)
      Just parent->case M.lookup parent (treeNodes tree) of
        Just node | Loaded Nothing<-stateLoad node->S.length (stateChildren node)
        _-> -1
    safeInteger :: Integer -> Integer
    safeInteger value=max 0 (min 9007199254740991 value)

-- | A complete, read-only projection of the current modal. Structural IDs use
-- field/option indices, never names or values, and remain stable while typing or
-- resizing. They are snapshot coordinates, not callable lifetime capabilities.
-- Dismissal emits @present = False@; a privacy-hidden modal remains present with
-- no nodes, so clients still suppress the covered desktop's semantics.
--
-- Bounds and text follow visible host geometry. Values are filtered before
-- serialization; guest permissions/private forms can hide the whole modal.
-- Text areas borrow measured visible rows without reading the rest of a buffer,
-- its saved text or Undo. At most 256 nodes, 256 name/2048 value scalars per node
-- and 32768 combined text scalars are published (at most 128 KiB of UTF-8 text).
-- Consumers replace the complete snapshot and must not infer editing authority.
dialogSemantics :: SemanticAudience -> Desktop -> Value
dialogSemantics audience desktop=case dialog desktop of
  Nothing->snapshot False False []
  Just dg
    | not rootReadable->snapshot True False []
    | otherwise->let (nodes,cut)=bounded 256 32768 candidates in snapshot True (cut || catalogueCut) nodes
    where
      rootBounds=dialogRect desktop dg
      Rect rx ry rw rh=rootBounds
      contentBounds=Rect rx (ry+2) rw (max 0 (rh-5))
      geometry=zip3 [0::Int ..] (fieldRects desktop dg) (fields dg)
      visibleFields=[entry | entry@(_,rect,_)<-geometry,Just _<-[clip screen =<< clip contentBounds rect]]
      catalogueCut=not (null (drop 128 visibleFields)) || not (null (drop 64 (body dg))) || not (null (drop 32 (buttons dg)))
      popup=case openComboBox dg of
        Just (i,_,choices,_,_)->Just (i,comboBoxRect desktop dg i choices)
        Nothing->Nothing
      obscured x y=maybe False (\(_,rect)->inside rect x y) popup
      visible popupChild x y=onGrid x y && allowed x y && (popupChild || not (obscured x y))
      privatePaths=privateFilePaths desktop
      guestReadable=readableAtWith privatePaths desktop
      ownerReadable=streamerReadableAtWith privatePaths desktop
      allowed x y=case audience of
        GuestSemantics->guestReadable x y
        OwnerSemantics->not (streamerMode desktop) || ownerReadable x y
      onGrid x y=x>=0 && y>=0 && x<columns && y<rows
      -- The frame corner is outside all field/value rectangles. Central policy
      -- can hide this cell only by hiding the whole modal (approval/private form).
      -- Check that policy before evaluating any title, label, body or value.
      rootReadable=case clip screen rootBounds of
        Nothing->False
        Just (Rect x y _ _)->allowed x y
      rootName=shown False screen (Rect (rx+max 1 ((rw-nameWidth) `div` 2)) ry nameWidth 1) 0 (" "<>dialogTitle dg<>" ")
        where nameWidth=T.length (T.take 4096 (dialogTitle dg))+2
      candidates=case clip screen rootBounds of
        Nothing->[]
        Just rootRect->node ["dialog"] Nothing "dialog" rootName Nothing rootRect False Nothing Nothing Nothing False:
          concatMap fieldNodes (take 128 visibleFields) ++
          concat [emit False ["dialog","body",number i] (Just ["dialog"]) "text"
            (shown False contentBounds rect 0 text) Nothing rect False Nothing Nothing Nothing False
            | (i,text)<-take 64 (zip [0::Int ..] (body dg)),let rect=Rect (rx+3) (ry+2+i) (max 0 (rw-6)) 1,
              not (any (\(_,fieldRect,_)->overlaps rect fieldRect) geometry)] ++
          concat [emit False ["dialog","button",number i] (Just ["dialog"]) "button"
            (shown False screen rect 0 ("  "<>text<>"  ")) Nothing rect (focus dg==length (fields dg)+i) Nothing Nothing Nothing False
            | (i,(rect,text))<-take 32 (zip [0::Int ..] (zip (buttonRects desktop dg) (buttons dg)))]
      fieldNodes (i,rect@(Rect x y w _),field)=case clip screen =<< clip contentBounds rect of
        Nothing->[]
        Just bounds | not (anyVisible False contentBounds bounds)->[]
        Just bounds->
          let ident=["dialog","field",number i]
              focused=focus dg==i
              private=(audience==GuestSemantics || streamerMode desktop) && privateDialogFieldWith privatePaths desktop dg field
              caption at labelText=shown False contentBounds at 0 labelText
              name=case field of
                Input label _ _->caption (Rect x y w 1) label
                SelectedInput label _ _->caption (Rect x y w 1) label
                ComboBox label _ _ _->caption (Rect x y w 1) label
                CheckBox label _->caption (Rect (x+4) y (max 0 (w-4)) 1) label
                Radio label _ _->caption (Rect x y w 1) label
                ListBox label _ _->caption (Rect x y w 1) label
                FileList{}->caption (Rect x y w 1) (case purpose dg of ChangingDirectory{}->"Directories"; _->"Files")
                ReadOnly label _->caption (Rect x y (min 18 (w `div` 3)) 1) (label<>":")
                TextArea label editable _ _ _ _->let area=textAreaRect rect field in
                  caption (Rect x y (if editable then w else left area-x) 1) (label<>if editable then "  (editable)" else ":")
              stateWith popupChild at value=if private || not (fullyReadable popupChild at) then Nothing else Just value
              state=stateWith False
              textValue at offset text=if private || not (anyVisible False contentBounds at) then Nothing else Just (shown False contentBounds at offset text)
              inputValue text position=if focused && position>16384 then Nothing else
                textValue (Rect x (y+1) w 1) (if focused then max 0 (displayColumn text position-w+1) else 0) text
              fieldCut=not private && case field of
                Input _ _ position->focused && position>16384
                SelectedInput _ _ selection->focused && caret selection>16384
                Radio _ choices _->not (null (drop 256 choices))
                ComboBox _ choices _ (Just _)->not (null (drop 256 choices))
                _->False
              container role value checked selected expanded multiline children=
                markCut fieldCut (node ident (Just ["dialog"]) role name value bounds focused checked selected expanded multiline):children
              option popupChild role index selected checked at text=
                if private then [] else emit popupChild (ident++["option",number index]) (Just ident) role
                  (shown popupChild (if popupChild then screen else contentBounds) at 0 text) Nothing at
                  (focused && selected) (if checked then stateWith popupChild at selected else Nothing) (stateWith popupChild at selected) Nothing False
          in case field of
            Input _ text position->container "textbox" (inputValue text position) Nothing Nothing Nothing False []
            SelectedInput _ text selection->container "textbox" (inputValue text (caret selection)) Nothing Nothing Nothing False []
            ReadOnly _ text->let labelWidth=min 18 (w `div` 3) in
              container "text" (textValue (Rect (x+labelWidth) y (w-labelWidth) 1) 0 text) Nothing Nothing Nothing False []
            TextArea _ _ buffer _ firstRow firstColumn->
              let area=textAreaRect rect field
                  visibleArea=clip screen =<< clip contentBounds area
                  value=if private then Nothing else case visibleArea of
                    Nothing->Nothing
                    Just (Rect ax ay aw ah)->Just (T.intercalate "\n"
                      [sourceText (Rect ax (ay+index) aw 1) (firstColumn+ax-left area) line
                      | (index,line)<-zip [0::Int ..] (take (min 256 ah) (contentSourceLinesFrom (bufferContent buffer) (max 0 firstRow+ay-top area)))])
              in container "textbox" value Nothing Nothing Nothing True []
            CheckBox _ checked->container "checkbox" Nothing (state (Rect x y w 1) checked) Nothing Nothing False []
            Radio _ choices selected->container "radiogroup" Nothing Nothing Nothing Nothing False
              (concat [option False "radio" index (index==selected) True (Rect (x+4) (y+1+index) (max 0 (w-4)) 1) text
                | (index,text)<-take 256 (zip [0::Int ..] choices)])
            ListBox _ choices selected->let start=max 0 (selected-3) in
              container "listbox" Nothing Nothing Nothing Nothing False
                (concat [option False "option" index (index==selected) False (Rect (x+1) (y+1+row) (max 0 (w-1)) 1) text
                  | (row,(index,text))<-zip [0::Int ..] (take 4 (drop start (zip [0::Int ..] choices)))])
            ComboBox _ choices selected preview->
              let chosen=case drop (max 0 selected) choices of text:_ | selected>=0->text; _->""
                  options=case popup of
                    Just (owner,Rect px py pw _) | owner==i->concat
                      [option True "option" index (index==maybe selected id preview) False (Rect (px+2) (py+1+index) (max 0 (pw-3)) 1) text
                        | (index,text)<-take 256 (zip [0::Int ..] choices)]
                    _->[]
              in container "combobox" (textValue (Rect x (y+1) (max 0 (w-2)) 1) 0 chosen) Nothing Nothing
                (state (Rect x y w 1) (maybe False (const True) preview)) False options
            FileList entries selected->let cw=max 1 ((w-3) `div` 2); count=fileListRows rect; start=max 0 selected `div` (2*count)*(2*count) in
              container "listbox" Nothing Nothing Nothing Nothing False
                (concat [option False "option" index (index==selected) False
                  (Rect (x+2+(offset `div` count)*(cw+1)) (y+2+offset `mod` count) (max 0 (cw-1)) 1)
                  (entryName entry<>if entryDirectory entry then "/" else "")
                  | (offset,(index,entry))<-zip [0::Int ..] (take (2*count) (drop start (zip [0::Int ..] entries)))])
      fullyReadable popupChild rect=case clip screen rect of
        Nothing->False
        Just (Rect x y w h)->and [visible popupChild cx cy | cy<-[y..y+h-1],cx<-[x..x+w-1]]
      anyVisible popupChild limit rect=case clip screen =<< clip limit rect of
        Nothing->False
        Just (Rect x y w h)->or [visible popupChild cx cy | cy<-[y..y+h-1],cx<-[x..x+w-1]]
      emit popupChild ident parent role name value rect focused checked selected expanded multiline=case clip screen =<< clip (if popupChild || role=="button" then screen else contentBounds) rect of
        Just bounds | anyVisible popupChild screen bounds,not (T.null name) || value/=Nothing->
          [node ident parent role name value bounds focused checked selected expanded multiline]
        _->[]
      shown popupChild limit rect@(Rect x y w _) offset text=case clip screen =<< clip limit rect of
        Nothing->""
        Just clipped->T.stripEnd (renderItems (\cx->inside clipped cx y && visible popupChild cx y) x w offset False 0 (displayItems text))
      sourceText rect@(Rect x y w _) column line=
        T.stripEnd (fst (visibleSourceLine 2048 (\cx->inside rect cx y && visible False cx y) x w column line))
      renderItems permit x width offset source start items=
        fst (visibleItems 2048 permit x width offset source start items)
  where
    (columns,rows)=screenSize desktop
    screen=Rect 0 0 columns rows
    snapshot :: Bool -> Bool -> [Value] -> Value
    snapshot present cut nodes=object ["present" .= present,"readOnly" .= True,"truncated" .= cut,"nodes" .= nodes]
    number=T.pack . show
    clip (Rect ax ay aw ah) (Rect bx by bw bh)
      | w<=0 || h<=0=Nothing
      | otherwise=Just (Rect x y w h)
      where x=max ax bx; y=max ay by; w=min (ax+aw) (bx+bw)-x; h=min (ay+ah) (by+bh)-y
    overlaps a b=case clip a b of Just _->True; _->False
    node ident parent role name value (Rect x y w h) focused checked selected expanded multiline=
      let title=T.take 256 (T.strip name); text=T.take 2048 <$> value
          size=T.length title+maybe 0 T.length text
          cut=T.length (T.take 257 (T.strip name))>256 || maybe False ((>2048) . T.length . T.take 2049) value
      in (size,cut,object ["id" .= (ident::[Text]),"parent" .= (parent::Maybe [Text]),"role" .= (role::Text),
        "name" .= title,"value" .= text,"bounds" .= [x,y,w,h],"focused" .= focused,
        "checked" .= (checked::Maybe Bool),"selected" .= (selected::Maybe Bool),"expanded" .= (expanded::Maybe Bool),"multiline" .= multiline])
    markCut limited (size,cut,value)=(size,limited || cut,value)
    bounded :: Int -> Int -> [(Int,Bool,Value)] -> ([Value],Bool)
    bounded _ _ []=([],False)
    bounded left budget ((size,shortened,value):rest)
      | left<=0 || size>budget=([],True)
      | otherwise=let (values,cut)=bounded (left-1) (budget-size) rest in (value:values,shortened || cut)


-- | Only the displayed ordinary dropdown, with host selection independent of
-- reader focus and radio checks matching the painted default-view marker. IDs
-- identify inert presentation nodes, not invocable menu actions. The admitted
-- menu catalogue is bounded; no document text or undo history is traversed.
absentMenuSemantics :: Value
absentMenuSemantics=object ["present" .= False,"readOnly" .= True,"truncated" .= False,"nodes" .= ([]::[Value])]

menuSemantics :: SemanticAudience -> Desktop -> Value
menuSemantics audience d
  | isJust (dialog d) || isJust (contextMenu d)=absentMenuSemantics
  | Just (slot,selected)<-menu d,slot>=0,slot<length menus=
      let (rect@(Rect x y w _),layout) = menuLayoutFor d slot
          (title,_,_)=menus !! slot
          root=["menu",T.toLower title]
          permitted=case audience of
            OwnerSemantics | not (streamerMode d)->True
            OwnerSemantics->streamerReadableAtWith (privateFilePaths d) d x y
            GuestSemantics->readableAtWith (privateFilePaths d) d x y
          entry seen (index,(identity,MenuItem name _ command,shortcut))=
            let separator=T.null name && case command of Disabled{}->True; _->False
                checked=case command of SetBufferView mode->Just (defaultBufferView d==mode); _->Nothing
                base=if separator then Just (root++["separator"]) else case identity of
                  RegisteredMenu ref _->Just (root++["contribution",Menu.menuEpoch ref,T.pack (show (Menu.menuGeneration ref))])
                  _->fmap (\tag->root++["builtin",tag]) (commandIdentifier identity)
            in case base of
              Nothing->(seen,Nothing)
              Just key->let occurrence=M.findWithDefault (0::Int) key seen
                            ident=key++[T.pack (show occurrence)]
                            value=do
                              at<-clip (Rect (x+1) (y+1+index) (max 0 (w-2)) 1)
                              pure (node ident (Just root) (if separator then "separator" else if isJust checked then "menuitemradio" else "menuitem")
                                name shortcut at (not separator && index==selected) (not separator && menuCommandAvailable d command) checked)
                        in (M.insert key (occurrence+1) seen,value)
          entries=[value | Just value<-snd (List.mapAccumL entry M.empty (zip [0..] layout))]
      in case clip rect of
        Just at | permitted->let (values,cut)=bounded 255 (32768-T.length title) entries
                            in snapshot True cut (third (node root Nothing "menu" title "" at False True Nothing):values)
        _->snapshot True False []
  | otherwise=absentMenuSemantics
  where
    (cols,rows)=screenSize d
    clip (Rect x y w h)
      | cw<=0 || ch<=0=Nothing
      | otherwise=Just (Rect cx cy cw ch)
      where cx=max 0 x;cy=max 0 y;cw=min cols (x+w)-cx;ch=min rows (y+h)-cy
    snapshot present cut nodes=object ["present" .= present,"readOnly" .= True,"truncated" .= cut,"nodes" .= (nodes::[Value])]
    third (_,_,value)=value
    node ident parent role name shortcut (Rect x y w h) current enabled checked=
      let title=clean 256 name
          key=clean 64 shortcut
          cut=T.length (T.take 257 name)>256 || T.length (T.take 65 shortcut)>64
      in (T.length title+T.length key,cut,object
        ["id" .= (ident::[Text]),"parent" .= (parent::Maybe [Text]),"role" .= (role::Text),
         "name" .= title,"shortcut" .= key,"bounds" .= [x,y,w,h],"current" .= current,"enabled" .= enabled,"checked" .= (checked::Maybe Bool)])
    clean limit value=let shown=T.take limit value
                      in if T.any isControl shown then T.filter (not . isControl) shown else shown
    bounded :: Int -> Int -> [(Int,Bool,Value)] -> ([Value],Bool)
    bounded _ _ []=([],False)
    bounded count budget ((size,cut,value):rest)
      | count<=0 || size>budget=([],True)
      | otherwise=let (values,limited)=bounded (count-1) (budget-size) rest in (value:values,cut || limited)

-- | Read-only excerpt of the focused ordinary source or Help view. Privacy and view
-- admission precede title or content reads. One measured line seek is followed
-- by at most 256 visible rows and 32768 text scalars; saved text and Undo are
-- never inspected. IDs name the view and buffer within the current attachment.
--
-- A covered, private or unsupported view emits an absent replacement. This is
-- display text, including expanded tabs and omitted partial wide glyphs, not an
-- editable document or an offscreen text API.
sourceSemantics :: SemanticAudience -> Desktop -> Value
sourceSemantics audience d
  | isJust (dialog d) || isJust (menu d) || isJust (contextMenu d)=absent
  | Just w<-activeWindow d,windowFocused d w,Just bid<-bufferId w,
    Just doc<-windowDocument (buffers d) w,
    let help=documentLabel doc==Just "hide Help",
    not (maskPrivate && (privateDocument d doc || help &&
      maybe False (protectedFilePath (privateFilePaths d)) (documentMarkdownPath doc))),
    bufferView w==CurrentView,Nothing<-inlinePreview d,
    let layout=windowPresentation d w,
    (help && not (Buffer.byteMode (documentBuffer doc))) || (syntaxDocument doc && not (isJust layout)),
    let Rect wx wy ww _=bounds w,
    Just area@(Rect x y cw ch)<-intersection available
      (Rect (wx+1) (wy+1) (max 0 (ww-2)) (windowContentRows d doc w))=
      let first=max 0 (scrollRow w)+y-wy-1
          column=max 0 (scrollColumn w)+x-wx-1
          content=bufferContent (documentBuffer doc)
          visible=case layout of
            Just prepared->
              [visibleHelpLine column cw row
              | rowIndex<-[first..first+min 256 ch-1],Just row<-[Layout.layoutRows prepared V.!? rowIndex]]
            Nothing->map (\line budget->visibleSourceLine budget (const True) 0 cw column line)
              (take (min 256 ch) (contentSourceLinesFrom content first))
          (texts,cut)=excerpt 32768 visible
          title=T.take 256 (T.map (\c->if isControl c then ' ' else c) (windowTitle d w))
          helpMetadata=object ["selectedLink" .= selectedHelpLink d w doc first column cw texts]
      in object (["present" .= True,"readOnly" .= True,
        "id" .= (["source",T.pack (show (windowId w)),T.pack (show bid)]::[Text]),
        "revision" .= max 0 (Buffer.revision (documentBuffer doc)),"name" .= title,
        "bounds" .= rectangle area,"firstLine" .= (first+1),"firstColumn" .= column,
        "lineCount" .= max 1 (length texts),"value" .= T.intercalate "\n" texts,
        "truncated" .= (cut || ch>256)]++["help" .= helpMetadata | help])
  | otherwise=absent
  where
    maskPrivate=audience==GuestSemantics || streamerMode d
    (cols,rows)=screenSize d
    paneLeft=treeWidthOf d+if isJust (sideTree d) then 1 else 0
    available=Rect paneLeft 1 (max 0 (cols-paneLeft)) (max 0 (rows-problemsHeight d-2))
    absent=object ["present" .= False,"readOnly" .= True]
    rectangle (Rect x y w h)=[x,y,w,h]
    excerpt _ []=([],False)
    excerpt budget (line:rest)
      | budget<=0=([],True)
      | otherwise=
          let (raw,cut)=line (min 2048 budget)
              text=T.stripEnd raw
              (texts,tailCut)=excerpt (budget-T.length text-1) rest
          in (text:texts,cut || tailCut)

-- Report only a complete, visible link selection. The index supplies the span
-- without touching its target. A bounded slice is checked against the painted
-- row so clipping and truncation cannot expose a hidden label.
selectedHelpLink :: Desktop -> Window -> Document -> Int -> Int -> Int -> [Text] -> Maybe Text
selectedHelpLink d w doc first column width rows=do
  let Buffer.Selection anchor start=selection w
      content=bufferContent (documentBuffer doc)
  (end,_)<-IM.lookup start (documentHelpLinks doc)
  let count=end-start
      (row,leftColumn)=windowTextPosition d w content start
      (lastRow,rightColumn)=windowTextPosition d w content end
  if anchor/=end || count<=0 || count>256 || row<first || row/=lastRow ||
     leftColumn<column || rightColumn>column+width || leftColumn>=rightColumn
    then Nothing
    else case drop (row-first) rows of
      painted:_ | let label=Buffer.contentSlice content start count,
        not (T.null (T.strip label) || T.any isControl label),label `T.isInfixOf` painted -> Just label
      _->Nothing

-- Prepared Help rows can contain expanded cells and wrapped headings. Borrow
-- only their bounded visible glyph slice and blank partial graphemes.
visibleHelpLine :: Int -> Int -> Layout.LayoutRow -> Int -> (Text,Bool)
visibleHelpLine column width row budget=collect budget column [] (V.toList glyphs)
  where
    (glyphs,cut)=Layout.layoutVisibleGlyphsBounded 4096 column width row
    right=column+width
    finish pieces truncated=(T.concat (reverse pieces),truncated)
    collect _ _ pieces []=finish pieces cut
    collect remaining previous pieces (glyph:rest)
      | size>remaining=finish pieces True
      | otherwise=collect (remaining-size) end (paint:pieces) rest
      where
        start=Layout.layoutColumn glyph
        end=start+Layout.layoutAdvance glyph
        visibleStart=max column start
        visibleEnd=min right end
        step=Layout.layoutRunStep glyph
        drawn=Layout.layoutDisplayText glyph
        gap=T.replicate (max 0 (visibleStart-previous)) " "
        cells
          | visibleEnd<=visibleStart=""
          | step>0=
              let first=(visibleStart-start+step-1) `div` step
                  lastOffset=(visibleEnd-start) `div` step
              in if first>=lastOffset then T.replicate (visibleEnd-visibleStart) " "
                 else T.replicate (start+first*step-visibleStart) " "<>
                      T.take (lastOffset-first) (T.drop first drawn)<>
                      T.replicate (visibleEnd-start-lastOffset*step) " "
          | start<column || end>right=T.replicate (visibleEnd-visibleStart) " "
          | otherwise=drawn
        paint=gap<>T.map (\c->if isControl c then '·' else c) cells
        size=T.length paint

-- Shared modal/source display projection. Whole display items are admitted so
-- clipping or the scalar budget cannot reveal part of a grapheme. Work stops at
-- the right edge, without demanding the rest of a long line.
visibleItems :: Int -> (Int -> Bool) -> Int -> Int -> Int -> Bool -> Int -> [DisplayItem] -> (Text,Bool)
visibleItems budget permit x width offset source start items=
  let (pieces,cut)=go 0 0 start items in (T.concat pieces,cut)
  where
    go _ _ column _ | column>=offset+width=([],False)
    go _ _ _ []=([],False)
    go count consumed column (item:rest)
      | size>budget-count || consumed+itemScalarCount item>4096=([],True)
      | otherwise=let (suffix,cut)=go (count+size) (consumed+itemScalarCount item) (column+advance) rest in (paint:suffix,cut)
      where
        advance=if source then sourceItemAdvance column item else itemWidth item
        at=x+column-offset
        unmasked=column>=offset && column+advance<=offset+width && all permit [at..at+advance-1]
        text=itemDisplayText item
        paint | advance<=0=""
              | not unmasked=T.replicate (max 0 (min (offset+width) (column+advance)-max offset column)) " "
              | source && itemSourceText item=="\t"=T.replicate advance " "
              | source=T.map (\c->if isControl c then '·' else c) text
              | T.any isControl text="�"
              | otherwise=text
        size=T.length paint

-- Physical storage chunks may retain CR/LF. The cached source extent excludes
-- them, so both modal and source readers stop before the terminator. Ordinary
-- visible items borrow one contiguous run per storage group; only masking,
-- tabs, controls and overflow need replacement text. No second segmentation or
-- per-character output allocation is needed.
visibleSourceLine :: Int -> (Int -> Bool) -> Int -> Int -> Int -> Buffer.SourceLine -> (Text,Bool)
visibleSourceLine budget permit x width offset line=
  let (scalar,start,groups)=sourceLineWindow line offset
  in next 0 0 start (sourceLineLength line-scalar) [] groups
  where
    right=offset+width
    done pieces cut=(T.concat (reverse pieces),cut)
    next count consumed column remaining pieces groups
      | column>=right || remaining<=0=done pieces False
      | otherwise=case groups of
          []->done pieces False
          (text,items):more->scan count consumed column remaining pieces text 0 0 items more
    -- [begin,byte) is an admitted run in this group's original Text array.
    flush pieces text begin byte
      | byte<=begin=pieces
      | otherwise=TU.takeWord8 (byte-begin) (TU.dropWord8 begin text):pieces
    scan count consumed column remaining pieces text begin byte items more
      | column>=right || remaining<=0=done (flush pieces text begin byte) False
      | otherwise=case items of
          []->next count consumed column remaining (flush pieces text begin byte) more
          item:rest
            | n>remaining->done (flush pieces text begin byte) False
            | consumed+n>4096 || size>budget-count->done (flush pieces text begin byte) True
            | ordinary->scan (count+n) (consumed+n) (column+advance) (remaining-n)
                pieces text begin end rest more
            | otherwise->scan (count+size) (consumed+n) (column+advance) (remaining-n)
                (if T.null paint then flushed else paint:flushed) text end end rest more
            where
              n=itemScalarCount item
              original=itemSourceText item
              shown=itemDisplayText item
              end=byte+TU.lengthWord8 original
              advance=sourceItemAdvance column item
              at=x+column-offset
              unmasked=column>=offset && column+advance<=right && all permit [at..at+advance-1]
              ordinary=advance>0 && unmasked && not (itemOverflow item) && not (T.any isControl original)
              paint | advance<=0=""
                    | not unmasked=T.replicate (max 0 (min right (column+advance)-max offset column)) " "
                    | original=="\t"=T.replicate advance " "
                    | otherwise=T.map (\c->if isControl c then '·' else c) shown
              size=if ordinary then n else T.length paint
              flushed=flush pieces text begin byte

intersection :: Rect -> Rect -> Maybe Rect
intersection (Rect ax ay aw ah) (Rect bx by bw bh)
  | w<=0 || h<=0=Nothing
  | otherwise=Just (Rect x y w h)
  where x=max ax bx; y=max ay by; w=min (ax+aw) (bx+bw)-x; h=min (ay+ah) (by+bh)-y
