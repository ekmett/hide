-- SPDX-License-Identifier: BSD-2-Clause OR Apache-2.0
{-# LANGUAGE OverloadedStrings #-}
-- |
-- Module      : Hide.Links
-- Copyright   : (c) 2026 Edward Kmett
-- License     : BSD-2-Clause OR Apache-2.0
-- Maintainer  : Edward Kmett <ekmett@gmail.com>
-- Stability   : experimental
-- Portability : OverloadedStrings
--
-- Resolve document links on the session host and external opens on the client.
--
-- Markdown loading, layout and indexing can be prepared by a worker and then
-- installed as an immutable document. External resources travel as HTTP(S) URLs
-- or bounded MIME-tagged bytes, never a remote filesystem path. Native openers
-- receive argument vectors; their process exit is reaped asynchronously.
module Hide.Links (helpDocumentPath, followLink, followEditorLink, prepareLink, prepareMarkdown, prepareHelpSearchResults, helpSearchTarget, LinkResult, applyLink, applyEditorLink, openResource, validWebURL, openerCommand) where

import Hide.Documentation (readEditorDocument)
import Hide.FileIO (withFileRead)

import Control.Applicative ((<|>))
import Control.Concurrent (forkIO)
import Control.Exception (IOException, try, evaluate)
import Control.Monad (unless, void)
import Data.Aeson
import Data.Aeson.Types (parseEither)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64 as B64
import qualified Data.IntMap.Strict as IM
import Data.Char (isAlphaNum,toLower)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Network.URI (escapeURIString,isUnreserved,parseURIReference,uriScheme,uriAuthority,uriRegName,uriPath,uriFragment,uriQuery)
import Paths_hide (getDataFileName)
import System.Directory (canonicalizePath,getTemporaryDirectory)
import System.FilePath ((</>),takeDirectory,takeExtension,takeFileName,isAbsolute,normalise)
import System.Info (os)
import System.IO (hFileSize,openBinaryTempFile,hClose)
import System.Process (createProcess,proc,waitForProcess,CreateProcess(..),StdStream(NoStream))
import Text.Read (readMaybe)
import Hide.Plugin.Canvas (imageContentFormat)
import Hide.Buffer (bufferLength)
import Hide.LSP (uriFilePath)
import Hide.Markdown (renderMarkdownWithShellBlocks)
import Hide.Model
import Hide.Syntax (StyledText,styledContents,splitStyledText)

-- | The bundled entry used by interactive Help and preview scenes.
helpDocumentPath :: FilePath
helpDocumentPath = "docs/README.md"

helpFragment :: Text -> Text
helpFragment=T.intercalate "-" . T.words . T.filter (\c->isAlphaNum c || c==' ' || c=='-' || c=='_') . T.toLower

helpSearchPage :: FilePath
helpSearchPage=".hide-help-search"

-- The private results page links through a closed editor-corpus operation.
-- Never turn a search hit into a general filesystem or external-resource link.
helpSearchTarget :: FilePath -> Int -> Int -> Maybe (Int,Text) -> Text
helpSearchTarget relative line column heading="hide-doc:"<>T.pack (escapeURIString (\c->isUnreserved c || c=='/') relative)<>
  "#L"<>decimal line<>":"<>decimal column<>maybe "" section heading
  where
    decimal=T.pack . show
    section (first,title)=":"<>decimal first<>":"<>T.pack (escapeURIString isUnreserved (T.unpack (helpFragment title)))

data HelpHit = HelpHit !Int !Int !(Maybe (Int,Text))

parseHelpHit :: Text -> Maybe HelpHit
parseHelpHit fragment=do
  value<-T.stripPrefix "L" fragment
  case T.splitOn ":" value of
    [line,column]->HelpHit <$> bounded 1 line <*> bounded 0 column <*> pure Nothing
    [line,column,first,section]->do
      targetLine<-bounded 1 line
      targetColumn<-bounded 0 column
      firstLine<-bounded 1 first
      if firstLine>targetLine then Nothing else Just (HelpHit targetLine targetColumn (Just (firstLine,section)))
    _->Nothing
  where
    bounded minimumValue value=do
      number<-readMaybe (T.unpack value)
      if number>=minimumValue && number<=1048576 then Just number else Nothing

-- | Accept control-free absolute HTTP(S) URLs with a nonempty host.
validWebURL :: Text -> Bool
validWebURL text=not (T.any (<' ') text) && case parseURIReference (T.unpack text) of
  Just uri -> uriScheme uri `elem` ["http:","https:"] && maybe False (not . null . uriRegName) (uriAuthority uri)
  _ -> False

-- Local document links stay on the server. External opens are emitted to the
-- frontend: an HTTP(S) URL, or bounded, typed image/PDF bytes (never a host path).
data LinkResult = LinkDocument Document Int FilePath !Bool | LinkExternal Text (Maybe Value)

-- | Synchronous convenience composition of preparation and adoption.
-- Interactive callers should separate the worker phase with prepareLink/applyLink.
followLink :: Bool -> Desktop -> Maybe FilePath -> Text -> IO (Desktop,Maybe Value)
followLink stream d origin target=do
  prepared<-prepareLink stream (max 20 (min 76 (fst (screenSize d)-treeWidthOf d-4))) (startingDirectory d) origin target
  pure (applyLink prepared d)

-- | Synchronous frontend path. The remote worker validates the same origin
-- again when it publishes its result.
followEditorLink :: Bool -> Desktop -> LinkOrigin -> Text -> IO (Desktop,Maybe Value)
followEditorLink stream d origin target
  | not (linkOriginCurrent d origin)=pure (d {status="Link body expired."},Nothing)
  | otherwise=do
      prepared<-prepareLink stream (max 20 (min 76 (fst (screenSize d)-treeWidthOf d-4)))
        (startingDirectory d) (linkOriginPath origin) target
      pure (applyEditorLink origin prepared d)

-- | Resolve and prepare a link outside the desktop lock. With streaming enabled,
-- return external resources as client packets; otherwise invoke the local opener.
prepareLink :: Bool -> Int -> FilePath -> Maybe FilePath -> Text -> IO LinkResult
prepareLink stream columns directory origin target=do
  result<-try run
  pure $ case result of
    Left (_::IOException)->LinkExternal "Cannot open link: the target is missing, unreadable or unsupported." Nothing
    Right value->value
  where
    run | fmap takeFileName origin==Just helpSearchPage=do
            root<-getDataFileName "README.md" >>= canonicalizePath . takeDirectory
            unless (origin==Just (root </> helpSearchPage)) (ioError (userError "Invalid documentation search page"))
            reference<-maybe (ioError (userError "Invalid documentation link")) pure (T.stripPrefix "hide-doc:" target)
            (relative,hit)<-case parseURIReference (T.unpack reference) of
              Just uri | null (uriScheme uri),uriAuthority uri==Nothing,null (uriQuery uri),
                Just file<-decodePath (uriPath uri),not (isAbsolute file),
                Just hit<-decodePath (drop 1 (uriFragment uri)) >>= parseHelpHit . T.pack->
                  pure (file,hit)
              _->ioError (userError "Invalid documentation link")
            text<-readEditorDocument root relative >>= either (const (ioError (userError "Invalid documentation target"))) pure
            prepareMarkdownAt columns (root </> relative) text (helpHitRow text hit)
        | validWebURL target=external (object ["type" .= ("open-resource"::Text),"url" .= target])
        | otherwise=do
          (path,fragment)<-localTarget
          -- Match ordinary image opening even when a supported image has an
          -- unusual extension. Detection reads only this bounded prefix.
          prefix<-withFileRead path (\handle->BS.hGet handle 8)
          let detected=imageMime prefix
              extension=map toLower (takeExtension path)
          case detected of
            Just mime->openTyped path mime
            Nothing | extension `elem` [".md",".markdown"]->do
              text<-boundedRead path >>= either (const (ioError (userError "Invalid UTF-8 Markdown"))) pure . TE.decodeUtf8'
              prepareMarkdown columns path fragment text
            Nothing->case lookup extension formats of
              Just mime->openTyped path mime
              Nothing->pure (LinkExternal "Open link supports Markdown, web URLs, images and PDF files." Nothing)
    openTyped path mime
      | stream || lookup (map toLower (takeExtension path)) formats/=Just mime=do
          bytes<-boundedRead path
          let encoded=TE.decodeUtf8 (B64.encode bytes)
              actualMime=fromMaybe mime (imageMime bytes)
          _<-evaluate (T.length encoded)
          external (object ["type" .= ("open-resource"::Text),"mime" .= actualMime,"data" .= encoded])
      | otherwise=launch path >> pure (LinkExternal "Opened in the default application." Nothing)
    imageMime bytes=imageContentFormat bytes >>= (`lookup` [("PNG","image/png"),("JPEG","image/jpeg")])
    external packet | stream=pure (LinkExternal "Opening link on the client." (Just packet))
                    | otherwise=do result<-openResource packet; pure (LinkExternal (either id (const "Opened in the browser.") result) Nothing)
    decodePath path=drop 1 <$> uriFilePath ("file:///"<>T.pack path)
    localTarget=do
      let base=maybe directory takeDirectory origin
      case parseURIReference (T.unpack target) of
        Just uri | null (uriScheme uri), uriAuthority uri==Nothing, null (uriQuery uri)->do
          decoded<-maybe (ioError (userError "Invalid path")) (pure . drop 1) (uriFilePath ("file:///"<>T.pack (uriPath uri)))
          let path=if null decoded then fromMaybe base origin else if isAbsolute decoded then decoded else base </> decoded
          absolute<-canonicalizePath (normalise path)
          pure (absolute,T.pack (drop 1 (uriFragment uri)))
        _ | isAbsolute (T.unpack target)->do path<-canonicalizePath (T.unpack target); pure (path,"")
          | otherwise->ioError (userError "Unsupported link scheme")

-- | Prepare already-read Markdown on a worker, preserving the existing help
-- styling, shell blocks, relative-link base and fragment navigation.
prepareMarkdown :: Int -> FilePath -> Text -> Text -> IO LinkResult
prepareMarkdown columns path fragment text=prepareMarkdownAt columns path text $ \rows->
  if T.null fragment then 0 else fromMaybe 0 (headingRow fragment rows)

headingRow :: Text -> [Text] -> Maybe Int
headingRow slug rows=case [i | (i,line)<-zip [0..] rows,helpFragment line==slug] of
  first:_->Just first
  []->Nothing

-- Match a bounded rendering of the source line after the recorded column.
-- Look ahead across short display rows, but require the match to begin on
-- this row. Repeated equal source lines retain their order within the section.
helpHitRow :: Text -> HelpHit -> [Text] -> Int
helpHitRow source (HelpHit number column section) rows=
  case drop (number-1) sourceRows of
    line:_ ->
      let rank=length (filter ((==T.strip line) . T.strip) (take (number-first) (drop (first-1) sourceRows)))
          prefix offset=T.take 64 (compact (styledContents (fst
            (renderMarkdownWithShellBlocks 256 (T.take 160 (T.drop offset line))))))
      in fromMaybe fallback (choose rank (prefix column) <|>
           if column>0 then choose rank (prefix 0) else Nothing)
    []->fallback
  where
    sourceRows=T.lines source
    compact=T.unwords . T.words
    first=maybe 1 fst section
    anchor=section >>= \(_,slug)->if T.null slug then Nothing else headingRow slug rows
    initial=fromMaybe 0 anchor
    visible=map compact (drop initial rows)
    fallback=fromMaybe (max 0 (min (length rows-1) (number-1))) anchor
    choose _ needle | T.null needle=Nothing
    choose rank needle=case matches needle initial visible of
      []->Nothing
      found@(firstMatch:_)->Just (case drop rank found of match:_->match; _->firstMatch)
    matches _ _ []=[]
    matches needle index remaining@(row:rest)=
      let (before,after)=T.breakOn needle (T.unwords (take 8 remaining))
      in [index | not (T.null after) && T.length before<T.length row]++matches needle (index+1) rest

prepareMarkdownAt :: Int -> FilePath -> Text -> ([Text] -> Int) -> IO LinkResult
prepareMarkdownAt columns path text locate=do
  let (styled,blocks)=renderMarkdownWithShellBlocks columns text
      opened=addHelpStyled styled (initialDesktop (columns+4,25))
      rows=map (styledContents . fst) (splitStyledText styled)
      row=locate rows
  case activeDocument opened of
    Nothing->ioError (userError "Missing help buffer")
    Just doc->do
      let prepared=doc {documentMarkdownPath=Just path,documentShellBlocks=blocks}
      _<-evaluate (bufferLength (documentBuffer prepared)+length (documentHighlight prepared)+helpLinkWeight prepared+length blocks+row)
      -- Bound history admission by both the Markdown source (including targets)
      -- and the measured display text. Larger pages can still open normally.
      cacheable<-evaluate (T.length text<=262144 && bufferLength (documentBuffer prepared)<=262144)
      pure (LinkDocument prepared row path cacheable)

helpLinkWeight :: Document -> Int
helpLinkWeight=IM.foldlWithKey' (\size start (end,target)->size+start+end+T.length target) 0 . documentHelpLinks

-- | Prepare inert, private search output without parsing its snippets as
-- Markdown. The bounded owner-built text is small enough for Help Back.
prepareHelpSearchResults :: Int -> FilePath -> StyledText -> IO LinkResult
prepareHelpSearchResults columns root styled=
  case activeDocument (addHelpStyled styled (initialDesktop (columns+4,25))) of
    Nothing->ioError (userError "Could not prepare documentation search results.")
    Just document->do
      let path=root </> helpSearchPage
          prepared=document {documentMarkdownPath=Just path,documentPrivate=True}
      _<-evaluate (bufferLength (documentBuffer prepared)+length (documentHighlight prepared)+
        helpLinkWeight prepared)
      pure (LinkDocument prepared 0 path True)

-- | Install a prepared document or status notice, returning an optional client packet.
applyLink :: LinkResult -> Desktop -> (Desktop,Maybe Value)
applyLink = installLink False

applyEditorLink :: LinkOrigin -> LinkResult -> Desktop -> (Desktop,Maybe Value)
applyEditorLink origin prepared d
  | not (linkOriginCurrent d origin)=(d,Nothing)
  | HelpLink{}<-origin=installLink True prepared d
  | otherwise=applyLink prepared d

installLink :: Bool -> LinkResult -> Desktop -> (Desktop,Maybe Value)
installLink _ (LinkExternal notice packet) d=(d {status=notice},packet)
installLink remember (LinkDocument doc row path cacheable) d=
  (installHelpPage remember cacheable doc row path d,Nothing)

formats :: [(String,Text)]
formats=[(".png","image/png"),(".jpg","image/jpeg"),(".jpeg","image/jpeg"),(".gif","image/gif"),(".webp","image/webp"),(".bmp","image/bmp"),(".svg","image/svg+xml"),(".pdf","application/pdf")]

boundedRead :: FilePath -> IO BS.ByteString
boundedRead path=withFileRead path $ \h->do
  size<-hFileSize h
  unless (size<=8388608) (ioError (userError "Link exceeds 8 MiB"))
  bytes<-BS.hGet h 8388609
  unless (BS.length bytes<=8388608) (ioError (userError "Link exceeds 8 MiB"))
  pure bytes

-- | Default-application opener arguments, without shell interpolation.
-- Callers own process lifetime and error handling.
openerCommand :: FilePath -> (FilePath,[String])
openerCommand target=case os of
  "darwin"->("open",[target])
  "mingw32"->("rundll32.exe",["url.dll,FileProtocolHandler",target])
  _->("xdg-open",[target])

launch :: FilePath -> IO ()
launch target=do
  (_,_,_,process)<-createProcess (uncurry proc (openerCommand target)) {std_in=NoStream,std_out=NoStream,std_err=NoStream}
  void (forkIO (void (waitForProcess process)))

-- | Validate a client resource packet and launch the OS opener.
-- File bytes are bounded and written to a temporary file; success means launch,
-- not confirmation that another application displayed the resource.
openResource :: Value -> IO (Either Text ())
openResource value=case parseEither parse value of
  Left _->pure (Left "Invalid external link response.")
  Right resource->do
    result<-try $ case resource of
      Left url->launch (T.unpack url)
      Right (extension,bytes)->do
        temporary<-getTemporaryDirectory
        (path,h)<-openBinaryTempFile temporary ("thc-link"<>extension)
        BS.hPut h bytes; hClose h
        launch path
    pure $ case result of
      Left (_::IOException)->Left "Could not launch the default application."
      Right ()->Right ()
  where
    parse=withObject "resource" $ \o->do
      url<-o .:? "url"
      case url of
        Just text | validWebURL text->pure (Left text)
                  | otherwise->fail "Only HTTP(S) URLs can be opened"
        Nothing->do
          mime<-o .: "mime"
          extension<-maybe (fail "Unsupported file type") pure (lookup mime [(mimeType,ext) | (ext,mimeType)<-formats])
          encoded<-o .: "data"
          unless (T.length encoded<=11184812) (fail "File too large")
          bytes<-either fail pure (B64.decode (TE.encodeUtf8 encoded))
          unless (BS.length bytes<=8388608) (fail "File too large")
          pure (Right (extension,bytes))
