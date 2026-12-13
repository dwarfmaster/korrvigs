{-# LANGUAGE RecordWildCards #-}

module Korrvigs.Web.Entry.Note
  ( content,
    embed,
    getOpenParam,
    embedOpen,
    embedContent,
    aceRedirect,
    embedBody,
    embedLnk,
    resultWidget,
  )
where

import Control.Applicative ((<|>))
import Control.Lens
import Control.Monad
import Control.Monad.Extra (whenMaybe)
import Control.Monad.Loops (whileJust)
import Control.Monad.State
import Data.Aeson.Lens
import Data.Array
import Data.ByteString (ByteString)
import qualified Data.CaseInsensitive as CI
import qualified Data.Csv as Csv
import Data.Default
import Data.List
import qualified Data.Map as M
import Data.Maybe
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as Enc
import qualified Data.Text.Lazy as LT
import qualified Data.Text.Lazy.Encoding as LEnc
import Data.Time.Format
import Data.Time.LocalTime
import Data.Vector (Vector)
import qualified Data.Vector as V
import Korrvigs.Compute
import Korrvigs.Entry
import Korrvigs.File.SQL
import Korrvigs.Metadata
import Korrvigs.Metadata.Media
import Korrvigs.Metadata.Task
import Korrvigs.Monad
import Korrvigs.Monad.Collections
import Korrvigs.Monad.Syndicate
import Korrvigs.Note hiding (code, task)
import Korrvigs.Note.AST
import Korrvigs.Utils.JSON
import Korrvigs.Web.Backend
import qualified Korrvigs.Web.Entry.AddressBook as Abook
import qualified Korrvigs.Web.Entry.Calendar as Cal
import qualified Korrvigs.Web.Entry.Event as Event
import qualified Korrvigs.Web.Entry.File as File
import qualified Korrvigs.Web.Entry.Syndicate as Syn
import qualified Korrvigs.Web.JS.Ace as Ace
import qualified Korrvigs.Web.JS.ThreePipe as ThreePipe
import Korrvigs.Web.Public.Crypto (mkPublic)
import qualified Korrvigs.Web.Ressources as Rcs
import Korrvigs.Web.Routes
import Korrvigs.Web.Search.Results
import Korrvigs.Web.Widgets (applyAttr, embedPdf, openIcon, skyContent, skyStyle)
import qualified Korrvigs.Web.Widgets as Wdgs
import Opaleye hiding (min, not, null)
import Text.Blaze hiding ((!))
import qualified Text.Blaze.Html5 as Html
import qualified Text.Blaze.Html5.Attributes as Attr
import Text.Julius hiding (js)
import Yesod hiding (Attr, get, (.=))
import Yesod.Static hiding (embed)

data CompileState = CState
  { _noteCounter :: Int,
    _notes :: [(Int, [Block])],
    _topLevel :: Bool,
    _hdRootLevel :: Int,
    _currentLevel :: Int,
    _embedded :: Bool,
    _embeddedAt :: (Id, DeepEmbedLoc),
    _currentEntry :: Id,
    _currentDoc :: Document,
    _subLoc :: SubLoc,
    _subCount :: Int,
    _codeCount :: Int,
    _checkboxCount :: Int,
    _embedCount :: Int,
    _synCount :: Int,
    _openedSub :: SubLoc,
    _deepOpenedSub :: (DeepEmbedLoc, SubLoc),
    _editOpen :: Bool,
    _currentHeaderId :: Maybe Text,
    _editEnabled :: Bool,
    _replaceComputations :: Bool,
    _isComputation :: Text -> Bool
  }

makeLenses ''CompileState

initCState :: Document -> Id -> CompileState
initCState doc i =
  CState
    { _noteCounter = 1,
      _notes = [],
      _topLevel = True,
      _hdRootLevel = 0,
      _currentLevel = 0,
      _embedded = False,
      _embeddedAt = (i, DeepEmbedLoc []),
      _currentEntry = i,
      _currentDoc = doc,
      _subLoc = SubLoc [],
      _subCount = 0,
      _codeCount = 0,
      _checkboxCount = 0,
      _embedCount = 0,
      _synCount = 0,
      _openedSub = SubLoc [],
      _deepOpenedSub = (DeepEmbedLoc [], SubLoc []),
      _editOpen = False,
      _currentHeaderId = Nothing,
      _editEnabled = False,
      _replaceComputations = True,
      _isComputation = flip M.member $ doc ^. docComputations
    }

type CompileM = StateT CompileState Handler

runCompile :: CompileState -> CompileM Widget -> Handler Widget
runCompile = flip evalStateT

pushSide :: [Block] -> CompileM Int
pushSide side = do
  counter <- use noteCounter
  notes %= (:) (counter, side)
  noteCounter %= (+ 1)
  pure counter

asNested :: CompileM a -> CompileM a
asNested act = do
  tl <- use topLevel
  topLevel .= False
  r <- act
  topLevel .= tl
  pure r

popNote :: CompileM (Maybe (Int, [Block]))
popNote =
  use notes >>= \case
    [] -> pure Nothing
    (n : nts) -> notes .= nts >> pure (Just n)

withLevel :: Int -> CompileM a -> CompileM a
withLevel lvl act = do
  prev <- use currentLevel
  currentLevel .= lvl
  r <- act
  currentLevel .= prev
  pure r

embedLoc :: CompileM EmbedLoc
embedLoc = EmbedLoc <$> use subLoc <*> use embedCount

getOpenParam :: Handler (Maybe (Bool, DeepEmbedLoc, SubLoc))
getOpenParam = do
  let norm = (_Just . _2 %~ extractSubLoc) . (>>= either (const Nothing) Just)
  subLOpen <- norm <$> (fmap parseEmbeddedLoc <$> lookupGetParam "open")
  subLEdit <- norm <$> (fmap parseEmbeddedLoc <$> lookupGetParam "edit")
  pure $ case subLEdit <|> subLOpen of
    Nothing -> Nothing
    Just (embedL, subL) -> Just (isJust subLEdit, embedL, subL)

embed :: Int -> Note -> Handler (Widget, Checks)
embed lvl note = do
  (wdgs, checks, _, _) <- embedImpl lvl note
  pure (wdgs, checks)

embedImpl :: Int -> Note -> Handler (Widget, Checks, Text, Text)
embedImpl lvl note = do
  msubL <- getOpenParam
  embedOpen lvl note (note ^. noteEntry . entryName, DeepEmbedLoc []) msubL

embedOpen :: Int -> Note -> (Id, DeepEmbedLoc) -> Maybe (Bool, DeepEmbedLoc, SubLoc) -> Handler (Widget, Checks, Text, Text)
embedOpen lvl note embedAt opened = do
  let path = note ^. notePath
  mmd <- readNote path
  case mmd of
    Left err ->
      pure
        ( [whamlet|
        <p>
          Failed to load
          <em>#{path}
          :
        <code>
          #{err}
      |],
          def,
          "",
          ""
        )
    Right md -> do
      embedContent True True lvl opened embedAt (note ^. noteEntry . entryName) md (md ^. docContent) (md ^. docChecks)

embedContent :: Bool -> Bool -> Int -> Maybe (Bool, DeepEmbedLoc, SubLoc) -> (Id, DeepEmbedLoc) -> Id -> Document -> [Block] -> Checks -> Handler (Widget, Checks, Text, Text)
embedContent enableEdit repComps lvl subL embedAt i doc cnt checks = do
  let isEmbedded = lvl > 0
  let st' =
        initCState doc i
          & hdRootLevel .~ lvl
          & currentLevel .~ lvl
          & embedded .~ isEmbedded
          & embeddedAt .~ embedAt
          & editEnabled .~ enableEdit
          & replaceComputations .~ repComps
  let st = case subL of
        Just (edit, d, loc) ->
          st'
            & openedSub .~ maybe loc (view embedSub) (d ^? deepEmbed . _head)
            & deepOpenedSub .~ (d, loc)
            & editOpen .~ edit
        Nothing -> st'
  contentId <- newIdent
  firstId <- newIdent
  markdown <- runCompile st $ compileBlocksWithFirstId (Just firstId) cnt
  let w = do
        Ace.setup
        Rcs.mathjax StaticR
        Rcs.codeMenuCode StaticR
        Rcs.headerMenuCode StaticR
        [whamlet|
         $if not isEmbedded
           <p .checks-top>
             ^{checksDisplay checks}
        |]
        [whamlet|
          <div ##{contentId}>
            ^{markdown}
        |]
        unless isEmbedded $ do
          toWidgetHead skyStyle
          Wdgs.sectionLogic
          toWidget [julius|checkboxCleanSpans()|]
  pure (w, checks, contentId, firstId)

isEmbedOpen :: CompileM (Maybe (Bool, DeepEmbedLoc, SubLoc))
isEmbedOpen = do
  embedL <- embedLoc
  (openedL, subL) <- use deepOpenedSub
  edit <- use editOpen
  pure $
    if Just embedL == (openedL ^? deepEmbed . _head)
      then Just (edit, openedL & deepEmbed %~ drop 1, subL)
      else Nothing

content :: Note -> Handler (Widget, Text, Text)
content note = do
  (wdg, _, contentId, firstId) <- embedImpl 0 note
  pure (wdg, contentId, firstId)

-- The first widget correspond to the blocks before the first sub, and the second widget
-- to the other blocks.
compileBlocksImpl :: [Block] -> CompileM (Widget, Widget)
compileBlocksImpl bks = do
  startingWs <- mapM compileBlock starting
  otherWs <- mapM compileBlock other
  pure (mconcat startingWs, mconcat otherWs)
  where
    (starting, other) = splitStartingParagraph bks

compileBlocksWithFirstId :: Maybe Text -> [Block] -> CompileM Widget
compileBlocksWithFirstId firstId bks = do
  (contentFirstW, contentOtherW) <- compileBlocksImpl bks
  pure
    [whamlet|
    $maybe i <- firstId
      <div ##{i}>
        ^{contentFirstW}
    $nothing
      ^{contentFirstW}
    ^{contentOtherW}
    |]

compileBlocks :: [Block] -> CompileM Widget
compileBlocks = compileBlocksWithFirstId Nothing

compileBlock :: Block -> CompileM Widget
compileBlock bk = do
  bkW <- compileBlock' bk
  tl <- use topLevel
  sideW <-
    if tl
      then do
        notes %= reverse
        whileJust popNote $ \(cnt, note) -> do
          noteW <- asNested $ compileBlocks note
          pure
            [whamlet|
          <div .sidenote>
            <span .sidenote-number>
              #{cnt}
            ^{noteW}
        |]
      else pure []
  pure $ bkW <> mconcat sideW

compileBlock' :: Block -> CompileM Widget
compileBlock' (Para inls) = do
  inlsW <- compileInlines inls
  pure [whamlet|<p>^{inlsW}|]
compileBlock' (LineBlock lns) = do
  linesW <- mapM compileInlines lns
  pure
    [whamlet|
  <p>
    $forall line <- linesW
      ^{line}
      <hr>
  |]
compileBlock' (CodeBlock attr code) = do
  divId <- newIdent
  public <- lift isPublic
  enableEdit <- use editEnabled
  repComp <- use replaceComputations
  let edit = not public && enableEdit
  let language = fromMaybe "text" $ find Ace.isLanguage $ attr ^. attrClasses
  let displayKind = M.lookup "display" $ attr ^. attrMtdt
  let resWidget tp res = do
        i <- use currentEntry
        widget <- lift $ resultWidget i (attr ^. attrId) tp res
        pure ("computation-result" :: Text, widget)
  let skylight = lift $ pure $ ("sourceWrapper",) $ toWidget $ skyContent attr code
  widgets <-
    use currentDoc >>= \doc -> case if repComp then M.lookup (attr ^. attrId) (doc ^. docComputations) else Nothing of
      Just res -> case displayKind of
        Just ["code"] -> singleton . (True,) <$> skylight
        Just ["both"] -> do
          aceW <- skylight
          resW <- resWidget (res ^. cmpResType) (res ^. cmpResData)
          pure [(True, aceW), (False, resW)]
        _ -> singleton . (True,) <$> resWidget (res ^. cmpResType) (res ^. cmpResData)
      Nothing -> singleton . (True,) <$> skylight
  entry <- use currentEntry
  subL <- use subLoc
  codeO <- use codeCount
  let loc = LocCode $ CodeLoc subL codeO
  hdId <- use currentHeaderId
  (sourceEntry, embedL) <- use embeddedAt
  redirUrl <- lift $ aceRedirect sourceEntry hdId (embedL, subL)
  buttonId <- newIdent
  editFn <- newIdent
  editFnJs <-
    lift $
      Ace.editFn
        editFn
        divId
        language
        (NoteSubR (WId entry) $ WLoc loc)
        redirUrl
  let editW =
        if not edit
          then mempty
          else
            [whamlet|
    <div ##{buttonId} .edit-code>
      ⋯
  |]
  let cdId = attr ^. attrId
  attrs <- compileAttr attr
  codeCount %= (+ 1)
  isComp <- use isComputation
  render <- getUrlRender
  pure $ do
    when edit $ do
      editFnJs
      let quote = ("\"" <>) . (<> "\"")
      let codeJsUrl =
            if T.null cdId
              then "null"
              else quote $ render $ NoteNamedCodeR (WId entry) cdId
      let compJsUrl =
            if isComp cdId
              then quote $ render $ EntryComputeR (WId entry) cdId
              else "null"
      toWidget [julius|setupCodeMenu(#{buttonId}, #{rawJS editFn}, #{rawJS codeJsUrl}, #{rawJS compJsUrl}, "@{NoteCodeR (WId entry) (WLoc loc)}");|]

    [whamlet|
    $forall (edit,(cls,widget)) <- widgets
      <div ##{divId} class=#{cls} *{attrs}>
        $if edit
          ^{editW}
        ^{widget}
    |]
compileBlock' (BlockQuote bks) = do
  bksW <- compileBlocks bks
  pure [whamlet|<blockquote>^{bksW}|]
compileBlock' (OrderedList items) = do
  itemsW <- mapM compileBlocks items
  pure
    [whamlet|
  <ol>
    $forall item <- itemsW
      <li>^{item}
  |]
compileBlock' (BulletList items) = do
  itemsW <- mapM compileBlocks items
  pure
    [whamlet|
  <ul>
    $forall item <- itemsW
      <li>^{item}
  |]
compileBlock' (DefinitionList items) = do
  itemsW <- mapM (\(item, defs) -> (,) <$> compileInlines item <*> mapM compileBlocks defs) items
  pure
    [whamlet|
  <dl>
    $forall (item,defs) <- itemsW
      <dt>^{item}
      $forall def <- defs
        <dd>^{def}
  |]
compileBlock' (Figure attr caption fig) = do
  figW <- compileBlocks fig
  captionW <- compileBlocks caption
  attrs <- compileAttr attr
  pure
    [whamlet|
  <figure *{attrs}>
    ^{figW}
    <figcaption>^{captionW}
  |]
compileBlock' (Embed ref) = do
  recOpened <- isEmbedOpen
  embedL <- embedLoc
  (sourceEntry, embedAt') <- use embeddedAt
  embedCount %= (+ 1)
  resolveEmbedRef ref >>= \case
    Nothing -> pure mempty
    Just i -> do
      lnk <- lift $ embedLnk i
      lvl <- use currentLevel
      embedId <- newIdent
      let embedAt = embedAt' & deepEmbed %~ (<> [embedL])
      (widget, checks, _) <- lift $ embedBody i lvl recOpened (sourceEntry, embedAt)
      pure $ do
        propagateChecks embedId checks
        [whamlet|
    <div ##{embedId} .embedded>
      ^{lnk}
      ^{widget}
  |]
compileBlock' (EmbedHeader ref hdLvl) = do
  recOpened <- isEmbedOpen
  embedL <- embedLoc
  (sourceEntry, embedAt') <- use embeddedAt
  embedCount %= (+ 1)
  resolveEmbedRef ref >>= \case
    Nothing -> pure mempty
    Just i -> do
      rtLvl <- use hdRootLevel
      let lvl = hdLvl + rtLvl
      lnk <- lift $ embedLnk i
      let embedAt = embedAt' & deepEmbed %~ (<> [embedL])
      (widget, checks, title) <- lift $ embedBody i lvl recOpened (sourceEntry, embedAt)
      task <- lift $ loadTask i i title
      taskW <- lift $ Wdgs.taskWidget i (SubLoc []) task
      titleW <- lift $ compileHeader lvl [whamlet|^{taskW} #{fromMaybe "" title} ^{checksDisplay checks} ^{lnk}|]
      pure $ do
        let collapsedClass = [("class", "collapsed") | isNothing recOpened]
        embedId <- Wdgs.mkSection lvl collapsedClass [] titleW widget
        case task of
          Nothing -> propagateChecks embedId checks
          Just tk -> do
            let tkchecks =
                  Checks
                    (if tk ^. tskStatus == TaskTodo then 1 else 0)
                    (if tk ^. tskStatus == TaskImportant then 1 else 0)
                    (if tk ^. tskStatus == TaskOngoing then 1 else 0)
                    (if tk ^. tskStatus == TaskBlocked then 1 else 0)
                    (if tk ^. tskStatus == TaskDone then 1 else 0)
                    (if tk ^. tskStatus == TaskDont then 1 else 0)
            propagateChecks embedId tkchecks
compileBlock' (Collection col nm items) = do
  dat <- lift $ loadCollection col items
  let checks = foldr (updChecks . snd) def dat
  wdg <- lift $ displayResults col True dat
  i <- use currentEntry
  isEmbedded <- use embedded
  webId <- if isEmbedded then newIdent else pure nm
  cl <- lift $ colWidget i nm webId wdg
  pure $ do
    propagateChecks webId checks
    cl
  where
    updChecks :: OptionalSQLData -> Checks -> Checks
    updChecks dat = case dat ^. optTask >>= parseStatusName of
      Just TaskTodo -> ckTodo %~ (+ 1)
      Just TaskImportant -> ckImportant %~ (+ 1)
      Just TaskOngoing -> ckOngoing %~ (+ 1)
      Just TaskBlocked -> ckBlocked %~ (+ 1)
      Just TaskDone -> ckDone %~ (+ 1)
      Just TaskDont -> ckDont %~ (+ 1)
      Nothing -> id
compileBlock' (Syndicate nm onlyNew lim ids) = do
  entry <- use currentEntry
  subL <- use subLoc
  loc <- LocSyn . SynLoc subL <$> use synCount
  (sourceEntry, embedL) <- use embeddedAt
  render <- getUrlRenderParams
  let route = if T.null (unId sourceEntry) then HomeR else EntryR (WId sourceEntry)
  let redirUrl = render route [("open", renderEmbeddedLoc (embedL, subL))]
  synCount %= (+ 1)
  syns <- lift $ resolveSyndicate ids
  itemsWidget <-
    lift $
      Syn.renderItems syns $
        def
          & Syn.renderOnlyNew .~ onlyNew
          & Syn.renderShowSyndicate .~ True
          & Syn.renderLimitPerSyn .~ lim
  isEmbedded <- use embedded
  webId <- if isEmbedded then newIdent else pure nm
  buttonId <- newIdent
  pure $ do
    Rcs.synCode StaticR
    toWidget [julius|setupSynMenu(#{buttonId}, "@{NoteSubR (WId entry) (WLoc loc)}", #{redirUrl}, "@{NoteSyndicateSingleR (WId entry) nm}");|]
    [whamlet|
    <details .collection ##{webId} open="true">
      <summary>
        ##{nm}
        <span ##{buttonId} .edit-syn>
          ⋯
      ^{itemsWidget}
  |]
compileBlock' (Sub hd) = do
  -- Compute level shift
  rtLvl <- use hdRootLevel
  let lvl = rtLvl + hd ^. hdLevel
  -- Set header id
  let htmlId = hd ^. hdAttr . attrId
  let hdId = if T.null htmlId then Nothing else Just htmlId
  currentHeaderId .= hdId
  -- Render header content
  subC <- use subCount
  subCount .= 0
  subLoc . subOffsets %= (subC :)
  subL <- use subLoc
  oldCodeCount <- use codeCount
  codeCount .= 0
  oldCheckCount <- use checkboxCount
  checkboxCount .= 0
  oldEmbedCount <- use embedCount
  oldSynCount <- use synCount
  embedCount .= 0
  synCount .= 0
  firstId <- newIdent
  contentW <- withLevel lvl $ compileBlocksWithFirstId (Just firstId) $ hd ^. hdContent
  subLoc . subOffsets %= drop 1
  subCount .= subC + 1
  codeCount .= oldCodeCount
  checkboxCount .= oldCheckCount
  embedCount .= oldEmbedCount
  synCount .= oldSynCount
  -- Render header
  editIdent <- newIdent
  entry <- use currentEntry
  enableEdit <- use editEnabled
  embedAt <- use embeddedAt
  openedLoc <- use openedSub
  deepOpened <- use $ deepOpenedSub . _1 . deepEmbed
  shouldEdit <- use editOpen
  let openEdit = shouldEdit && subL == openedLoc && deepOpened == []
  hdW <- lift $ compileHead entry lvl hdId (hd ^. hdTitle) editIdent firstId openEdit (hd ^. hdTask) (hd ^. hdChecks) subL enableEdit embedAt
  let collapsedClass :: [Text] = ["collapsed" | not (subPrefix subL openedLoc)]
  let taskClass :: [Text] = ["task-section" | isJust (hd ^. hdTask)]
  classes <- compileAttrWithClasses (collapsedClass ++ taskClass) $ hd ^. hdAttr
  pure $ void $ Wdgs.mkSection lvl classes [("id", editIdent)] hdW contentW
compileBlock' (Table tbl) = do
  tableW <- compileTable (tbl ^. tableHeader) (tbl ^. tableFooter) (tbl ^. tableCells)
  captionW <- compileBlocks $ tbl ^. tableCaption
  attrs <- compileAttr $ tbl ^. tableAttr
  pure
    [whamlet|
  <figure *{attrs}>
    <table>
      ^{tableW}
    <figcaption>
      ^{captionW}
  |]

resolveEmbedRef :: Either Text Id -> CompileM (Maybe Id)
resolveEmbedRef (Right i) = pure $ Just i
resolveEmbedRef (Left mtdt) =
  preuse $ currentDoc . docMtdt . ix (CI.mk mtdt) . _JSON . to MkId

colWidget :: Id -> Text -> Text -> Widget -> Handler Widget
colWidget i nm webId widget = do
  pure
    [whamlet|
    <details .collection ##{webId} open="true">
      <summary>
        ##{nm}
        <a href=@{NoteColR (WId i) nm}>
          ^{openIcon}
      ^{widget}
  |]

propagateChecks :: Text -> Checks -> Widget
propagateChecks _ cks | cks == def = mempty
propagateChecks embedId cks =
  toWidget
    [julius|
    propagateChecks(#{embedId}, [#{todo}, #{important}, #{ongoing}, #{blocked}, #{done}, #{dont}])
  |]
  where
    jsInt :: Int -> RawJavascript
    jsInt = rawJS . show
    todo = jsInt $ cks ^. ckTodo
    important = jsInt $ cks ^. ckImportant
    ongoing = jsInt $ cks ^. ckOngoing
    blocked = jsInt $ cks ^. ckBlocked
    done = jsInt $ cks ^. ckDone
    dont = jsInt $ cks ^. ckDont

embedLnk :: Id -> Handler Widget
embedLnk i = do
  url <- mkPublic $ EntryR $ WId i
  pure
    [whamlet|
  <a href=@{url}>
    <code>
      @#{unId i}
|]

embedBody :: Id -> Int -> Maybe (Bool, DeepEmbedLoc, SubLoc) -> (Id, DeepEmbedLoc) -> Handler (Widget, Checks, Maybe Text)
embedBody i lvl opened embedAt =
  load i >>= \case
    Nothing -> pure (mempty, def, Nothing)
    Just entry -> do
      let title = entry ^. entryTitle
      case entry ^. entryKindData of
        FileD file -> (,def,title) <$> File.embed lvl file
        EventD event -> (,def,title) <$> Event.embed lvl event
        CalendarD cal -> (,def,title) <$> Cal.embed lvl cal
        NoteD note -> (\(w, c, _, _) -> (w, c, title)) <$> embedOpen lvl note embedAt opened
        SyndicateD syn -> (,def,title) <$> Syn.embed lvl syn
        AddressBookD abook -> (,def,title) <$> Abook.embed lvl abook

compileAttrWithClasses :: [Text] -> Attr -> CompileM [(Text, Text)]
compileAttrWithClasses cls attr = do
  isEmbedded <- use embedded
  pure $
    [("id", attr ^. attrId) | not (T.null $ attr ^. attrId) && not isEmbedded]
      ++ [("class", T.intercalate " " $ cls ++ (attr ^. attrClasses))]

compileAttr :: Attr -> CompileM [(Text, Text)]
compileAttr = compileAttrWithClasses []

compileAttr' :: Attr -> Html -> CompileM Html
compileAttr' (MkAttr i clss _) html = do
  isEmbedded <- use embedded
  uId <- if isEmbedded then pure "" else pure i
  pure $ applyId uId . applyClasses $ html
  where
    applyId usedId = if T.null usedId then id else applyAttr $ Attr.id $ textValue usedId
    applyClasses = if null clss then id else applyAttr $ Attr.class_ $ textValue $ T.intercalate " " clss

compileHead :: Id -> Int -> Maybe Text -> Text -> Text -> Text -> Bool -> Maybe Task -> Checks -> SubLoc -> Bool -> (Id, DeepEmbedLoc) -> Handler Widget
compileHead entry n hdId t edit editFirst openEdit task checks subL enableEdit (sourceEntry, embedL) = do
  public <- isPublic
  editFn <- if enableEdit then newIdent else pure "null"
  editFirstFn <- if enableEdit then newIdent else pure "null"
  menuW <- whenMaybe (not public) $ do
    -- Edit
    redirUrl <- aceRedirect sourceEntry hdId (embedL, subL)
    editFnJs <-
      if enableEdit
        then Ace.editFn editFn edit "pandoc" link redirUrl
        else pure mempty
    editFnFirstJs <-
      if enableEdit
        then Ace.editFn editFirstFn editFirst "pandoc" (NoteSubR (WId entry) $ WLoc $ LocFirst $ FirstLoc subL) redirUrl
        else pure mempty
    -- Open
    render <- getUrlRender
    let openUrl = case hdId of
          Just i -> quote $ render $ NoteNamedSubR (WId entry) i
          Nothing -> "null"
    -- Menu button
    buttonId <- newIdent
    pure $ do
      editFnJs
      editFnFirstJs
      let route = if T.null (unId sourceEntry) then HomeR else EntryR (WId sourceEntry)
      toWidget [julius|setupHeaderMenu(#{buttonId}, #{rawJS editFn}, #{rawJS editFirstFn}, #{rawJS openUrl}, "@{NoteSubActR (WId entry) (WLoc (LocSub subL))}", "@{route}", #{renderDeepEmbedLoc embedL});|]
      [whamlet|<span ##{buttonId} .hd-menu>⋯</span>|]
  tsk <- Wdgs.taskWidget entry subL task
  hd <- compileHeader n [whamlet|^{tsk} #{t} ^{scheduledW task} ^{deadlineW task} ^{checksDisplay checks} ^{fromMaybe mempty menuW}|]
  pure $ do
    hd
    when (enableEdit && openEdit) $ toWidget [julius|#{rawJS editFn}();|]
  where
    quote :: Text -> Text
    quote = ("\"" <>) . (<> "\"")
    link :: Route WebData
    link =
      if null (subL ^. subOffsets)
        then NoteR (WId entry)
        else NoteSubR (WId entry) $ WLoc $ LocSub subL
    deadlineW tsk =
      maybe mempty (timeIcon "deadline") $ tsk ^? _Just . tskDeadline . _Just
    scheduledW tsk =
      maybe mempty (timeIcon "scheduled") $ tsk ^? _Just . tskScheduled . _Just
    timeIcon :: Text -> ZonedTime -> Widget
    timeIcon ic tm =
      let time = formatTime defaultTimeLocale "%R, %A %d, %B" tm
       in [whamlet|
        <img .icon .hdicon src=@{StaticR (StaticRoute ["icons", ic <> ".png"] [])} title=#{time}>
      |]

compileHeader :: Int -> Widget -> Handler Widget
compileHeader 0 tit =
  pure [whamlet|<h1> ^{Wdgs.headerSymbol "●"} ^{tit}|]
compileHeader 1 tit =
  pure [whamlet|<h2> ^{Wdgs.headerSymbol "◉"} ^{tit}|]
compileHeader 2 tit =
  pure [whamlet|<h3> ^{Wdgs.headerSymbol "✿"} ^{tit}|]
compileHeader 3 tit =
  pure [whamlet|<h4> ^{Wdgs.headerSymbol "✸"} ^{tit}|]
compileHeader 4 tit =
  pure [whamlet|<h5> ^{Wdgs.headerSymbol "○"} ^{tit}|]
compileHeader 5 tit =
  pure [whamlet|<h6> ^{Wdgs.headerSymbol "◆"} ^{tit}|]
compileHeader _ tit =
  pure [whamlet|<h6> ^{Wdgs.headerSymbol "◇"} ^{tit}|]

aceRedirect :: Id -> Maybe Text -> (DeepEmbedLoc, SubLoc) -> Handler Text
aceRedirect i mhdId (dp, loc) = do
  render <- getUrlRenderParams
  let route = if T.null (unId i) then HomeR else EntryR (WId i)
  let url = render route [("open", renderEmbeddedLoc (dp, loc))]
  pure $ case mhdId of
    Nothing -> url
    Just hdId -> url <> "#" <> hdId

checksDisplay :: Checks -> Widget
checksDisplay (Checks todo important ongoing blocked done dont) =
  [whamlet|
    <span .checks-count>
      <span class=important-count>#{show important}</span>/<span class=todo-count>#{show todo}</span>/<span class=ongoing-count>#{show ongoing}</span>/<span class=blocked-count>#{show blocked}</span>/<span class=done-count>#{show done}</span>/<span class=dont-count>#{show dont}</span>
  |]

compileTable :: Int -> Int -> Array (Int, Int) Cell -> CompileM Widget
compileTable header footer cells = do
  rowsW <- mapM (\row -> compileTableRow (isHeader row) cells row) rows
  pure
    [whamlet|
  $forall row <- rowsW
    <tr>
      ^{row}
  |]
  where
    isHeader row = row <= header || row >= footer
    nrows = bounds cells ^. _2 . _2
    rows = [1 .. nrows]

compileTableRow :: Bool -> Array (Int, Int) Cell -> Int -> CompileM Widget
compileTableRow isHeader cells row =
  fmap mconcat $ forM [1 .. ncols] $ \col -> do
    let cell = cells ! (col, row)
    if cell ^. cellOrig == (col, row)
      then do
        let cattrs :: [(Text, Text)] =
              [("colspan", T.pack . show $ cell ^. cellWidth) | cell ^. cellWidth > 1]
                ++ [("rowspan", T.pack . show $ cell ^. cellHeight) | cell ^. cellHeight > 1]
        dat <- compileBlocks $ cell ^. cellData
        if isHeader
          then pure [whamlet|<th *{cattrs}>^{dat}|]
          else pure [whamlet|<td *{cattrs}>^{dat}|]
      else pure mempty
  where
    ncols = bounds cells ^. _2 . _1

compileInlines :: [Inline] -> CompileM Widget
compileInlines inls = do
  (c, w) <- compileInlines' inls
  pure $ do
    w
    toWidget c

compileInlines' :: [Inline] -> CompileM (Html, Widget)
compileInlines' = foldM (\w i -> sidecat w <$> compileInline i) mempty
  where
    sidecat :: (Html, Widget) -> (Html, Widget) -> (Html, Widget)
    sidecat (c1, w1) (c2, w2) = (c1 <> c2, w1 <> w2)

compileInline :: Inline -> CompileM (Html, Widget)
compileInline (Plain txt) = pure (toMarkup txt, mempty)
compileInline (Styled Emph inls) = do
  (inlsH, inlsW) <- compileInlines' inls
  pure (Html.em inlsH, inlsW)
compileInline (Styled Quote inls) = do
  (inlsH, inlsW) <- compileInlines' inls
  pure (Html.q inlsH, inlsW)
compileInline (Styled SubScript inls) = do
  (inlsH, inlsW) <- compileInlines' inls
  pure (Html.sub inlsH, inlsW)
compileInline (Styled SuperScript inls) = do
  (inlsH, inlsW) <- compileInlines' inls
  pure (Html.sup inlsH, inlsW)
compileInline (Code attr txt) = do
  html <- compileAttr' attr $ Html.code $ toMarkup txt
  pure (html, mempty)
compileInline (Link attr inls tgt vw) = do
  (inlsH, inlsW) <- compileInlines' inls
  render <- getUrlRenderParams
  let link = case vw of
        ViewEntry -> render (EntryR $ WId tgt) []
        ViewSyndicate -> render (NoteSyndicateR $ WId tgt) []
        ViewSyndicateUnread -> render (NoteSyndicateR $ WId tgt) [("unread", "")]
  html <- compileAttr' attr $ Html.a inlsH
  lift isPublic >>= \case
    False -> pure (applyAttr (Attr.href $ toValue link) html, inlsW)
    True -> do
      isFile <- lift $ rSelectOne $ do
        file <- selectTable filesTable
        nm <- nameFor $ file ^. sqlFileId
        where_ $ nm .== sqlId tgt
        pure ()
      hasUrl <- lift $ rSelectMtdt Url tgt
      case (isFile, hasUrl) of
        (Nothing, Nothing) -> pure (inlsH, inlsW)
        (_, Just url) -> plainLink (Just inls) url
        (Just (), _) -> do
          route <- lift $ mkPublic $ EntryDownloadR $ WId tgt
          let pubLink = textValue $ render route []
          pure (applyAttr (Attr.href pubLink) html, inlsW)
compileInline (Cite i) = do
  render <- getUrlRender
  let link = textValue $ render $ EntryR $ WId i
  lift isPublic >>= \case
    False -> pure (applyAttr (Attr.href link) $ Html.a $ toMarkup $ unId i, mempty)
    True -> pure (toMarkup $ unId i, mempty)
compileInline (MtdtLink mtitle mtdt) = do
  i <- use currentEntry
  mtdtVal <- lift $ rSelectOne $ do
    m <- selectTable entriesMetadataTable
    sqlI <- selectEntryId i
    where_ $ m ^. sqlEntry .== sqlI
    where_ $ m ^. sqlKey .== sqlStrictText mtdt
    pure $ sqlJsonToText $ toNullable $ m ^. sqlValue
  case mtdtVal of
    Just (Just url) -> plainLink mtitle url
    _ -> pure (mempty, mempty)
compileInline (DateLink mtitle day) = do
  render <- getUrlRender
  let url = render $ DateByDayR day
  let date = formatTime defaultTimeLocale "%Y-%m-%d" day
  let title = Just $ fromMaybe [Plain $ T.pack date] mtitle
  plainLink title url
compileInline (MailtoLink mtitle mail) =
  plainLink mtitle $ "mailto:" <> mail
compileInline (PlainLink mtitle uri) =
  plainLink mtitle $ T.pack $ show uri
compileInline Space = pure (toMarkup (" " :: Text), mempty)
compileInline Break = pure (Html.br, mempty)
compileInline (DisplayMath mth) = pure (toMarkup $ "$$" <> mth <> "$$", mempty)
compileInline (InlineMath mth) = pure (toMarkup $ "\\(" <> mth <> "\\)", mempty)
compileInline (Sidenote side) = do
  note <- pushSide side
  pure (applyAttr (Attr.class_ "sidenote-ref") $ Html.span $ toMarkup $ show note, mempty)
compileInline (Check ck) = do
  loc <- CheckLoc <$> use subLoc <*> use checkboxCount
  entry <- use currentEntry
  checkboxCount += 1
  (h, w, _) <- lift $ Wdgs.checkBox ck $ NoteSubR (WId entry) $ WLoc $ LocCheck loc
  public <- lift isPublic
  pure (h, if public then mempty else w)

plainLink :: Maybe [Inline] -> Text -> CompileM (Html, Widget)
plainLink mtitle url = do
  (titleH, titleW) <- case mtitle of
    Just t -> compileInlines' t
    Nothing -> pure (toMarkup url, mempty)
  pure (applyAttr (Attr.class_ "outgoing") $ applyAttr (Attr.href $ textValue url) $ Html.a titleH, titleW)

resultWidget :: Id -> Text -> RunnableType -> RunnableResult -> Handler Widget
resultWidget _ _ _ (ResultError err) =
  pure [whamlet|<pre>ERROR: #{err}</pre>|]
resultWidget _ _ RunError _ = pure mempty
resultWidget i cmp ScalarImage _ =
  pure [whamlet|<img src=@{EntryComputeR (WId i) cmp} .computation-img>|]
resultWidget i cmp ScalarGraphic _ =
  pure [whamlet|<img src=@{EntryComputeR (WId i) cmp} .computation-img>|]
resultWidget i cmp VectorGraphic _ =
  pure [whamlet|<img src=@{EntryComputeR (WId i) cmp} .computation-img>|]
resultWidget i cmp ArbitraryJson _ =
  pure $ do
    Rcs.andypfJsonViewer StaticR
    [whamlet|
      <andypf-json-viewer
        indent="2"
        expanded="false"
        theme="default-dark"
        show-data-types="true"
        show-toolbar="false"
        expand-icon-type="arrow"
        show-copy="true"
        show-size="true"
        data=@{EntryComputeR (WId i) cmp}>
    |]
resultWidget _ _ ArbitraryText (ResultText txt) =
  pure [whamlet|<pre>#{txt}</pre>|]
resultWidget _ _ ArbitraryText _ = pure mempty
resultWidget _ _ TabularCsv (ResultText txt) =
  case Csv.decode Csv.NoHeader (LEnc.encodeUtf8 $ LT.fromStrict txt) of
    Left _ -> pure mempty
    Right (csv :: Vector (Vector ByteString)) ->
      pure
        [whamlet|
        <table>
          <thead>
            $forall line <- V.take 1 csv
              <tr>
                $forall item <- line
                  <th>
                    #{Enc.decodeUtf8Lenient item}
          <tbody>
            $forall line <- V.drop 1 csv
              <tr>
                $forall item <- line
                  <td>
                    #{Enc.decodeUtf8Lenient item}
      |]
resultWidget _ _ TabularCsv _ = pure mempty
resultWidget i cmp Model3D _ =
  ThreePipe.viewer $ EntryComputeNamedR (WId i) cmp "model.glb"
resultWidget i cmp VectorDocument _ =
  pure $ embedPdf $ EntryComputeR (WId i) cmp
