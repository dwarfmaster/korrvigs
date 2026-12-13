module Korrvigs.Note.Sync where

import Control.Applicative
import Control.Arrow (first, (&&&))
import Control.Lens
import Control.Monad (void, when)
import Control.Monad.IO.Class
import Data.Aeson
import Data.ByteString.Lazy (writeFile)
import qualified Data.CaseInsensitive as CI
import Data.Default
import Data.Foldable
import Data.Map (Map)
import qualified Data.Map as M
import Data.Maybe
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock
import Data.Time.LocalTime
import Korrvigs.Compute.Runnable
import Korrvigs.Compute.SQL
import Korrvigs.Compute.Type
import Korrvigs.Entry
import Korrvigs.Kind
import Korrvigs.Metadata.Task
import Korrvigs.Monad
import Korrvigs.Note.AST
import Korrvigs.Note.Code (toRunnable, updateRefInAttr, updateRefInTangledCode)
import Korrvigs.Note.Helpers
import Korrvigs.Note.Loc (SubLoc (..), renderSubLoc)
import Korrvigs.Note.Pandoc
import Korrvigs.Note.Render (writeNoteLazy)
import Korrvigs.Note.SQL
import Korrvigs.Query
import Korrvigs.Utils (recursiveRemoveFile)
import Korrvigs.Utils.DateTree
import Korrvigs.Utils.JSON
import Korrvigs.Utils.Time
import Opaleye (Insert (..), doNothing, rCount, toFields)
import System.Directory (doesFileExist)
import System.FilePath (joinPath, takeBaseName)
import Prelude hiding (writeFile)

noteIdFromPath :: FilePath -> Id
noteIdFromPath = MkId . T.pack . takeBaseName

remove :: (MonadKorrvigs m) => Note -> m ()
remove note = do
  let path = note ^. notePath
  rt <- noteDirectory
  exists <- liftIO $ doesFileExist path
  when exists $ recursiveRemoveFile rt path

noteDirectory :: (MonadKorrvigs m) => m FilePath
noteDirectory = joinPath . (: ["notes"]) <$> root

noteTreeType :: DateTreeType
noteTreeType = def & dtYear .~ True & dtMonth .~ True

allNotes :: (MonadKorrvigs m) => m [FilePath]
allNotes = do
  rt <- noteDirectory
  let dtt = noteTreeType
  files <- listFiles rt dtt
  pure $ (^. _1) <$> files

list :: (MonadKorrvigs m) => m (Set FilePath)
list = S.fromList <$> allNotes

syncOne :: (MonadKorrvigs m) => Id -> FilePath -> Int -> m SyncData
syncOne i path sqlI = do
  doc <- readNote path >>= throwEither (KCantLoad i)
  syncDocument i path sqlI doc

mkTaskRow :: Int -> [Int] -> Task -> NoteTaskRow
mkTaskRow sqlI offsets tsk =
  NoteTaskRow
    { _noteTaskNote = sqlI,
      _noteTaskTitle = tsk ^. tskLabel,
      _noteTaskRef = renderSubLoc $ SubLoc (reverse offsets),
      _noteTaskStatus = renderTaskStatus $ tsk ^. tskStatus,
      _noteTaskScheduled = tsk ^. tskScheduled,
      _noteTaskDeadline = tsk ^. tskDeadline,
      _noteTaskStarted = tsk ^. tskStarted,
      _noteTaskFinished = tsk ^. tskFinished
    }

taskRows :: Int -> Document -> [NoteTaskRow]
taskRows sqlI = rec [] . view docContent
  where
    taskRowsImpl :: [Int] -> Header -> [NoteTaskRow]
    taskRowsImpl offsets hd =
      toList (mkTaskRow sqlI (reverse offsets) <$> hd ^. hdTask) <> rec offsets (hd ^. hdContent)
    rec :: [Int] -> [Block] -> [NoteTaskRow]
    rec offsets bks =
      flip concatMap (zip (bks ^.. each . _Sub) [(0 :: Int) ..]) $
        \(hd, c) -> taskRowsImpl (c : offsets) hd

syncDocument :: (MonadKorrvigs m) => Id -> FilePath -> Int -> Document -> m SyncData
syncDocument i path sqlI doc = do
  let mtdt = doc ^. docMtdt
  let geom = fromJSONM =<< mtdt ^. at "geometry"
  let day = dayToZonedTime utc <$> (fromJSONM =<< mtdt ^. at "date")
  let zt = fromJSONM =<< mtdt ^. at "date"
  let tm = zt <|> day
  let dur = fromJSONM =<< mtdt ^. at "duration"
  let title = Just $ doc ^. docTitle
  let erow = EntryRow (Just sqlI) Note i tm dur geom Nothing title :: EntryRowW
  let mtdt' = foldr M.delete mtdt ["geometry", "date", "duration"]
  let mrows = M.toList mtdt'
  let nrow = NoteRow sqlI path (M.keys $ doc ^. docCollections) :: NoteRow
  let mkCmp (code, (autorun, rbl)) =
        let result = M.lookup code $ doc ^. docComputations
         in (code, (autorun, view cmpResDate <$> result, view cmpResRuntime <$> result, rbl ^. runType, runDeps rbl))
  let cmps =
        doc
          ^.. docContent
            . each
            . bkSubBlocks
            . _CodeBlock
            . to (view (_1 . attrId) &&& (view (_1 . attrMtdt . at "autorun" . to (>>= listToMaybe)) &&& uncurry toRunnable))
            . to raiseMaybe
            . _Just
            . filtered (not . T.null . view _1)
            . to mkCmp
  let insertNoteRow =
        Insert
          { iTable = notesTable,
            iRows = [toFields nrow],
            iReturning = rCount,
            iOnConflict = Just doNothing
          }
  let crows = (\(col, items) -> NoteColRow sqlI col <$> items) =<< M.toList (doc ^. docCollections) :: [NoteColRow]
  let insertColRows =
        Insert
          { iTable = notesCollectionsTable,
            iRows = toFields <$> crows,
            iReturning = rCount,
            iOnConflict = Just doNothing
          }
  let insertTaskRows =
        Insert
          { iTable = notesTasksTable,
            iRows = toFields <$> taskRows sqlI doc,
            iReturning = rCount,
            iOnConflict = Just doNothing
          }
  let txt = renderDocument doc
  pure $ SyncData erow [insertNoteRow, insertColRows, insertTaskRows] mrows (Just txt) (S.toList $ doc ^. docParents) (S.toList $ doc ^. docRefTo) (M.fromList cmps)
  where
    raiseMaybe (_, (_, Nothing)) = Nothing
    raiseMaybe (a, (b, Just c)) = Just (a, (b, c))

updateImpl' :: (MonadKorrvigs m) => Note -> (Document -> m (Document, a)) -> m a
updateImpl' note f = do
  let path = note ^. notePath
  let i = note ^. noteEntry . entryName
  doc <- readNote path >>= throwEither (KCantLoad i)
  (ndoc, r) <- f doc
  liftIO $ writeFile path $ writeNoteLazy ndoc
  pure r

updateImpl :: (MonadKorrvigs m) => Note -> (Document -> m Document) -> m ()
updateImpl note f = void $ updateImpl' note $ fmap (,()) . f

updateMetadata :: (MonadKorrvigs m) => Note -> Map Text Value -> [Text] -> m ()
updateMetadata note upd rm = updateImpl note $ pure . ndoc
  where
    updCi = M.fromList $ first CI.mk <$> M.toList upd
    rmCi = CI.mk <$> rm
    ndoc = docMtdt %~ M.union updCi . flip (foldr M.delete) rmCi

updateParents :: (MonadKorrvigs m) => Note -> [Id] -> [Id] -> m ()
updateParents note toAdd toRm = updateImpl note $ pure . upd
  where
    updParents = foldr (.) id $ fmap S.insert toAdd ++ fmap S.delete toRm
    upd = docParents %~ updParents

updateDate :: (MonadKorrvigs m) => Note -> Maybe ZonedTime -> m ()
updateDate note ntime =
  updateImpl note $ pure . (docMtdt . at "date" .~ (toJSON <$> ntime))

updateDuration :: (MonadKorrvigs m) => Note -> Maybe CalendarDiffTime -> m ()
updateDuration note ndur =
  updateImpl note $ pure . (docMtdt . at "duration" .~ (toJSON <$> ndur))

updateRef :: (MonadKorrvigs m) => Note -> Id -> Maybe Id -> m ()
updateRef note old new =
  updateImpl note $
    pure
      . (docMtdt %~ updateInMetadata old new)
      . (docParents %~ upd)
      . (docContent %~ mapMaybe (updateRefBlock old new))
  where
    upd s = if S.member old s then maybe id S.insert new (S.delete old s) else s

updateRefBlock :: Id -> Maybe Id -> Block -> Maybe Block
updateRefBlock old new (Para inls) = pure $ Para $ updateRefInline old new =<< inls
updateRefBlock old new (LineBlock inls) =
  pure $ LineBlock $ (>>= updateRefInline old new) <$> inls
updateRefBlock old new (CodeBlock attr code) =
  pure $
    CodeBlock (updateRefInAttr old new attr) $
      if "tangle" `elem` (attr ^. attrClasses)
        then updateRefInTangledCode old new code
        else code
updateRefBlock old new (OrderedList cases) =
  pure $ OrderedList $ mapMaybe (updateRefBlock old new) <$> cases
updateRefBlock old new (BulletList cases) =
  pure $ BulletList $ mapMaybe (updateRefBlock old new) <$> cases
updateRefBlock old new (DefinitionList cases) =
  pure $ DefinitionList $ updateCase <$> cases
  where
    updateCase (inls, bks) = (updateRefInline old new =<< inls, mapMaybe (updateRefBlock old new) <$> bks)
updateRefBlock old new (Figure attr caption bks) =
  pure $ Figure attr (mapMaybe (updateRefBlock old new) caption) (mapMaybe (updateRefBlock old new) bks)
updateRefBlock old new (Embed (Right i)) | i == old = Embed . Right <$> new
updateRefBlock old new (EmbedHeader (Right i) lvl)
  | i == old =
      EmbedHeader . Right <$> new <*> pure lvl
updateRefBlock old new (Collection col i items) =
  pure $ Collection col i $ mapMaybe updateItem items
  where
    updateItem (ColItemEntry it) | it == old = ColItemEntry <$> new
    updateItem (ColItemInclude it txt) | it == old = ColItemInclude <$> new <*> pure txt
    updateItem (ColItemQuery q) = pure $ ColItemQuery $ updateQuery old new q
    updateItem (ColItemSubOf it) | it == old = ColItemSubOf <$> new
    updateItem c = pure c
updateRefBlock old new (Sub hd) =
  pure $ Sub $ hd & hdContent %~ mapMaybe (updateRefBlock old new)
updateRefBlock old new (Table tbl) =
  pure $ Table $ tbl & tableCells . each . cellData %~ mapMaybe (updateRefBlock old new)
updateRefBlock _ _ bk = pure bk

updateRefInline :: Id -> Maybe Id -> Inline -> [Inline]
updateRefInline old new (Styled style inls) =
  pure $ Styled style $ updateRefInline old new =<< inls
updateRefInline old new (Link attr inls i vw)
  | old == i =
      let ninls = updateRefInline old new =<< inls
       in case new of
            Nothing -> ninls
            Just nw -> [Link attr ninls nw vw]
updateRefInline old new (PlainLink (Just inls) uri) =
  pure $ PlainLink (Just $ updateRefInline old new =<< inls) uri
updateRefInline old new (Sidenote bks) =
  pure $ Sidenote $ mapMaybe (updateRefBlock old new) bks
updateRefInline _ _ inl = [inl]

updateQuery :: Id -> Maybe Id -> Query -> Query
updateQuery old new q =
  q
    & queryId %~ mapMaybe upd
    & querySubOf . _Just . relOther %~ updateQuery old new
    & queryParentOf . _Just . relOther %~ updateQuery old new
    & queryMentioning . _Just . relOther %~ updateQuery old new
    & queryMentionedBy . _Just . relOther %~ updateQuery old new
  where
    upd i | i == old = new
    upd i = Just i

updateTitle :: (MonadKorrvigs m) => Note -> Maybe Text -> m ()
updateTitle _ Nothing = pure ()
updateTitle note (Just ntitle) = updateImpl note $ pure . (docTitle .~ ntitle)

getComputation :: (MonadKorrvigs m) => Note -> Text -> m (Maybe Computation)
getComputation note cmp = do
  let i = note ^. noteEntry . entryName
  doc <- readNote (note ^. notePath) >>= throwEither (KCantLoad i)
  let code = doc ^? docContent . each . bkSubBlocks . _CodeBlock . filtered (\(attr, _) -> attr ^. attrId == cmp)
  let mrbl = code >>= uncurry toRunnable
  case mrbl of
    Nothing -> pure Nothing
    Just rbl ->
      pure $
        Just $
          Computation
            { _cmpEntry = i,
              _cmpName = cmp,
              _cmpRun = rbl,
              _cmpResult = doc ^. docComputations . at cmp,
              _cmpAutorun = code ^? _Just . _1 . attrMtdt . ix "autorun" . to listToMaybe . _Just
            }

storeComputationResult :: (MonadKorrvigs m) => Note -> Text -> RunnableType -> Hash -> UTCTime -> Int -> RunnableResult -> m ()
storeComputationResult note cmp tp hash date time res =
  updateImpl note $ pure . (docComputations . at cmp ?~ ComputationResult tp hash date time res)

clearComputationsResult :: (MonadKorrvigs m) => Note -> [Text] -> m ()
clearComputationsResult note cmps =
  updateImpl note $ pure . (docComputations %~ (`M.difference` (M.fromList $ (,()) <$> cmps)))
