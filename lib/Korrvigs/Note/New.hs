module Korrvigs.Note.New
  ( new,
    NewNote (..),
    nnEntry,
    nnTitle,
    nnTitleOverride,
    nnIgnoreUrl,
    nnAllowDuplicateTitle,
    nnContent,
    moveFile,
  )
where

import Control.Lens
import Control.Monad
import Control.Monad.IO.Class
import Data.Aeson
import Data.Aeson.Lens
import Data.CaseInsensitive (CI)
import qualified Data.CaseInsensitive as CI
import Data.Default
import Data.Foldable
import Data.List (intersperse)
import Data.Map (Map)
import qualified Data.Map as M
import Data.Maybe
import Data.Monoid
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.LocalTime
import Korrvigs.Entry
import Korrvigs.Entry.New
import Korrvigs.File.New hiding (moveFile, new)
import Korrvigs.Kind
import Korrvigs.Log
import Korrvigs.Metadata
import Korrvigs.Metadata.Media
import Korrvigs.Monad
import Korrvigs.Monad.Sync
import Korrvigs.Note.AST
import qualified Korrvigs.Note.Download as Dl
import Korrvigs.Note.Render
import Korrvigs.Note.SQL
import Korrvigs.Note.Sync
import Korrvigs.Utils (recursiveRemoveFile)
import Korrvigs.Utils.DateTree
import Korrvigs.Utils.Time
import Opaleye hiding (not, null)
import Prelude hiding (log)

data NewNote = NewNote
  { _nnEntry :: NewEntry,
    _nnTitle :: Text,
    _nnTitleOverride :: Bool,
    _nnIgnoreUrl :: Bool,
    _nnAllowDuplicateTitle :: Bool,
    _nnContent :: [Block]
  }

makeLenses ''NewNote

new :: (MonadKorrvigs m) => NewNote -> m Id
new note | not (note ^. nnAllowDuplicateTitle) = $withLogContext ("Creating note \"" <> note ^. nnTitle <> "\"") $ do
  mi <- rSelect $ do
    entry <- selectTable entriesTable
    where_ $ entry ^. sqlEntryKind .== sqlKind Note
    where_ $ matchNullable (sqlBool False) (.== sqlStrictText (note ^. nnTitle)) $ entry ^. sqlEntryTitle
    pure $ entry ^. sqlEntryName
  case mi of
    (i : _) -> do
      $log $ EntryAlreadyExistsEvent Note i
      pure i
    [] -> create note
new note = create note

initContent :: Map (CI Text) Value -> [Block]
initContent mtdt =
  mconcat
    [ [Para [MtdtLink Nothing (mtdtSqlName Url)] | _ <- get Url],
      [Embed (Left $ mtdtSqlName Cover) | M.member (mtdtName Cover) mtdt],
      [Para (mkContent txt) | txt <- get Abstract]
    ]
  where
    get :: (ExtraMetadata mt, MtdtType mt ~ a, FromJSON a) => mt -> [a]
    get m = toList $ extractMtdt m mtdt
    mkContent :: Text -> [Inline]
    mkContent = intersperse Space . fmap Plain . filter (not . T.null) . T.split (== ' ')

create :: (MonadKorrvigs m) => NewNote -> m Id
create note = do
  extracted <- case note ^? nnEntry . neMtdt . at (mtdtName Url) . _Just . _String of
    Just url | not (note ^. nnIgnoreUrl) -> Dl.downloadInformation url
    _ -> pure mempty
  let nentry' = appEndo extracted $ note ^. nnEntry
  let title =
        if note ^. nnTitleOverride
          then fromMaybe (note ^. nnTitle) $ nentry' ^. neTitle
          else note ^. nnTitle
  $logTrace $ MiscEvent $ "Note title: " <> title
  nentry <- applyCover nentry' $ Just title
  idmk' <- applyNewEntry nentry (imk $ choosePrefix PrefixNote)
  let idmk = idmk' & idTitle ?~ title
  i <- newId idmk
  tz <- liftIO getCurrentTimeZone
  let mtdt =
        useMtdt nentry $
          mconcat
            [ maybe M.empty (M.singleton (mtdtName Language) . toJSON) (nentry ^. neLanguage),
              maybe M.empty (M.singleton (CI.mk "date") . toJSON . dayToZonedTime tz) (nentry ^. neDate)
            ]
  let doc =
        Document
          { _docMtdt = mtdt,
            _docContent = initContent mtdt <> note ^. nnContent,
            _docTitle = title,
            _docRefTo = S.empty,
            _docChecks = def,
            _docParents = S.fromList $ nentry ^. neParents,
            _docTask = Nothing,
            _docCollections = M.empty,
            _docNamedSubs = S.empty,
            _docNamedCode = S.empty,
            _docComputations = M.empty
          }
  let bs = writeNoteLazy doc
  rt <- noteDirectory
  path <- storeFile rt noteTreeType (nentry ^. neDate) (unId i <> ".md") $ FileLazy bs
  $logTrace $ MiscEvent $ "Writing note at " <> T.pack path
  sqlI <- insertNew i Note
  syncFileOfKind i path sqlI Note
  applyOnNewEntry nentry i
  pure i

moveFile :: (MonadKorrvigs m) => Note -> Id -> m ()
moveFile note ni = do
  rt <- noteDirectory
  let day = localDay . zonedTimeToLocalTime <$> note ^. noteEntry . entryDate
  path <- storeFile rt noteTreeType day (unId ni <> ".md") $ FileCopy $ note ^. notePath
  recursiveRemoveFile rt $ note ^. notePath
  void $ atomicSQL $ \conn ->
    runUpdate conn $
      Update
        { uTable = notesTable,
          uUpdateWith = sqlNotePath .~ sqlString path,
          uWhere = \n -> n ^. sqlNoteId .== sqlInt4 (note ^. noteEntry . entryId),
          uReturning = rCount
        }
