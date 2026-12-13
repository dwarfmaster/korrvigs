module Korrvigs.Compute.Run where

import Conduit
import Control.Lens
import Control.Monad
import Control.Monad.Trans.Maybe
import qualified Crypto.Hash as Hsh
import Data.Aeson
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LBS
import Data.Conduit.Text
import qualified Data.Map as M
import Data.Maybe
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as LT
import qualified Data.Text.Lazy.Encoding as LEnc
import Data.Time.Clock
import qualified Korrvigs.AddressBook.Sync as Abook
import qualified Korrvigs.Calendar.Sync as Cal
import Korrvigs.Compute.Runnable
import Korrvigs.Compute.SQL
import Korrvigs.Compute.Tangle
import Korrvigs.Compute.Type
import Korrvigs.Entry
import Korrvigs.Metadata
import Korrvigs.Metadata.Inputs
import Korrvigs.Monad
import Korrvigs.Monad.Computation
import Korrvigs.Note
import Korrvigs.Note.AST (bkNamedCode)
import Korrvigs.Note.Languages
import Korrvigs.Utils
import Korrvigs.Utils.Process
import Korrvigs.Utils.Time (measureTimeMs)
import System.Directory
import System.Exit
import System.FilePath
import System.Process

--   _   _           _
--  | | | | __ _ ___| |__
--  | |_| |/ _` / __| '_ \
--  |  _  | (_| \__ \ | | |
--  |_| |_|\__,_|___/_| |_|
--

entryFile :: (MonadKorrvigs m) => Entry -> m FilePath
entryFile entry = case entry ^. entryKindData of
  NoteD note -> pure $ note ^. notePath
  FileD file -> pure $ file ^. filePath
  EventD event -> pure $ event ^. eventFile
  CalendarD cal -> Cal.calendarPath cal
  SyndicateD syn -> pure $ syn ^. synPath
  AddressBookD abook -> Abook.abookPath abook

getCompHash ::
  (MonadKorrvigs m, MonadTrans t, MonadFail (t m)) =>
  Id ->
  Text ->
  t m Hash
getCompHash i cmp =
  lift (getComputation i cmp) >>= \case
    Nothing -> fail $ "Computation " <> compName <> " does not exists"
    Just c -> hashComputation' c
  where
    compName = T.unpack (unId i) <> "#" <> T.unpack cmp

getInputHash ::
  (MonadKorrvigs m, MonadTrans t, MonadFail (t m)) =>
  Id ->
  Text ->
  t m Hash
getInputHash i input = do
  inputs <- lift $ fromMaybe M.empty <$> rSelectMtdt InputMtdt i
  case M.lookup input inputs >>= (^? inputNixPath . _Just) of
    Nothing -> fail $ "Input " <> inputName <> " does not exists or is not stored"
    Just nixPath -> pure $ Hsh.hashlazy $ LEnc.encodeUtf8 $ LT.fromStrict nixPath
  where
    inputName = T.unpack (unId i) <> ">" <> T.unpack input

getCodeHash ::
  (MonadKorrvigs m, MonadTrans t, MonadFail (t m)) =>
  Id ->
  Text ->
  t m Hash
getCodeHash i codeId = failMaybeT $ do
  entry <- hoistLift $ lift $ load i
  note <- hoistMaybe $ entry ^? _Note
  doc <- hoistEitherLift $ lift $ readNote $ note ^. notePath
  cd <- hoistMaybe $ doc ^? docContent . each . bkNamedCode codeId
  pure $ Hsh.hashlazy $ LEnc.encodeUtf8 $ LT.fromStrict $ cd ^. _2
  where
    failMaybeT act =
      runMaybeT act >>= \case
        Nothing ->
          fail $ T.unpack $ "Failed to find code " <> codeId <> " in entry " <> unId i
        Just r -> pure r

getEntryHash ::
  (MonadKorrvigs m, MonadTrans t, MonadFail (t m)) =>
  Id ->
  t m Hash
getEntryHash i = do
  entry <- lift (load i) >>= maybe (fail $ "Couldn't load " <> T.unpack (unId i)) pure
  file <- lift $ entryFile entry
  rt <- lift root
  (exit, out) <- lift $ liftIO $ runStdout $ git rt ["status", "-s", file]
  lift $
    liftIO $
      fmap Hsh.hashlazy $
        if exit == ExitSuccess && LBS.null out
          then do
            (_, commitId) <- runStdout $ git rt ["rev-list", "-n1", "HEAD", "--", file]
            pure $ "commit:" <> commitId
          else ("bin:" <>) <$> LBS.readFile file
  where
    git rt args = (proc "git" args) {cwd = Just rt}

hashComputation' :: (MonadKorrvigs m, MonadTrans t, MonadFail (t m)) => Computation -> t m Hash
hashComputation' cmp = hashRunnable getEntryHash getCompHash getInputHash getCodeHash (cmp ^. cmpEntry) (cmp ^. cmpRun)

hashComputation :: (MonadKorrvigs m) => Computation -> m (Maybe Hash)
hashComputation = runMaybeT . hashComputation'

--   ____
--  |  _ \ _   _ _ __
--  | |_) | | | | '_ \
--  |  _ <| |_| | | | |
--  |_| \_\\__,_|_| |_|
--

resolveArg ::
  (MonadKorrvigs m, MonadTrans t, MonadIO (t m)) =>
  Id ->
  (Computation -> m RunnableResult) ->
  FilePath ->
  RunArg ->
  t m Text
resolveArg _ _ _ (ArgPlain txt) = pure txt
resolveArg _ runRec tmpdir (ArgResult i cmp) =
  lift (getComputation i cmp) >>= \case
    Nothing -> pure "/dev/null"
    Just comp -> do
      result <- lift $ runRec comp
      let tp = case result of
            ResultError _ -> RunError
            _ -> comp ^. cmpRun . runType
      let dir = tmpdir </> T.unpack (unId i) </> "comp"
      let filename = cmp <> "." <> runTypeExt tp
      let path = dir </> T.unpack filename
      liftIO $ createDirectoryIfMissing True dir
      liftIO $ LBS.writeFile path $ encodeToLBS result
      pure $ T.pack path
resolveArg curId runRec tmpdir (ArgResultSame cmp) =
  resolveArg curId runRec tmpdir (ArgResult curId cmp)
resolveArg _ _ _ (ArgEntry i) =
  lift $
    load i >>= \case
      Nothing -> pure "/dev/null"
      Just entry -> T.pack <$> entryFile entry
resolveArg _ _ _ (ArgEntryInput i input) =
  lift $
    load i >>= \case
      Nothing -> pure "/dev/null"
      Just entry -> do
        inputs <- fromMaybe M.empty <$> rSelectMtdt InputMtdt entry
        case M.lookup input inputs of
          Nothing -> pure "/dev/null"
          Just ipt' -> do
            ipt <- lazyDownloadInput (mkInputName i input) ipt'
            pure $ fromMaybe "/dev/null" $ ipt ^. inputNixPath
resolveArg _ runRec tmpdir (ArgCode i codeId) = fromMaybeT "/dev/null" $ do
  entry <- hoistLift $ lift $ load i
  note <- hoistMaybe $ entry ^? _Note
  doc <- hoistEitherLift $ readNote $ note ^. notePath
  cd <- hoistMaybe $ doc ^? docContent . each . bkNamedCode codeId
  let dir = tmpdir </> T.unpack (unId i) </> "code"
  let ext = findExtensionFromClasses $ cd ^. _1 . attrClasses
  let filename = codeId <> "." <> ext
  let path = dir </> T.unpack filename
  ex <- liftIO $ doesFileExist path
  unless ex $ do
    liftIO $ createDirectoryIfMissing True dir
    lift $ writeTangleCode (resolveArg i runRec tmpdir) (shouldTangle $ cd ^. _1) path $ cd ^. _2
  pure $ T.pack path
  where
    shouldTangle attr = elem "tangle" $ attr ^. attrClasses

writeTangleCode ::
  (MonadIO m) =>
  (RunArg -> m Text) ->
  Bool ->
  FilePath ->
  Text ->
  m ()
writeTangleCode resolve tangle path cd = do
  content <-
    if tangle
      then tangleCode resolve cd
      else pure $ LT.fromStrict cd
  liftIO $ LBS.writeFile path $ LEnc.encodeUtf8 content

runVeryLazy :: (MonadKorrvigs m) => Computation -> m RunnableResult
runVeryLazy = runVeryLazy' S.empty

runVeryLazy' :: (MonadKorrvigs m) => Set (Id, Text) -> Computation -> m RunnableResult
runVeryLazy' seen cmp = case cmp ^. cmpResult of
  Nothing -> doRun runVeryLazy' seen cmp
  Just res -> do
    let tp = cmp ^. cmpRun . runType
    if tp == res ^. cmpResType || res ^. cmpResType == RunError
      then pure $ res ^. cmpResData
      else doRun runVeryLazy' seen cmp

runLazy :: (MonadKorrvigs m) => Computation -> m RunnableResult
runLazy = runLazy' S.empty

runLazy' :: (MonadKorrvigs m) => Set (Id, Text) -> Computation -> m RunnableResult
runLazy' seen cmp = case cmp ^. cmpResult of
  Nothing -> doRun runLazy' seen cmp
  Just res ->
    hashComputation cmp >>= \case
      Nothing -> throwM $ KMiscError $ "Failed to hash computation " <> cmpNm
      Just hsh -> if hsh == res ^. cmpResHash then pure $ res ^. cmpResData else doRun runLazy' seen cmp
  where
    cmpNm = unId (cmp ^. cmpEntry) <> "#" <> cmp ^. cmpName

runForce :: (MonadKorrvigs m) => Computation -> m RunnableResult
runForce = runForce' S.empty

runForce' :: (MonadKorrvigs m) => Set (Id, Text) -> Computation -> m RunnableResult
runForce' = doRun runForce'

doRun ::
  (MonadKorrvigs m) =>
  (Set (Id, Text) -> Computation -> m RunnableResult) ->
  Set (Id, Text) ->
  Computation ->
  m RunnableResult
doRun rec seen cmp = do
  (time, res, tp) <-
    if alreadySeen
      then do
        let res =
              ResultText $
                ("Circular dependencies between computations: " <>) $
                  T.intercalate " <> " $
                    (\(i, c) -> unId i <> "#" <> c) <$> S.toList seen
        pure (0, res, RunError)
      else do
        (time, (exit, res, stderr)) <-
          measureTimeMs $
            runResourceT $
              runOut
                (cmp ^. cmpRun)
                (resolveArg (cmp ^. cmpEntry) $ rec nseen)
                writeTangleCode
                (runOutputConduit $ runTypeKind $ cmp ^. cmpRun . runType)
                (decodeUtf8Lenient .| sinkLazy)
        case exit of
          ExitFailure i -> do
            let err =
                  ResultError $
                    "Runnable failed with exit code "
                      <> T.pack (show i)
                      <> ": "
                      <> LT.toStrict stderr
            pure (time, err, RunError)
          ExitSuccess -> pure (time, res, cmp ^. cmpRun . runType)
  mhsh <- hashComputation cmp
  forM_ mhsh $ \hsh -> do
    date <- liftIO getCurrentTime
    storeComputationResult
      (cmp ^. cmpEntry)
      (cmp ^. cmpName)
      tp
      hsh
      date
      time
      res
  pure res
  where
    current = (cmp ^. cmpEntry, cmp ^. cmpName)
    alreadySeen = S.member current seen
    nseen = S.insert current seen

runOutputConduit :: (MonadKorrvigs m) => RunnableKind -> ConduitT ByteString Void (ResourceT m) RunnableResult
runOutputConduit KindErr = runOutputConduit KindText
runOutputConduit KindBin = ResultBinary <$> sinkLazy
runOutputConduit KindText =
  ResultText . LT.toStrict <$> (decodeUtf8Lenient .| sinkLazy)
runOutputConduit KindJson = dec <$> sinkLazy
  where
    dec = either (ResultError . T.pack) ResultJson . eitherDecode
