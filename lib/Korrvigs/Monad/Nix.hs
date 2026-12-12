module Korrvigs.Monad.Nix (updateNixRoots) where

import Control.Lens
import Control.Monad
import Control.Monad.IO.Class
import Data.Aeson
import Data.Aeson.Lens
import Data.Map (Map)
import qualified Data.Map as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Korrvigs.Entry
import Korrvigs.Metadata
import Korrvigs.Metadata.Inputs
import Korrvigs.Monad.Class
import Opaleye
import System.Directory
import System.FilePath
import System.Posix.Files
import System.Posix.User

listNixRoots :: (MonadKorrvigs m) => m [FilePath]
listNixRoots = do
  jsonInputs <- rSelect $ do
    mtdt <- selectTable entriesMetadataTable
    where_ $ mtdt ^. sqlKey .== sqlStrictText (mtdtSqlName InputMtdt)
    pure $ mtdt ^. sqlValue
  let inputsNixPaths = jsonInputs ^.. each . _Inputs . to M.elems . each . inputNixPath . _Just
  pure $ T.unpack <$> inputsNixPaths
  where
    _Inputs :: Prism Value Value (Map Text Input) (Map Text Input)
    _Inputs = _JSON

saveNixRoots :: [FilePath] -> IO ()
saveNixRoots paths = do
  user <- getLoginName
  let rootDir = "/nix/var/nix/gcroots/per-user" </> user </> "korrvigs"
  createDirectoryIfMissing False rootDir
  contents <- listDirectory rootDir
  let newPathsSet = S.fromList paths
  oldPaths <- forM contents $ \file -> do
    let path = rootDir </> file
    tgt <- readSymbolicLink path
    unless (S.member tgt newPathsSet) $ removeFile path
    pure tgt
  let toCreate = S.difference newPathsSet $ S.fromList oldPaths
  forM_ toCreate $ \path -> do
    let lnk = rootDir </> takeFileName path
    createSymbolicLink path lnk

updateNixRoots :: (MonadKorrvigs m) => m ()
updateNixRoots = listNixRoots >>= (liftIO . saveNixRoots)
