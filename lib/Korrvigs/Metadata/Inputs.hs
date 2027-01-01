module Korrvigs.Metadata.Inputs where

import Control.Lens hiding ((.=))
import Control.Monad
import Control.Monad.IO.Class
import Control.Monad.Trans.Maybe
import Data.Aeson
import Data.Aeson.Lens
import Data.List (singleton)
import Data.Map (Map)
import Data.Maybe
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as Enc
import qualified Data.Text.Lazy as LT
import qualified Data.Text.Lazy.Encoding as LEnc
import Korrvigs.Entry
import Korrvigs.Metadata
import Korrvigs.Metadata.TH
import Korrvigs.Monad
import Korrvigs.Utils
import Korrvigs.Utils.Process
import Network.HTTP.Client
import Network.URI
import System.Directory
import System.Exit
import System.Process
import TextBuilder (TextBuilder)
import qualified TextBuilder as Bld

-- Input Url
data InputUrl
  = PlainLink URI
  | GithubRepo {_ghOwner :: Text, _ghRepo :: Text}
  | GithubBranch {_ghOwner :: Text, _ghRepo :: Text, _ghBranch :: Text}
  | GitlabRepo {_glOwner :: Text, _glRepo :: Text}
  | GitlabBranch {_glOwner :: Text, _glRepo :: Text, _glBranch :: Text}
  deriving (Eq, Ord, Show)

makePrisms ''InputUrl
makeLenses ''InputUrl

buildInputUrl :: InputUrl -> TextBuilder
buildInputUrl (PlainLink uri) = Bld.string $ show uri
buildInputUrl (GithubRepo owner repo) =
  "github:" <> Bld.text owner <> "/" <> Bld.text repo
buildInputUrl (GithubBranch owner repo branch) =
  "github:" <> Bld.text owner <> "/" <> Bld.text repo <> "/" <> Bld.text branch
buildInputUrl (GitlabRepo owner repo) =
  "gitlab:" <> Bld.text owner <> "/" <> Bld.text repo
buildInputUrl (GitlabBranch owner repo branch) =
  "gitlab:" <> Bld.text owner <> "/" <> Bld.text repo <> "/" <> Bld.text branch

printInputUrl :: InputUrl -> Text
printInputUrl = Bld.toText . buildInputUrl

parseInputUrl :: Text -> Maybe InputUrl
parseInputUrl url = case T.breakOn ":" url of
  ("github", ghPath) -> mkGhLike GithubRepo GithubBranch ghPath
  ("gitlab", glPath) -> mkGhLike GitlabRepo GitlabBranch glPath
  _ -> PlainLink <$> parseURI (T.unpack url)
  where
    mkGhLike :: (Text -> Text -> a) -> (Text -> Text -> Text -> a) -> Text -> Maybe a
    mkGhLike mkRepo mkBranch pth = case T.split (== '/') (T.drop 1 pth) of
      [owner, repo] -> Just $ mkRepo owner repo
      [owner, repo, branch] -> Just $ mkBranch owner repo branch
      _ -> Nothing

instance ToJSON InputUrl where
  toJSON url = String $ printInputUrl url

instance FromJSON InputUrl where
  parseJSON = withText "InputUrl" $ \str -> case parseInputUrl str of
    Nothing -> fail "Invalid input url"
    Just inputUrl -> pure inputUrl

shouldUnpack :: InputUrl -> Bool
shouldUnpack (GithubRepo _ _) = True
shouldUnpack (GithubBranch {}) = True
shouldUnpack (GitlabRepo _ _) = True
shouldUnpack (GitlabBranch {}) = True
shouldUnpack _ = False

-- Input structure
data Input = Input
  { _inputUrl :: Maybe InputUrl,
    _inputPlainUrl :: Maybe Text,
    _inputNixPath :: Maybe Text,
    _inputUnpack :: Bool
  }
  deriving (Eq, Ord, Show)

makeLenses ''Input

instance ToJSON Input where
  toJSON input =
    object $
      mconcat
        [ mk "url" (input ^. inputUrl),
          mk "plainurl" (input ^. inputPlainUrl),
          mk "nix" (input ^. inputNixPath),
          ["unpack" .= (input ^. inputUnpack)]
        ]
    where
      mk nm = maybe [] (singleton . (nm .=))

instance FromJSON Input where
  parseJSON = withObject "Input" $ \obj -> do
    url <- obj .:? "url"
    plainUrl <- obj .:? "plainurl"
    nix <- obj .:? "nix"
    unpack <- case url of
      Nothing -> obj .: "unpack"
      Just u -> fromMaybe (shouldUnpack u) <$> obj .:? "unpack"
    pure $
      Input
        { _inputUrl = url,
          _inputPlainUrl = plainUrl,
          _inputNixPath = nix,
          _inputUnpack = unpack
        }

mkMtdt "InputMtdt" "inputs" [t|Map Text Input|]

-- Transform input url to plain url

ghRequest :: (MonadKorrvigs m) => Text -> MaybeT m Value
ghRequest endpoint = do
  let url = "https://api.github.com/" <> endpoint
  req' <- parseRequest $ T.unpack url
  cred <- hoistLift $ getCredential "github"
  let req = req' {requestHeaders = hds cred ++ requestHeaders req'}
  res <- hoistLift $ reqHttpM req
  hoistMaybe $ decode res
  where
    hds cred =
      [ ("Accept", "application/vnd.github+json"),
        ("X-GitHub-Api-Version", "2026-03-10"),
        ("User-Agent", "dwarfmaster"),
        ("Authorization", "Bearer " <> Enc.encodeUtf8 cred)
      ]

ghDefaultBranch :: (MonadKorrvigs m) => Text -> Text -> MaybeT m Text
ghDefaultBranch owner repo = do
  repoJson <- ghRequest $ "repos/" <> owner <> "/" <> repo
  hoistMaybe $ repoJson ^? key "default_branch" . _String

ghBranchCommitUrl :: (MonadKorrvigs m) => Text -> Text -> Text -> MaybeT m Text
ghBranchCommitUrl owner repo branch = do
  branchJson <- ghRequest $ "repos/" <> owner <> "/" <> repo <> "/branches/" <> branch
  commit <- hoistMaybe $ branchJson ^? key "commit" . key "sha" . _String
  pure $ "https://github.com/" <> owner <> "/" <> repo <> "/archive/" <> commit <> ".tar.gz"

glRequest :: (MonadKorrvigs m) => Text -> MaybeT m Value
glRequest endpoint = do
  let url = "https://gitlab.com/api/v4/" <> endpoint
  req' <- parseRequest $ T.unpack url
  cred <- hoistLift $ getCredential "gitlab"
  let req = req' {requestHeaders = hds cred ++ requestHeaders req'}
  res <- hoistLift $ reqHttpM req
  hoistMaybe $ decode res
  where
    hds cred =
      [ ("Accept", "application/json"),
        ("User-Agent", "Korrvigs v0.1"),
        ("PRIVATE-TOKEN", Enc.encodeUtf8 cred)
      ]

glDefaultBranch :: (MonadKorrvigs m) => Text -> Text -> MaybeT m Text
glDefaultBranch owner repo = do
  repoJson <- glRequest $ "projects/" <> owner <> "%2F" <> repo
  hoistMaybe $ repoJson ^? key "default_branch" . _String

glBranchCommitUrl :: (MonadKorrvigs m) => Text -> Text -> Text -> MaybeT m Text
glBranchCommitUrl owner repo branch = do
  branchJson <- glRequest $ "projects/" <> owner <> "%2F" <> repo <> "/repository/branches/" <> branch
  commit <- hoistMaybe $ branchJson ^? key "commit" . key "id" . _String
  pure $ "https://gitlab.com/" <> owner <> "/" <> repo <> "/-/archive/" <> commit <> "/" <> repo <> "-" <> commit <> ".tar.gz"

inputToPlainUrl :: (MonadKorrvigs m) => InputUrl -> MaybeT m Text
inputToPlainUrl (PlainLink uri) = pure $ T.pack $ show uri
inputToPlainUrl (GithubRepo owner repo) =
  ghBranchCommitUrl owner repo =<< ghDefaultBranch owner repo
inputToPlainUrl (GithubBranch owner repo branch) =
  ghBranchCommitUrl owner repo branch
inputToPlainUrl (GitlabRepo owner repo) =
  glBranchCommitUrl owner repo =<< glDefaultBranch owner repo
inputToPlainUrl (GitlabBranch owner repo branch) =
  glBranchCommitUrl owner repo branch

updatePlainUrl :: (MonadKorrvigs m) => Input -> m Input
updatePlainUrl input = fromMaybeT input $ do
  url <- hoistMaybe $ input ^. inputUrl
  plainUrl <- inputToPlainUrl url
  let oldUrl = input ^. inputPlainUrl
  let updStore = if oldUrl == Just plainUrl then id else inputNixPath .~ Nothing
  pure $ input & inputPlainUrl ?~ plainUrl & updStore

-- Download a plain url to a nix store path

mkInputName :: Id -> Text -> Text
mkInputName i nm = T.replace ":" "_" (unId i) <> "-" <> nm

storeInputImpl :: (MonadKorrvigs m) => Text -> Text -> Bool -> MaybeT m Text
storeInputImpl nm plainUrl unpack = do
  (exitCode, out) <- liftIO $ runStdout nixPrefetch
  guard $ exitCode == ExitSuccess
  let lns = T.lines $ LT.toStrict $ LEnc.decodeUtf8 out
  hoistMaybe $ lns ^? _last
  where
    nixPrefetch =
      proc "nix-prefetch-url" $
        mconcat
          [ ["--print-path"],
            ["--unpack" | unpack],
            ["--name", T.unpack nm],
            [T.unpack plainUrl]
          ]

storeInput :: (MonadKorrvigs m) => Text -> Input -> MaybeT m Input
storeInput nm input = do
  plainUrl <- case input ^. inputPlainUrl of
    Just url -> pure url
    Nothing -> hoistMaybe (input ^. inputUrl) >>= inputToPlainUrl
  store <- storeInputImpl nm plainUrl $ input ^. inputUnpack
  guard $ maybe True (== store) (input ^. inputNixPath)
  pure $ input & inputPlainUrl ?~ plainUrl & inputNixPath ?~ store

downloadInput :: (MonadKorrvigs m) => Text -> Input -> m Input
downloadInput nm input = fromMaybeT input $ storeInput nm input

lazyDownloadInput :: (MonadKorrvigs m) => Text -> Input -> m Input
lazyDownloadInput nm input = case input ^. inputNixPath of
  Nothing -> downloadInput nm input
  Just storePath -> do
    ex <- liftIO $ doesPathExist $ T.unpack storePath
    if ex then pure input else downloadInput nm input
