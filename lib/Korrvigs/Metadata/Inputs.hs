module Korrvigs.Metadata.Inputs where

import Control.Lens hiding ((.=))
import Data.Aeson
import Data.List (singleton)
import Data.Map (Map)
import Data.Maybe
import Data.Text (Text)
import qualified Data.Text as T
import Korrvigs.Metadata
import Korrvigs.Metadata.TH
import Network.URI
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
shouldUnpack (GithubBranch _ _ _) = True
shouldUnpack (GitlabRepo _ _) = True
shouldUnpack (GitlabBranch _ _ _) = True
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
