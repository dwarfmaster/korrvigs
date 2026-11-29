module Korrvigs.Metadata.Media.BoardGameGeek where

import Conduit
import Control.Applicative
import Control.Lens hiding (noneOf, parts)
import Control.Monad
import Control.Monad.Trans.Maybe
import Data.Aeson (toJSON)
import Data.Conduit.Text
import Data.Maybe
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as Enc
import Data.Time.Calendar.OrdinalDate
import Korrvigs.Entry.New
import Korrvigs.Metadata
import Korrvigs.Metadata.Media
import Korrvigs.Metadata.Media.Ontology
import Korrvigs.Metadata.TH (mkMtdt)
import Korrvigs.Monad
import Korrvigs.Utils
import Korrvigs.Utils.JSON
import Network.HTTP.Conduit
import Network.HTTP.Types.Status
import Network.URI
import System.FilePath
import Text.Read (readMaybe)
import Text.XML
import Text.XML.Lens

mkMtdt "BoardGameGeekId" "boardgamegeek-id" [t|Text|]

newtype BGGRessource = BGGGame Text deriving (Eq, Ord, Show)

parseQuery :: Text -> Maybe BGGRessource
parseQuery url = do
  uri <- parseURI $ T.unpack url
  auth <- uriAuthority uri
  guard $ uriRegName auth == "boardgamegeek.com"
  case splitPath $ uriPath uri of
    ["/", "boardgame/", gameId, _] -> pure $ BGGGame $ T.dropEnd 1 $ T.pack gameId
    _ -> mzero

data BGGData = BGGData
  { _bggName :: Maybe Text,
    _bggDescription :: Maybe Text,
    _bggImage :: Maybe Text,
    _bggPublished :: Maybe Text,
    _bggDesigner :: [Text],
    _bggArtist :: [Text],
    _bggPublisher :: [Text]
  }
  deriving (Eq, Ord, Show)

makeLenses ''BGGData

instance Semigroup BGGData where
  bgg1 <> bgg2 =
    BGGData
      { _bggName = (bgg1 ^. bggName) <|> (bgg2 ^. bggName),
        _bggDescription = (bgg1 ^. bggDescription) <|> (bgg2 ^. bggDescription),
        _bggImage = (bgg1 ^. bggImage) <|> (bgg2 ^. bggImage),
        _bggPublished = (bgg1 ^. bggPublished) <|> (bgg2 ^. bggPublished),
        _bggDesigner = (bgg1 ^. bggDesigner) <> (bgg2 ^. bggDesigner),
        _bggArtist = (bgg1 ^. bggArtist) <> (bgg2 ^. bggArtist),
        _bggPublisher = (bgg1 ^. bggPublisher) <> (bgg2 ^. bggPublisher)
      }

instance Monoid BGGData where
  mempty = BGGData Nothing Nothing Nothing Nothing [] [] []

applyBGGData :: BGGData -> NewEntry -> NewEntry
applyBGGData dat ne =
  ne
    & setMtdtValue MediaMtdt BoardGame
    & m (dat ^. bggName) (\nm -> neTitle %~ Just . fromMaybe nm)
    & setMtdtValueLazyM Abstract (dat ^. bggDescription)
    & m (dat ^. bggImage) (\img -> neCover %~ Just . fromMaybe img)
    & m (dat ^. bggPublished) yearToDate
    & neMtdt . at (mtdtName Authors) %~ jsonSetInsert (dat ^. bggDesigner <> dat ^. bggArtist)
    & neMtdt . at (mtdtName Publisher) %~ jsonSetInsert (dat ^. bggPublisher)
  where
    m Nothing _ = id
    m (Just x) f = f x
    yearToDate yrTxt = case readMaybe (T.unpack yrTxt) of
      Nothing -> id
      Just (yr :: Integer) -> neDate ?~ fromOrdinalDate yr 1
    jsonSetInsert vs = Just . toJSON . S.toList . (<> S.fromList vs) . maybe S.empty S.fromList . (>>= fromJSONM)

queryBoardGameGeek :: (MonadKorrvigs m) => BGGRessource -> m (Maybe (NewEntry -> NewEntry))
queryBoardGameGeek (BGGGame gameId) = runMaybeT $ do
  let url = "https://boardgamegeek.com/xmlapi2/thing?id=" <> T.unpack gameId
  req' <- parseRequest url
  cred <- hoistLift $ getCredential "boardgamegeek"
  let auth = "Bearer " <> Enc.encodeUtf8 cred
  let req = req' {requestHeaders = ("Authorization", auth) : requestHeaders req'}
  man <- lift manager
  xml <- hoistLift $ liftIO $ runResourceT $ do
    resp <- http req man
    let scode = statusCode $ responseStatus resp
    if scode == 200
      then fmap Just $ runConduit $ responseBody resp .| decode utf8 .| sinkTextDoc def
      else pure Nothing
  let items = elementNodes $ documentRoot xml
  item <- hoistMaybe $ items ^? each . _Element . filterItems
  let dat =
        mconcat $
          item
            ^.. nodes
              . each
              . _Element
              . mconcat
                [ getName,
                  getDescription,
                  getImage,
                  getYear,
                  getDesigner,
                  getArtist,
                  getPublisher
                ]
  pure $ applyBGGData dat
  where
    filterItems = named "item" . attributeIs "type" "boardgame" . attributeIs "id" gameId
    getName = named "name" . attributeIs "type" "primary" . attr "value" . to (\nm -> mempty & bggName ?~ nm)
    getDescription = named "description" . text . to (\dsc -> mempty & bggDescription ?~ dsc)
    getImage = named "image" . text . to (\img -> mempty & bggImage ?~ img)
    getYear = named "yearpublished" . attr "value" . to (\yr -> mempty & bggPublished ?~ yr)
    getDesigner = named "link" . attributeIs "type" "boardgamedesigner" . attr "value" . to (\d -> mempty & bggDesigner .~ [d])
    getArtist = named "link" . attributeIs "type" "boardgameartist" . attr "value" . to (\d -> mempty & bggArtist .~ [d])
    getPublisher = named "link" . attributeIs "type" "boardgamepublisher" . attr "value" . to (\d -> mempty & bggPublisher .~ [d])
