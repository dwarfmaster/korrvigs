module Korrvigs.Metadata.Media.New
  ( NewMedia (..),
    nmEntry,
    nmInput,
    nmType,
    nmCapture,
    new,
  )
where

import Conduit (throwM)
import Control.Lens
import Data.Aeson.Lens
import Data.Foldable
import Data.Maybe
import Data.Monoid
import Data.Text (Text)
import qualified Data.Text as T
import Korrvigs.Entry
import Korrvigs.Entry.New
import Korrvigs.Log (LogEventData (MiscEvent))
import Korrvigs.Metadata
import Korrvigs.Metadata.Media
import qualified Korrvigs.Metadata.Media.Arxiv as AR
import qualified Korrvigs.Metadata.Media.BoardGameGeek as BGG
import qualified Korrvigs.Metadata.Media.FanFicFare as FFF
import qualified Korrvigs.Metadata.Media.GitHub as GH
import qualified Korrvigs.Metadata.Media.Hackernews as HN
import qualified Korrvigs.Metadata.Media.IETF as IETF
import qualified Korrvigs.Metadata.Media.IGDB as IGDB
import qualified Korrvigs.Metadata.Media.MangaUpdates as MU
import qualified Korrvigs.Metadata.Media.MusicBrainz as MB
import qualified Korrvigs.Metadata.Media.OMDB as OMDB
import Korrvigs.Metadata.Media.Ontology
import qualified Korrvigs.Metadata.Media.OpenLibrary as OL
import qualified Korrvigs.Metadata.Media.Pandoc as Pd
import qualified Korrvigs.Metadata.Media.Steam as Steam
import qualified Korrvigs.Metadata.Media.Youtube as Yt
import Korrvigs.Metadata.Task
import Korrvigs.Monad
import qualified Korrvigs.Note.Download as Dl
import qualified Korrvigs.Note.New as Note
import Network.URI

data NewMedia = NewMedia
  { _nmEntry :: NewEntry,
    _nmInput :: Text,
    _nmType :: Maybe MediaType,
    _nmCapture :: Bool
  }

makeLenses ''NewMedia

data DispatcherData
  = DispatcherSuccess (Note.NewNote -> Note.NewNote)
  | DispatcherSkip
  | DispatcherFail Text

instance Semigroup DispatcherData where
  DispatcherSkip <> m = m
  DispatcherFail lbl <> _ = DispatcherFail lbl
  (DispatcherSuccess x) <> _ = DispatcherSuccess x

instance Monoid DispatcherData where
  mempty = DispatcherSkip

mkDispatcher ::
  (MonadKorrvigs m) =>
  (md -> Note.NewNote -> Note.NewNote) ->
  Text ->
  (Text -> m (Maybe a)) ->
  (a -> m (Maybe md)) ->
  Text ->
  m DispatcherData
mkDispatcher liftMd lbl parser extractor txt =
  parser txt >>= \case
    Nothing -> pure DispatcherSkip
    Just parsed ->
      $(withLogContext) msg $
        extractor parsed >>= \case
          Nothing -> $(logTrace) (MiscEvent "Fail") >> pure (DispatcherFail lbl)
          Just med -> $(logTrace) (MiscEvent "Success") >> pure (DispatcherSuccess $ liftMd med)
  where
    msg = "Running extractor " <> lbl <> " for " <> txt

dispatchMedia :: (MonadKorrvigs m) => NewMedia -> m (Note.NewNote -> Note.NewNote)
dispatchMedia nm = do
  dispatch <- sequence dispatchers
  case fold dispatch of
    DispatcherSuccess md -> pure md
    DispatcherSkip ->
      pure $
        Note.nnEntry
          %~ setMtdtValueLazy MediaMtdt (fromMaybe Blogpost $ nm ^. nmType)
            . setMtdtValueLazy Url (nm ^. nmInput)
    DispatcherFail lbl -> do
      $logError $ MiscEvent $ "Failed to import from " <> lbl
      throwM $ KMiscError $ "Failed to import from " <> lbl
  where
    dispatchers =
      ($ (nm ^. nmInput))
        <$> [ mkDispatcher liftNE "OpenLibrary" (pure . OL.parseQuery) OL.queryOpenLibrary,
              mkDispatcher liftNE "MangaUpdates" (pure . MU.isMangaUpdates) MU.queryMangaUpdates,
              mkDispatcher liftNE "Arxiv" (pure . AR.parseQuery) AR.queryArxiv,
              mkDispatcher liftNE "Steam" (pure . Steam.parseQuery) Steam.querySteam,
              mkDispatcher liftNE "GitHub" (pure . GH.parseQuery) GH.queryGitHub,
              mkDispatcher liftNE "Hackernews" (pure . HN.parseQuery) HN.queryHN,
              mkDispatcher liftNE "OMDB" (pure . OMDB.parseQuery) OMDB.queryOMDB,
              mkDispatcher liftNE "IGDB" (pure . IGDB.parseQuery) IGDB.queryIGDB,
              mkDispatcher liftNE "MusicBrainz" (pure . MB.parseQuery) MB.queryMB,
              mkDispatcher liftNE "Youtube" (pure . Yt.parseQuery) Yt.queryYoutube,
              mkDispatcher liftNE "IETF" (pure . IETF.parseQuery) IETF.queryIETF,
              mkDispatcher liftNE "BoardGameGeek" (pure . BGG.parseQuery) BGG.queryBoardGameGeek,
              mkDispatcher id "FanFicFare" (pure . FFF.parseQuery) FFF.queryFFF,
              mkDispatcher liftNE "BibTeX/RIS" Pd.importRef (pure . Just)
            ]
    liftNE = (Note.nnEntry %~)

prepareNewMedia :: (MonadKorrvigs m) => NewMedia -> m Note.NewNote
prepareNewMedia nm = $(withLogContext) "Prepare new media" $ do
  fromUrl <- case parseURI $ T.unpack $ nm ^. nmInput of
    Nothing -> pure mempty
    Just _ -> Dl.downloadInformation $ nm ^. nmInput
  md <- dispatchMedia nm
  let ne = appEndo fromUrl $ nm ^. nmEntry
  let nn = md $ Note.NewNote ne "" True True True []
  let tp = fromMaybe Blogpost $ nn ^? Note.nnEntry . neMtdt . at (mtdtName MediaMtdt) . _Just . _JSON
  let title = if T.null (nn ^. Note.nnTitle) then medTxt tp <> " " <> nm ^. nmInput else nn ^. Note.nnTitle
  pure $ nn & Note.nnTitle .~ title & Note.nnEntry %~ setTask tp
  where
    setTask :: MediaType -> NewEntry -> NewEntry
    setTask tp | inhibitTask tp = id
    setTask _ = neMtdt . at (mtdtName TaskMtdt) ?~ "todo"
    medTxt :: MediaType -> Text
    medTxt Article = "Article"
    medTxt Book = "Livre"
    medTxt Comic = "BD"
    medTxt ComicSerie = "BD (serie)"
    medTxt Booklet = "Brochure"
    medTxt Inbook = "Chapitre"
    medTxt Incollection = "Partie"
    medTxt Inproceedings = "Proceedings"
    medTxt Manual = "Manuel"
    medTxt MastersThesis = "Thèse de master"
    medTxt PhdThesis = "Manuscript"
    medTxt TechReport = "Rapport tech"
    medTxt Unpublished = "Article"
    medTxt Software = "Logiciel"
    medTxt Webcollection = "Collection"
    medTxt Blogpost = "Poste de blog"
    medTxt Manga = "Manga"
    medTxt Chapter = "Chapitre"
    medTxt Page = "Page"
    medTxt Game = "Game"
    medTxt BoardGame = "Boardgame"
    medTxt Movie = "Movie"
    medTxt Episode = "Épisode"
    medTxt Video = "Video"
    medTxt Song = "Song"
    medTxt Webcomic = "Webcomic"
    medTxt Blog = "Blog"
    medTxt Podcast = "Podcast"
    medTxt AudioSaga = "Audio Saga"
    medTxt Album = "Album"
    medTxt Channel = "Channel"
    medTxt Show = "Série"
    medTxt Misc = "Misc"

new :: (MonadKorrvigs m) => NewMedia -> m Id
new nmed = $(withLogContext) "New entry from media" $ prepareNewMedia nmed >>= Note.new

inhibitTask :: MediaType -> Bool
inhibitTask Software = True
inhibitTask BoardGame = True
inhibitTask Blog = True
inhibitTask Channel = True
inhibitTask _ = False
