module Korrvigs.Metadata.Media.FanFicFare where

import Control.Lens
import Control.Monad
import Control.Monad.IO.Class
import Control.Monad.Trans.Maybe
import Data.Aeson
import qualified Data.ByteString.Lazy as LBS
import Data.Foldable (toList)
import Data.List (singleton)
import Data.Maybe
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time
import Data.Vector ((!?))
import Korrvigs.Entry.New
import Korrvigs.Metadata
import Korrvigs.Metadata.Media
import Korrvigs.Metadata.Media.Ontology
import Korrvigs.Monad
import Korrvigs.Note.AST
import Korrvigs.Note.New (NewNote, nnContent, nnEntry, nnTitle, nnTitleOverride)
import Korrvigs.Utils
import Korrvigs.Utils.Process (withDevNull)
import Network.URI
import Network.URI.Lens
import System.Exit
import System.Process

newtype FFFUrl = FFFUrl Text

data FFFJson = FFFJson
  { _fffAuthor :: Maybe Text,
    _fffTitle :: Text,
    _fffDateCreated :: Maybe LocalTime,
    _fffDescription :: Maybe Text,
    _fffPublisher :: Maybe Text,
    _fffLangcode :: Maybe Text,
    _fffNumWords :: Maybe Text,
    _fffStatus :: Maybe Text,
    _fffStoryUrl :: Maybe Text,
    _fffChapters :: [(Text, Text)]
  }
  deriving (Eq, Ord, Show)

makeLenses ''FFFJson

instance FromJSON FFFJson where
  parseJSON = withObject "FFFJson" $ \obj ->
    FFFJson
      <$> obj .:? "author"
      <*> obj .: "title"
      <*> (obj .:? "dateCreated" >>= parseDate)
      <*> obj .:? "description"
      <*> obj .:? "publisher"
      <*> obj .:? "langcode"
      <*> obj .:? "numWords"
      <*> obj .:? "status"
      <*> obj .:? "storyUrl"
      <*> (mapM parseChapter =<< obj .: "zchapters")
    where
      parseChapter = withArray "FFFChapter" $ \v -> case v !? 1 of
        Just chap -> parseChapterData chap
        _ -> fail "Expected two elements for chapter description"
      parseChapterData = withObject "FFFChapterData" $ \obj ->
        (,) <$> obj .: "title" <*> obj .: "url"
      parseDate (Just str) = Just <$> parseTimeM True defaultTimeLocale "%F %X" (T.unpack str)
      parseDate Nothing = pure Nothing

-- Obtained with:
--   fanficfare -s | grep "####"
fffSupportedSites :: Set Text
fffSupportedSites =
  S.fromList
    [ "althistory.com",
      "archive.fanfictalk.com",
      "archiveofourown.org",
      "ashwinder.sycophanthex.com",
      "bloodshedverse.com",
      "chaos.sycophanthex.com",
      "chireads.com",
      "chosentwofanfic.com",
      "dark-solace.org",
      "efpfanfic.net",
      "erosnsappho.sycophanthex.com",
      "fanfics.me",
      "ficbook.net",
      "fiction.live",
      "fictionhunt.com",
      "fictionmania.tv",
      "ficwad.com",
      "forum.questionablequesting.com",
      "forums.spacebattles.com",
      "forums.sufficientvelocity.com",
      "gluttonyfiction.com",
      "imagine.e-fic.com",
      "inkbunny.net",
      "kakuyomu.jp",
      "ksarchive.com",
      "lcfanfic.com",
      "literotica.com",
      "lumos.sycophanthex.com",
      "mcstories.com",
      "mtt.just-once.net",
      "ncisfiction.com",
      "ninelivesarchive.com",
      "novelfull.com",
      "novelonlinefull.com",
      "occlumency.sycophanthex.com",
      "quotev.com",
      "readonlymind.com",
      "samandjack.net",
      "scifistories.com",
      "sheppardweir.com",
      "sinful-dreams.com/unicorn/fic",
      "sinful-dreams.com/wicked/temptation",
      "spikeluver.com",
      "squidgeworld.org",
      "starslibrary.net",
      "storiesonline.net",
      "storyroom.com",
      "superlove.sayitditto.net",
      "syosetu.com",
      "t.evancurrie.ca",
      "test1.com",
      "test2.com",
      "test3.com",
      "test4.com",
      "tgstorytime.com",
      "thehookupzone.net",
      "themasque.net",
      "touchfluffytail.org",
      "trekfanfiction.net",
      "valentchamber.com",
      "voracity2.e-fic.com",
      "www.adastrafanfic.com",
      "www.adult-fanfiction.org",
      "www.alternatehistory.com",
      "www.aneroticstory.com",
      "www.asexstories.com",
      "www.asianfanfics.com",
      "www.bdsmlibrary.com",
      "www.cfaarchive.org",
      "www.deviantart.com",
      "www.dokuga.com",
      "www.dracoandginny.com",
      "www.fanficauthors.net",
      "www.fanfiction.net",
      "www.fanfictions.fr",
      "www.fanfiktion.de",
      "www.fictionalley-archive.org",
      "www.fictionpress.com",
      "www.fimfiction.net",
      "www.fireflyfans.net",
      "www.giantessworld.net",
      "www.hentai-foundry.com",
      "www.libraryofmoria.com",
      "www.masseffect2.in",
      "www.mediaminer.org",
      "www.midnightwhispers.net",
      "www.mugglenetfanfiction.com",
      "www.naiceanilme.net",
      "www.narutofic.org",
      "www.novelall.com",
      "www.phoenixsong.net",
      "www.potionsandsnitches.org",
      "www.pretendercentre.com",
      "www.psychfic.com",
      "www.royalroad.com",
      "www.scribblehub.com",
      "www.siye.co.uk",
      "www.spiritfanfiction.com",
      "www.storiesofarda.com",
      "www.sunnydaleafterdark.com",
      "www.swi.org.ru",
      "www.the-sietch.com",
      "www.thedelphicexpanse.com",
      "www.tthfanfic.org",
      "www.twilighted.net",
      "www.utopiastories.com",
      "www.walkingtheplank.org",
      "www.wattpad.com",
      "www.whofic.com",
      "www.wolverineandrogue.com"
    ]

parseQuery :: Text -> Maybe FFFUrl
parseQuery url = do
  uri <- parseURI $ T.unpack url
  regName <- uri ^? uriAuthorityLens . _Just . uriRegNameLens
  guard $ S.member (T.pack regName) fffSupportedSites
  pure $ FFFUrl url

queryFFF :: (MonadKorrvigs m) => FFFUrl -> m (Maybe (NewNote -> NewNote))
queryFFF (FFFUrl url) = runMaybeT $ do
  fff <- hoistLift $ liftIO $ withDevNull $ \devNull -> do
    let process =
          (proc "fanficfare" ["--meta-only", "--json-meta", T.unpack url])
            { std_out = CreatePipe,
              std_err = UseHandle devNull
            }
    (_, Just out, _, p) <- createProcess process
    content <- LBS.hGetContents out
    let dat = eitherDecode content
    r <- waitForProcess p
    pure $ case (r, dat) of
      (ExitSuccess, Right v) -> Just (v :: FFFJson)
      (_, Left _) -> Nothing
      (ExitFailure _, _) -> Nothing
  pure $
    foldr
      (.)
      (nnEntry %~ entrySet fff)
      [ nnTitle .~ (fff ^. fffTitle),
        nnTitleOverride .~ False,
        renderContent fff
      ]
  where
    entrySet fff =
      foldr
        (.)
        (setMtdtValue MediaMtdt Book)
        [ setMtdtValueM Authors (singleton <$> fff ^. fffAuthor),
          setMtdtValueM Abstract (fff ^. fffDescription),
          setMtdtValueM Publisher (singleton <$> fff ^. fffPublisher),
          setMtdtValueM Language (setLang $ fff ^. fffLangcode),
          setMtdtValue Url (fromMaybe url $ fff ^. fffStoryUrl),
          maybe id ((neDate ?~) . localDay) $ fff ^. fffDateCreated
        ]
    setLang (Just "fr") = Just "fr"
    setLang _ = Nothing

renderContent :: FFFJson -> NewNote -> NewNote
renderContent fff =
  if null chaps
    then id
    else
      nnContent
        .~ [ Para
               [ Plain $
                   mconcat $
                     ["Story"]
                       ++ [" " <> status | status <- toList (fff ^. fffStatus)]
                       ++ [" (" <> T.pack (show n) <> " words)" | n <- toList (fff ^. fffNumWords)]
                       ++ [":"]
               ],
             BulletList chaps
           ]
  where
    chaps = mapMaybe mkChap $ fff ^. fffChapters
    mkChap (txt, url) = case parseURI (T.unpack url) of
      Just uri -> Just [Para [PlainLink (Just [Plain txt]) uri]]
      Nothing -> Nothing
