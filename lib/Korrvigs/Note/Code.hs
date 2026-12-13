module Korrvigs.Note.Code where

import Control.Applicative ((<|>))
import Control.Arrow (second, (***))
import Control.Lens
import Control.Monad
import Data.Foldable (toList)
import Data.List (singleton)
import Data.Map (Map)
import qualified Data.Map as M
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as LT
import Korrvigs.Compute.Runnable
import Korrvigs.Compute.Tangle
import Korrvigs.Compute.Type
import Korrvigs.Entry
import Korrvigs.Note.AST
import Korrvigs.Note.Languages
import Text.Parsec hiding ((<|>))
import Text.Parsec.Number

fromId :: (Applicative f) => Text -> ((Attr, Text) -> f (Attr, Text)) -> Document -> f Document
fromId nm = docContent . each . bkSubBlocks . _CodeBlock . filtered ((== nm) . view (_1 . attrId))

lookupLanguage :: Text -> Maybe Executable
lookupLanguage l = languagesMap ^? at l . _Just . langExe . _Just

data AttrData = AttrData
  { _attrArg :: Map Int RunArg,
    _attrEnv :: Map Text RunArg,
    _attrStdIn :: Maybe RunArg,
    _attrType :: Maybe RunnableType,
    _attrSetup :: RunnableSetup
  }
  deriving (Show, Eq)

makeLenses ''AttrData

instance Semigroup AttrData where
  dt1 <> dt2 =
    AttrData
      { _attrArg = M.union (dt1 ^. attrArg) (dt2 ^. attrArg),
        _attrEnv = M.union (dt1 ^. attrEnv) (dt2 ^. attrEnv),
        _attrStdIn = (dt1 ^. attrStdIn) <|> (dt2 ^. attrStdIn),
        _attrType = (dt1 ^. attrType) <|> (dt2 ^. attrType),
        _attrSetup = (dt1 ^. attrSetup) <> (dt2 ^. attrSetup)
      }

instance Monoid AttrData where
  mempty = AttrData M.empty M.empty Nothing Nothing mempty

renderAttrData :: AttrData -> Map Text [Text]
renderAttrData attrData =
  M.fromListWith (<>) . fmap (second singleton) $
    (renderArg <$> M.toList (attrData ^. attrArg))
      ++ (renderEnv <$> M.toList (attrData ^. attrEnv))
      ++ (renderVal "stdin" <$> toList (attrData ^. attrStdIn))
      ++ (renderType <$> toList (attrData ^. attrType))
      ++ (("profile",) <$> toList (stp ^? runStpProfile . _Just . to renderProfile))
      ++ (("o",) <$> toList (stp ^. runStpOpt))
      ++ (("flag",) <$> stp ^. runStpFlags)
      ++ (("version",) <$> toList (stp ^. runStpVersion))
  where
    stp = attrData ^. attrSetup
    renderVal :: Text -> RunArg -> (Text, Text)
    renderVal prefix (ArgPlain val) = (prefix, val)
    renderVal prefix (ArgResult i cmp) = (prefix <> ":comp", unId i <> "#" <> cmp)
    renderVal prefix (ArgResultSame cmp) = (prefix <> ":comp", cmp)
    renderVal prefix (ArgEntry i) = (prefix <> ":entry", unId i)
    renderVal prefix (ArgEntryInput i input) = (prefix <> ":input", unId i <> ">" <> input)
    renderVal prefix (ArgCode i code) = (prefix <> ":code", unId i <> "#" <> code)
    renderArg :: (Int, RunArg) -> (Text, Text)
    renderArg (i, arg) = renderVal ("arg:" <> T.pack (show i)) arg
    renderEnv :: (Text, RunArg) -> (Text, Text)
    renderEnv (ev, arg) = renderVal ("env:" <> ev) arg
    renderType :: RunnableType -> (Text, Text)
    renderType tp = ("type", runTypeName tp)
    renderProfile RunRelease = "release"
    renderProfile RunDebug = "debug"

parseAttrMtdt :: Text -> [Text] -> AttrData
parseAttrMtdt key vals = mconcat $ parseAttrMtdt' key <$> vals

parseAttrMtdt' :: Text -> Text -> AttrData
parseAttrMtdt' key val = case parse (parser <* eof) "<codearg>" key of
  Left _ -> mempty
  Right attrDat -> attrDat
  where
    valP :: (Stream s Identity Char) => Parsec s () RunArg
    valP = option (ArgPlain val) $ do
      void $ char ':'
      kd <- many alphaNum
      case kd of
        "comp" ->
          pure $
            if T.any (== '#') val
              then
                uncurry ArgResult $
                  MkId *** unconsText $
                    T.break (== '#') val
              else ArgResultSame val
        "entry" -> pure $ ArgEntry $ MkId val
        "input" -> pure $ uncurry ArgEntryInput $ (MkId *** unconsText) $ T.break (== '>') val
        "code" -> pure $ uncurry ArgCode $ (MkId *** unconsText) $ T.break (== '#') val
        _ -> fail $ kd <> " is not a recognised RunArg type"
    unconsText = maybe "" snd . T.uncons
    parser :: (Stream s Identity Char) => Parsec s () AttrData
    parser =
      typeP <|> argP <|> envP <|> stdinP <|> profP <|> optP <|> flagP <|> versionP
    argP :: (Stream s Identity Char) => Parsec s () AttrData
    argP = do
      void $ string "arg:"
      num <- decimal
      ra <- valP
      pure $ mempty & attrArg . at num ?~ ra
    envP :: (Stream s Identity Char) => Parsec s () AttrData
    envP = do
      void $ string "env:"
      nm <- T.pack <$> many (alphaNum <|> char '_')
      ra <- valP
      pure $ mempty & attrEnv . at nm ?~ ra
    stdinP :: (Stream s Identity Char) => Parsec s () AttrData
    stdinP = do
      void $ string "stdin"
      ra <- valP
      pure $ mempty & attrStdIn ?~ ra
    typeP :: (Stream s Identity Char) => Parsec s () AttrData
    typeP = do
      void $ string "type"
      tp <- maybe (fail $ T.unpack val <> " is not a valid runnable type") pure $ parseTypeName val
      pure $ mempty & attrType ?~ tp
    profP :: (Stream s Identity Char) => Parsec s () AttrData
    profP = do
      void $ string "profile"
      prof <- case val of
        "debug" -> pure RunDebug
        "release" -> pure RunRelease
        _ -> fail $ T.unpack val <> " is not a valid profile"
      pure $ mempty & attrSetup . runStpProfile ?~ prof
    optP :: (Stream s Identity Char) => Parsec s () AttrData
    optP = do
      void $ string "o"
      pure $ mempty & attrSetup . runStpOpt ?~ val
    flagP :: (Stream s Identity Char) => Parsec s () AttrData
    flagP = do
      void $ string "flag"
      pure $ mempty & attrSetup . runStpFlags .~ [val]
    versionP :: (Stream s Identity Char) => Parsec s () AttrData
    versionP = do
      void $ string "version"
      pure $ mempty & attrSetup . runStpVersion ?~ val

codeRefs :: Attr -> Text -> [Id]
codeRefs attr code =
  attrRefs <> (if "tangle" `elem` (attr ^. attrClasses) then tangledRefs else [])
  where
    attrRefs = argToRef =<< attrDat ^.. (attrArg . each <> attrEnv . each <> attrStdIn . _Just)
    attrDat = foldMap (uncurry parseAttrMtdt) $ M.toList $ attr ^. attrMtdt
    argToRef (ArgPlain _) = []
    argToRef (ArgResult i _) = [i]
    argToRef (ArgResultSame _) = []
    argToRef (ArgEntry i) = [i]
    argToRef (ArgEntryInput i _) = [i]
    argToRef (ArgCode i _) = [i]
    tangledRefs = tangleExtractPositions code ^.. each . rposValue . to argToRef . each

languageToType :: Executable -> Maybe RunnableType
languageToType PlainJson = Just ArbitraryJson
languageToType PlainCsv = Just TabularCsv
languageToType PlainText = Just ArbitraryText
languageToType Graphviz = Just VectorGraphic
languageToType NixData = Just ArbitraryJson
languageToType Dhall = Just ArbitraryJson
languageToType LaTeX = Just VectorDocument
languageToType ConTeXt = Just VectorDocument
languageToType TiKZ = Just VectorDocument
languageToType _ = Nothing

toRunnable :: Attr -> Text -> Maybe Runnable
toRunnable attr code = do
  let classes = attr ^. attrClasses
  let attrDat = foldMap (uncurry parseAttrMtdt) $ M.toList $ attr ^. attrMtdt
  let toTangle = elem "tangle" $ attr ^. attrClasses
  language <- foldr ((<|>) . lookupLanguage) Nothing classes
  tp <- attrDat ^. attrType <|> languageToType language
  pure $
    Runnable
      { _runExecutable = language,
        _runCode = code <> "\n",
        _runType = tp,
        _runArgs = fmap snd $ M.toList $ attrDat ^. attrArg,
        _runEnv = attrDat ^. attrEnv,
        _runStdIn = attrDat ^. attrStdIn,
        _runSetup = attrDat ^. attrSetup & runStpTangle .~ toTangle
      }

updateRefInTangledCode :: Id -> Maybe Id -> Text -> Text
updateRefInTangledCode old new = LT.toStrict . runIdentity . tangleCode replaceArg
  where
    replaceArg :: RunArg -> Identity Text
    replaceArg arg = case renderTangledRunArg =<< updateRefInRunArg old new arg of
      Nothing -> pure ""
      Just txt -> pure txt

updateRefInRunArg :: Id -> Maybe Id -> RunArg -> Maybe RunArg
updateRefInRunArg _ _ (ArgPlain txt) = Just $ ArgPlain txt
updateRefInRunArg old new (ArgResult i cmp) | i == old = flip ArgResult cmp <$> new
updateRefInRunArg _ _ (ArgResult i cmp) = Just $ ArgResult i cmp
updateRefInRunArg _ _ (ArgResultSame cmp) = Just $ ArgResultSame cmp
updateRefInRunArg old new (ArgEntry i) | i == old = ArgEntry <$> new
updateRefInRunArg _ _ (ArgEntry i) = Just $ ArgEntry i
updateRefInRunArg old new (ArgEntryInput i input) | i == old = flip ArgEntryInput input <$> new
updateRefInRunArg _ _ (ArgEntryInput i input) = Just $ ArgEntryInput i input
updateRefInRunArg old new (ArgCode i code) | i == old = flip ArgCode code <$> new
updateRefInRunArg _ _ (ArgCode i code) = Just $ ArgCode i code

updateRefInAttrData :: Id -> Maybe Id -> AttrData -> AttrData
updateRefInAttrData old new attrData =
  AttrData
    { _attrArg = M.mapMaybe (updateRefInRunArg old new) $ attrData ^. attrArg,
      _attrEnv = M.mapMaybe (updateRefInRunArg old new) $ attrData ^. attrEnv,
      _attrStdIn = (attrData ^. attrStdIn) >>= updateRefInRunArg old new,
      _attrType = attrData ^. attrType,
      _attrSetup = attrData ^. attrSetup
    }

updateRefInAttr :: Id -> Maybe Id -> Attr -> Attr
updateRefInAttr old new = attrMtdt %~ mconcat . map updateRefInMtdt . M.toList
  where
    updateRefInMtdt :: (Text, [Text]) -> Map Text [Text]
    updateRefInMtdt (key, vals) =
      let oldMtdt = parseAttrMtdt key vals
       in let newMtdt = updateRefInAttrData old new oldMtdt
           in let rendered = renderAttrData newMtdt
               in if M.null rendered
                    then (if oldMtdt == newMtdt then M.singleton key vals else M.empty)
                    else rendered
