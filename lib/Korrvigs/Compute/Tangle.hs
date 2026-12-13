module Korrvigs.Compute.Tangle
  ( tangleExtractPositions,
    renderTangledRunArg,
    tangleCode,
    ReplacePos (..),
    rposValue,
    rposStart,
    rposLength,
  )
where

import Control.Lens
import Control.Monad
import Data.Maybe
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as LT
import qualified Data.Text.Lazy.Builder as Bld
import Korrvigs.Compute.Runnable
import Korrvigs.Entry
import Text.Parsec
import Text.Regex.TDFA

data ReplacePos = ReplacePos
  { _rposValue :: RunArg,
    _rposStart :: Int,
    _rposLength :: Int
  }
  deriving (Eq, Show)

makeLenses ''ReplacePos

tangleRegex :: Regex
tangleRegex =
  makeRegexOpts
    (defaultCompOpt {multiline = False})
    defaultExecOpt
    ("/korrvigs/(entry/[a-zA-Z0-9:]*|(code|comp|input)/[a-zA-Z0-9:]*/[a-zA-Z0-9-_:]*)" :: Text)

tangleImportP :: (Stream s m Char) => ParsecT s u m RunArg
tangleImportP = do
  void $ string "/korrvigs/"
  cs <- many1 alphaNum
  void $ char '/'
  i <- idP
  case cs of
    "entry" -> pure $ ArgEntry i
    "code" -> char '/' *> (ArgCode i <$> subIdP)
    "comp" -> char '/' *> (ArgResult i <$> subIdP)
    "input" -> char '/' *> (ArgEntryInput i <$> subIdP)
    _ -> fail $ "Unknown tangle kind " <> cs
  where
    idP = MkId . T.pack <$> many1 (alphaNum <|> oneOf ":")
    subIdP = T.pack <$> many1 (alphaNum <|> oneOf "-_:")

renderTangledRunArg :: RunArg -> Maybe Text
renderTangledRunArg (ArgResult i cmp) = Just $ "/korrvigs/comp/" <> unId i <> "/" <> cmp
renderTangledRunArg (ArgCode i code) = Just $ "/korrvigs/code/" <> unId i <> "/" <> code
renderTangledRunArg (ArgEntryInput i input) = Just $ "/korrvigs/input/" <> unId i <> "/" <> input
renderTangledRunArg (ArgEntry i) = Just $ "/korrvigs/entry/" <> unId i
renderTangledRunArg _ = Nothing

recogniseTangleImport :: Text -> MatchArray -> Maybe ReplacePos
recogniseTangleImport cde arr =
  ReplacePos
    <$> join (parseImport <$> mstart <*> mlen)
    <*> mstart
    <*> mlen
  where
    mstart = arr ^? ix 0 . _1
    mlen = arr ^? ix 0 . _2
    parseImport :: Int -> Int -> Maybe RunArg
    parseImport start len = case runParser tangleImportP () "<tangle>" (T.take len $ T.drop start cde) of
      Left _ -> Nothing
      Right ra -> Just ra

-- The returns positions are not overlapping, and ordered by start
tangleExtractPositions :: Text -> [ReplacePos]
tangleExtractPositions code = mapMaybe (recogniseTangleImport code) matches
  where
    matches :: [MatchArray]
    matches = matchAll tangleRegex code

replaceInCode ::
  (Monad m) =>
  (RunArg -> m Text) ->
  Int ->
  Text ->
  [ReplacePos] ->
  m Bld.Builder
replaceInCode _ start cde [] = pure $ Bld.fromText $ T.drop start cde
replaceInCode resolveArg start cde (rpos : rep) = do
  val <- resolveArg $ rpos ^. rposValue
  let startTxt = Bld.fromText (T.take (rpos ^. rposStart - start) $ T.drop start cde)
  end <- replaceInCode resolveArg (rpos ^. rposStart + rpos ^. rposLength) cde rep
  pure $ startTxt <> Bld.fromText val <> end

tangleCode ::
  (Monad m) =>
  (RunArg -> m Text) ->
  Text ->
  m LT.Text
tangleCode resolveArg code =
  Bld.toLazyText <$> replaceInCode resolveArg 0 code (tangleExtractPositions code)
