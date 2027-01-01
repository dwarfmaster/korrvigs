module Korrvigs.Compute.Runnable
  ( Executable (..),
    RunProfile (..),
    RunnableSetup (..),
    Runnable (..),
    RunArg (..),
    Hash,
    hashRunnable,
    runExecutable,
    runCode,
    runType,
    runArgs,
    runEnv,
    runStdIn,
    runSetup,
    runStpProfile,
    runStpFlags,
    runStpVersion,
    runStpOpt,
    runStpTangle,
    runDeps,
    run,
    runInOut,
    runPipe,
    runOut,
  )
where

import Conduit
import Control.Applicative ((<|>))
import Control.Arrow ((***))
import Control.Lens
import Control.Monad
import Control.Monad.Writer.Lazy
import qualified Crypto.Hash as Hsh
import Data.ByteString (ByteString)
import Data.ByteString.Builder
import Data.Conduit.Process
import Data.Default
import Data.Foldable (toList)
import Data.List (singleton)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map (Map)
import qualified Data.Map as M
import Data.Maybe
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Korrvigs.Compute.Type
import Korrvigs.Entry
import Korrvigs.Utils.Crypto
import NeatInterpolation
import System.Environment
import System.Exit
import System.FilePath
import System.IO.Temp

type Hash = Hsh.Digest Hsh.SHA256

data Executable
  = Bash
  | SwiProlog
  | PlainJson
  | PlainCsv
  | PlainText
  | Graphviz
  | CLang
  | CPPLang
  | Nix
  | Python
  | MatPlotLibPlot
  | Lua
  | Julia
  | Dhall
  | Perl
  | Raku
  | Haskell
  | HaskellDiagrams
  | Rust
  | OCaml
  | OpenScad
  | Povray
  | LaTeX
  | ConTeXt
  | GnuPlot
  | Asymptote
  | TiKZ
  deriving (Show, Eq, Ord, Bounded, Enum)

data RunArg
  = ArgPlain Text
  | ArgResult Id Text
  | ArgResultSame Text
  | ArgEntry Id
  | ArgEntryInput Id Text
  | ArgCode Id Text
  deriving (Show, Eq, Ord)

data RunProfile
  = RunRelease
  | RunDebug
  deriving (Show, Eq, Ord)

data RunnableSetup = RunnableSetup
  { _runStpProfile :: Maybe RunProfile,
    _runStpOpt :: Maybe Text,
    _runStpFlags :: [Text],
    _runStpVersion :: Maybe Text,
    _runStpTangle :: Bool
  }
  deriving (Show, Eq, Ord)

data Runnable = Runnable
  { _runExecutable :: Executable,
    _runCode :: Text,
    _runType :: RunnableType,
    _runArgs :: [RunArg],
    _runEnv :: Map Text RunArg,
    _runStdIn :: Maybe RunArg,
    _runSetup :: RunnableSetup
  }
  deriving (Show, Eq, Ord)

makeLenses ''RunnableSetup
makeLenses ''Runnable
makePrisms ''RunArg

instance Default RunnableSetup where
  def = RunnableSetup Nothing Nothing [] Nothing False

instance Semigroup RunnableSetup where
  r1 <> r2 =
    RunnableSetup
      { _runStpProfile = r1 ^. runStpProfile <|> r2 ^. runStpProfile,
        _runStpOpt = r1 ^. runStpOpt <|> r2 ^. runStpOpt,
        _runStpFlags = r1 ^. runStpFlags <> r2 ^. runStpFlags,
        _runStpVersion = r1 ^. runStpVersion <|> r2 ^. runStpVersion,
        _runStpTangle = r1 ^. runStpTangle || r2 ^. runStpTangle
      }

instance Monoid RunnableSetup where
  mempty = def

runDeps :: Runnable -> [(Id, Text)]
runDeps rbl =
  rbl
    ^.. ( (runArgs . each . _ArgResult)
            <> (runEnv . each . _ArgResult)
            <> (runStdIn . _Just . _ArgResult)
        )

data ExeProc = ExeProc
  { _exeCode :: FilePath,
    _exeCompileScript :: Maybe Text,
    _exeRun :: CreateProcess
  }

makeLenses ''ExeProc

noCompile :: FilePath -> CreateProcess -> ExeProc
noCompile code = ExeProc code Nothing

-- The first returned is an optional compilation step
runProc ::
  (MonadIO m) =>
  (RunArg -> m Text) ->
  (Bool -> FilePath -> Text -> m ()) ->
  FilePath ->
  Runnable ->
  m (Maybe CreateProcess, CreateProcess)
runProc resolveArg writeCode tmp rbl = do
  args <- mapM resolveArg $ rbl ^. runArgs
  let exePrc = mkExeProc (rbl ^. runExecutable) (rbl ^. runSetup) args (rbl ^. runType)
  let scriptPath = joinPath [tmp, exePrc ^. exeCode]
  writeCode (rbl ^. runSetup . runStpTangle) scriptPath (rbl ^. runCode)
  ev' <- M.fromList . fmap (T.pack *** T.pack) <$> liftIO getEnvironment
  ev'' <- mapM resolveArg $ rbl ^. runEnv
  let ev = M.union ev' ev''
  let runWithEnv = Just $ (T.unpack *** T.unpack) <$> M.toList ev
  compilePrc <- forM (exePrc ^. exeCompileScript) $ \script -> do
    liftIO $ TIO.writeFile (tmp </> "compile.sh") script
    pure $
      (proc "bash" ["compile.sh"])
        { cwd = Just tmp,
          env = runWithEnv
        }
  pure
    ( compilePrc,
      (exePrc ^. exeRun)
        { cwd = Just tmp,
          env = runWithEnv
        }
    )

procArgs :: Text -> RunnableSetup -> [Text] -> CreateProcess
procArgs bin stp = proc (T.unpack bin) . map T.unpack . (stp ^. runStpFlags <>)

onDebug :: [Text] -> RunProfile -> [Text]
onDebug flags RunDebug = flags
onDebug _ RunRelease = []

mkExeProc :: Executable -> RunnableSetup -> [Text] -> RunnableType -> ExeProc
mkExeProc Bash stp args _ =
  noCompile "code.sh" $ procArgs "bash" stp $ "code.sh" : args
mkExeProc SwiProlog stp args _ =
  noCompile "code.pl" $ procArgs "swipl" stp $ "code.pl" : "--" : args
mkExeProc PlainJson _ _ _ =
  noCompile "data.json" $ proc "cat" ["data.json"]
mkExeProc PlainCsv _ _ _ =
  noCompile "data.csv" $ proc "cat" ["data.csv"]
mkExeProc PlainText _ _ _ =
  noCompile "data.txt" $ proc "cat" ["data.txt"]
mkExeProc Graphviz stp _ tp = noCompile "data.dot" $ case tp of
  ScalarImage -> procArgs "dot" stp ["-Tjpg", "data.dot"]
  ScalarGraphic -> procArgs "dot" stp ["-Tpng", "data.dot"]
  VectorGraphic -> procArgs "dot" stp ["-Tsvg", "data.dot"]
  _ -> proc "false" []
mkExeProc CLang stp' args _ = mkCLikeBuildScript cfg "gcc" stp "code.c" args
  where
    cfg = (onDebug ["-g"], singleton . ("-O" <>), singleton . ("-std=" <>))
    stp = stp' & runStpVersion %~ Just . fromMaybe "c23"
mkExeProc CPPLang stp' args _ = mkCLikeBuildScript cfg "g++" stp "code.cpp" args
  where
    cfg = (onDebug ["-g"], singleton . ("-O" <>), singleton . ("-std=" <>))
    stp = stp' & runStpVersion %~ Just . fromMaybe "c++23"
mkExeProc Nix stp args tp =
  ExeProc
    { _exeCode = "data.nix",
      _exeCompileScript =
        Just
          [trimming|
      cat << EOF > eval.nix
      import ./data.nix $nixArgs
      EOF
    |],
      _exeRun = procArgs "nix" stp $ ["eval", "--impure"] <> tpArgs <> ["--file", "eval.nix"]
    }
  where
    nixArgs = T.intercalate " " $ nixEscape <$> args
    nixEscape arg = "\"" <> T.replace "\"" "\\\"" (T.replace "\\" "\\\\" arg) <> "\""
    tpArgs = case tp of
      ArbitraryJson -> ["--json"]
      _ -> []
mkExeProc Python stp args _ =
  noCompile "code.py" $ procArgs "python3" stp $ "code.py" : args
mkExeProc MatPlotLibPlot stp args tp =
  ExeProc
    { _exeCode = "code.py",
      _exeCompileScript =
        Just
          [trimming|
      python3 $flags code.py $bashArgs
    |],
      _exeRun = proc "cat" [T.unpack outfile]
    }
  where
    flags = bashFlags $ stp ^. runStpFlags
    bashArgs = bashFlags args
    outfile = case tp of
      ScalarImage -> "out.jpg"
      ScalarGraphic -> "out.png"
      _ -> "out.svg"
mkExeProc Lua stp args _ =
  noCompile "code.lua" $ procArgs "lua" stp $ "code.lua" : args
mkExeProc Julia stp args _ =
  noCompile "code.jl" $ procArgs "julia" stp $ "code.jl" : args
mkExeProc Dhall stp _ _ =
  noCompile "data.dhall" $ procArgs "dhall-to-json" stp ["--file", "data.dhall"]
mkExeProc Raku stp args _ =
  noCompile "code.raku" $ procArgs "raku" stp $ "code.raku" : args
mkExeProc Perl stp args _ =
  noCompile "code.pl" $ procArgs "perl" stp $ "code.pl" : args
mkExeProc Haskell stp' args _ = mkCLikeBuildScript cfg "ghc" stp "code.hs" args
  where
    cfg = (onDebug ["-g"], singleton . ("-O" <>), singleton . ("-X" <>))
    stp = stp' & runStpVersion %~ Just . fromMaybe "Haskell2010"
mkExeProc HaskellDiagrams stp' args tp =
  ExeProc
    { _exeCode = "code.hs",
      _exeCompileScript =
        Just
          [trimming|
      tac code.hs | awk '!p && /import/{print "main = mainWith diagram\nimport Diagrams.Backend.$backend.CmdLine"; p=1} 1' | tac > build.hs
      $compile
      ./korrvigs.out $nargs
    |],
      _exeRun = proc "cat" [T.unpack outfile]
    }
  where
    cfg = (onDebug ["-g"], singleton . ("-O" <>), singleton . ("-X" <>))
    stp = stp' & runStpVersion %~ Just . fromMaybe "Haskell2010"
    nargs = bashFlags $ args <> ["-o", outfile, "-w", "1000"]
    backend = case tp of
      VectorGraphic -> "SVG"
      _ -> "Rasterific"
    ext = runTypeExt tp
    outfile = "korrvigs." <> ext
    compile = clikeCompile cfg "ghc" stp "build.hs"
mkExeProc Rust stp args _ = mkCLikeBuildScript cfg "rustc" stp "code.rs" args
  where
    cfg = (onDebug ["-C", "debuginfo=2"], \o -> ["-C", "opt-level=" <> o], const [])
mkExeProc OCaml stp args _ = mkCLikeBuildScript cfg "ocamlc" stp "code.ml" args
  where
    cfg = (onDebug ["-g"], const [], const [])
mkExeProc OpenScad stp _ VectorGraphic =
  noCompile "model.scad" $ procArgs "openscad" stp ["model.scad", "--export-format", "svg", "-o", "-"]
mkExeProc OpenScad stp _ Model3D = openScad3d stp
mkExeProc OpenScad stp _ _ =
  noCompile "model.scad" $ procArgs "openscad" stp ["model.scad", "--export-format", "png", "-o", "-"]
mkExeProc Povray stp _ _ =
  noCompile "model.pov" $ procArgs "povray" stp ["model.pov", "-o-"]
mkExeProc LaTeX stp _ _ = texBuild stp "pdflatex"
mkExeProc ConTeXt stp _ _ = texBuild stp "context"
mkExeProc GnuPlot stp _ tp =
  noCompile "code.dem" $ procArgs "gnuplot" stp ["-e", "set term " <> tpFlag tp, "code.dem"]
  where
    tpFlag ScalarImage = "jpeg"
    tpFlag ScalarGraphic = "png"
    tpFlag VectorGraphic = "svg"
    tpFlag VectorDocument = "pdf"
    tpFlag _ = "jpeg"
mkExeProc Asymptote stp _ tp =
  noCompile "code.asy" $ procArgs "asy" stp ["-f", tpName tp, "code.asy", "-o", "-"]
  where
    tpName ScalarImage = "jpg"
    tpName ScalarGraphic = "png"
    tpName VectorDocument = "pdf"
    tpName _ = "pdf"
mkExeProc TiKZ stp _ _ =
  ExeProc
    { _exeCode = "input.tikz",
      _exeCompileScript =
        Just
          [trimming|
      cat << EOF > doc.tex
      \documentclass[tikz]{standalone}
      \begin{document}\begin{tikzpicture}
      \input{input.tikz}
      \end{tikzpicture}\end{document}
      EOF
      pdflatex $flags doc.tex
    |],
      _exeRun = proc "cat" ["doc.pdf"]
    }
  where
    flags = bashFlags $ stp ^. runStpFlags

bashFlags :: [Text] -> Text
bashFlags flags = T.intercalate " " $ escape <$> flags
  where
    escape f = "'" <> T.replace "'" "\\'" f <> "'"

clikeCompile ::
  (RunProfile -> [Text], Text -> [Text], Text -> [Text]) ->
  Text ->
  RunnableSetup ->
  FilePath ->
  Text
clikeCompile (prof, opt, version) gcc stp code =
  gcc <> " " <> bashFlags flags <> " -o korrvigs.out " <> T.pack code
  where
    mkFlag :: (a -> [Text]) -> Maybe a -> [Text]
    mkFlag bld val = bld =<< toList val
    flags =
      mkFlag prof (stp ^. runStpProfile)
        <> mkFlag opt (stp ^. runStpOpt)
        <> mkFlag version (stp ^. runStpVersion)
        <> stp ^. runStpFlags

mkCLikeBuildScript ::
  (RunProfile -> [Text], Text -> [Text], Text -> [Text]) ->
  Text ->
  RunnableSetup ->
  FilePath ->
  [Text] ->
  ExeProc
mkCLikeBuildScript setup gcc stp code args =
  ExeProc
    { _exeCode = code,
      _exeCompileScript =
        Just $ clikeCompile setup gcc stp code,
      _exeRun = proc "./korrvigs.out" $ T.unpack <$> args
    }

openScad3d :: RunnableSetup -> ExeProc
openScad3d stp =
  ExeProc
    { _exeCode = "model.scad",
      _exeCompileScript =
        Just
          [trimming|
        openscad $flags model.scad --export-format stl -o model.stl
        assimp export model.stl model.glb
      |],
      _exeRun = proc "cat" ["model.glb"]
    }
  where
    flags = bashFlags $ stp ^. runStpFlags

texBuild :: RunnableSetup -> Text -> ExeProc
texBuild stp tex =
  ExeProc
    { _exeCode = "doc.tex",
      _exeCompileScript = Just $ tex <> " " <> flags <> " doc.tex",
      _exeRun = proc "cat" ["doc.pdf"]
    }
  where
    flags = bashFlags $ stp ^. runStpFlags

hashRunnable ::
  (MonadFail m) =>
  (Id -> m Hash) ->
  (Id -> Text -> m Hash) ->
  (Id -> Text -> m Hash) ->
  (Id -> Text -> m Hash) ->
  Id ->
  Runnable ->
  m Hash
hashRunnable hashEntry hashComp hashInput hashCode curId rbl = fmap doHash . execWriterT $ do
  tell $ buildExe $ rbl ^. runExecutable
  tell sep
  tell $ stringUtf8 $ T.unpack $ rbl ^. runCode
  tell sep
  tell $ stringUtf8 $ T.unpack $ runTypeName $ rbl ^. runType
  tell sep
  tell $ int64BE $ toEnum $ length $ rbl ^. runArgs
  tell sep
  forM_ (rbl ^. runArgs) $ \arg -> do
    buildRunArg arg
    tell sep
  tell $ int64BE $ toEnum $ M.size $ rbl ^. runEnv
  tell sep
  forM_ (M.toList $ rbl ^. runEnv) $ \(ev, val) -> do
    tell $ stringUtf8 $ T.unpack ev
    tell sep
    buildRunArg val
    tell sep
  forM_ (rbl ^. runStdIn) $ \stdin -> do
    buildRunArg stdin
    tell sep
  forM_ (rbl ^. runSetup . runStpProfile) $ \case
    RunRelease -> tell "r"
    RunDebug -> tell "d"
  tell sep
  forM_ (rbl ^. runSetup . runStpOpt) $ tell . stringUtf8 . T.unpack
  tell sep
  tell $ stringUtf8 $ show $ length $ rbl ^. runSetup . runStpFlags
  tell sep
  forM_ (rbl ^. runSetup . runStpFlags) $ \flag -> do
    tell $ stringUtf8 $ T.unpack flag
    tell sep
  forM_ (rbl ^. runSetup . runStpVersion) $ tell . stringUtf8 . T.unpack
  tell sep
  where
    doHash :: Builder -> Hash
    doHash = Hsh.hashlazy . toLazyByteString
    sep :: Builder
    sep = word8 0
    buildExe :: Executable -> Builder
    buildExe Bash = stringUtf8 "bash"
    buildExe SwiProlog = stringUtf8 "swiprolog"
    buildExe PlainJson = stringUtf8 "json"
    buildExe PlainCsv = stringUtf8 "csv"
    buildExe PlainText = stringUtf8 "text"
    buildExe Graphviz = stringUtf8 "graphviz"
    buildExe CLang = stringUtf8 "c"
    buildExe CPPLang = stringUtf8 "cpp"
    buildExe Nix = stringUtf8 "nix"
    buildExe Python = stringUtf8 "python"
    buildExe MatPlotLibPlot = stringUtf8 "mathplotlib"
    buildExe Lua = stringUtf8 "lua"
    buildExe Julia = stringUtf8 "julia"
    buildExe Dhall = stringUtf8 "dhall"
    buildExe Raku = stringUtf8 "raku"
    buildExe Perl = stringUtf8 "perl"
    buildExe Haskell = stringUtf8 "haskell"
    buildExe HaskellDiagrams = stringUtf8 "haskell-diagrams"
    buildExe Rust = stringUtf8 "rust"
    buildExe OCaml = stringUtf8 "ocaml"
    buildExe OpenScad = stringUtf8 "openscad"
    buildExe Povray = stringUtf8 "povray"
    buildExe LaTeX = stringUtf8 "latex"
    buildExe ConTeXt = stringUtf8 "context"
    buildExe GnuPlot = stringUtf8 "gnuplot"
    buildExe Asymptote = stringUtf8 "asymptote"
    buildExe TiKZ = stringUtf8 "tikz"
    buildRunArg (ArgPlain txt) = do
      tell $ char8 'p'
      tell $ stringUtf8 $ T.unpack txt
    buildRunArg (ArgResult i cmp) = do
      hash <- lift $ hashComp i cmp
      tell $ char8 'c'
      tell $ stringUtf8 $ T.unpack $ digestToHexa hash
    buildRunArg (ArgResultSame cmp) = buildRunArg (ArgResult curId cmp)
    buildRunArg (ArgEntry i) = do
      hash <- lift $ hashEntry i
      tell $ char8 'e'
      tell $ stringUtf8 $ T.unpack $ digestToHexa hash
    buildRunArg (ArgEntryInput i input) = do
      hash <- lift $ hashInput i input
      tell $ char8 'i'
      tell $ stringUtf8 $ T.unpack $ digestToHexa hash
    buildRunArg (ArgCode i code) = do
      hash <- lift $ hashCode i code
      tell $ char8 'C'
      tell $ stringUtf8 $ T.unpack $ digestToHexa hash

runImpl ::
  (MonadUnliftIO m, MonadResource m) =>
  Runnable ->
  FilePath ->
  (FilePath -> RunArg -> m Text) ->
  ((RunArg -> m Text) -> Bool -> FilePath -> Text -> m ()) ->
  ConduitT () ByteString m () -> -- stdin
  ConduitT ByteString Void m a -> -- stdout
  ConduitT ByteString Void m b -> -- stderr
  m (ExitCode, a, b)
runImpl rbl tmp resolveArg writeCode stdin stdout stderr = do
  (mCompilePrc, prc) <- runProc (resolveArg tmp) (writeCode $ resolveArg tmp) tmp rbl
  compResult <- forM mCompilePrc $ \compilePrc ->
    sourceProcessWithStreams compilePrc (sourceFile "/dev/null") stdout stderr
  case compResult of
    Just (ExitFailure e, a, b) -> pure (ExitFailure e, a, b)
    _ -> sourceProcessWithStreams prc stdin stdout stderr

run ::
  (MonadUnliftIO m, MonadResource m) =>
  Runnable ->
  (FilePath -> RunArg -> m Text) ->
  ((RunArg -> m Text) -> Bool -> FilePath -> Text -> m ()) ->
  ConduitT () ByteString m () -> -- stdin
  ConduitT ByteString Void m a -> -- stdout
  ConduitT ByteString Void m b -> -- stderr
  m (ExitCode, a, b)
run rbl resolveArg writeCode stdin stdout stderr = withRunInIO $ \runInIO ->
  withSystemTempDirectory "korrvigs" $ \tmp ->
    runInIO $ runImpl rbl tmp resolveArg writeCode stdin stdout stderr

runPipe ::
  (MonadUnliftIO m, MonadResource m) =>
  NonEmpty (Id, Runnable) ->
  (Id -> FilePath -> RunArg -> m Text) ->
  ((RunArg -> m Text) -> Bool -> FilePath -> Text -> m ()) ->
  ConduitT () ByteString m () -> -- stdin
  ConduitT ByteString Void m a -> -- stdout
  m (Either ExitCode a) -- Return the exit code of the first failed runnable or the final value
runPipe (rbl :| []) resolveArg writeCode stdin stdout = do
  (exit, r) <- runInOut (rbl ^. _2) (resolveArg $ rbl ^. _1) writeCode stdin stdout
  case exit of
    ExitSuccess -> pure $ Right r
    ExitFailure _ -> pure $ Left exit
runPipe (rbl :| (nrbl : nrbls)) resolveArg writeCode stdin stdout = do
  (exit, output) <- runInOut (rbl ^. _2) (resolveArg $ rbl ^. _1) writeCode stdin sinkLazy
  case exit of
    ExitFailure _ -> pure $ Left exit
    ExitSuccess -> runPipe (nrbl :| nrbls) resolveArg writeCode (sourceLazy output) stdout

runInOut ::
  (MonadUnliftIO m, MonadResource m) =>
  Runnable ->
  (FilePath -> RunArg -> m Text) ->
  ((RunArg -> m Text) -> Bool -> FilePath -> Text -> m ()) ->
  ConduitT () ByteString m () -> -- stdin
  ConduitT ByteString Void m a -> -- stdout
  m (ExitCode, a)
runInOut rbl resolveArg writeCode stdin stdout =
  (\(a, b, _) -> (a, b)) <$> run rbl resolveArg writeCode stdin stdout sinkNull

runOut ::
  (MonadUnliftIO m, MonadResource m) =>
  Runnable ->
  (FilePath -> RunArg -> m Text) ->
  ((RunArg -> m Text) -> Bool -> FilePath -> Text -> m ()) ->
  ConduitT ByteString Void m a -> -- stdout
  ConduitT ByteString Void m b -> -- stderr
  m (ExitCode, a, b)
runOut rbl resolveArg writeCode stdout stderr = withRunInIO $ \runInIO -> do
  withSystemTempDirectory "korrvigs" $ \tmp -> runInIO $ do
    let stdin = case rbl ^. runStdIn of
          Just stdinV -> do
            stdinPath <- lift $ resolveArg tmp stdinV
            sourceFile $ T.unpack stdinPath
          Nothing -> sourceFile "/dev/null"
    runImpl rbl tmp resolveArg writeCode stdin stdout stderr
