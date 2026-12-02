-- | The tool's own options, and what it takes out of cabal's.
module Tune.Options
  ( Search (..)
  , Method (..)
  , Opts (..)
  , usage
  , options
  , optionsOrExit
  , size
  , withoutCompiler
  , withoutHaddock
  ) where

import Data.Char (isDigit, toLower)
import Data.List (stripPrefix)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Version (showVersion)
import Options.Applicative
import Options.Applicative.Help (renderHelp)
import Paths_cabal_tune (version)
import System.Exit (ExitCode (..), die, exitSuccess)
import Text.Read (readMaybe)
import Tune.Build (Scenario (..))

-- | What to look for.
data Search
  = -- | Nothing: build once and report.
    Diagnose
  | -- | The allocation area, for the build as the arguments have it.
    SearchArea
  | -- | The jobs, how GHC compiles in parallel, and the allocation area.
    SearchAll
  deriving (Eq, Show)

-- | How a search of the build goes about the jobs and the threads.
data Method
  = -- | One setting at a time, from fixed starting points.
    Steps
  | -- | A surface fitted to a spread of builds, and then the builds it
    -- expects to be fastest.
    Fit
  deriving (Eq, Show)

data Opts = Opts
  { optSearch :: Search
  , optMethod :: Method
  , optScenario :: Scenario
  , optRuns :: Maybe Int
  , optSizes :: Maybe [Int]
  , optMemory :: Maybe Integer
  , optGhc :: Maybe FilePath
  , optWork :: Maybe FilePath
  , optWrite :: Maybe FilePath
  , optEdit :: Maybe String
  , optStore :: Bool
  , optArgs :: [String]
  }
  deriving (Eq, Show)

-- | The help.
usage :: String
usage = either id (const "") $ options ["--help"]

-- | The options, or what to say in place of running: the help, or what
-- was wrong.
options :: [String] -> Either String Opts
options args = case parse args of
  Success opts -> Right opts
  Failure failed -> Left . fst $ said failed
  CompletionInvoked _ -> Left "completion isn't offered"

-- | The options from the command line. Prints the help and stops, or says
-- what was wrong and fails.
optionsOrExit :: [String] -> IO Opts
optionsOrExit args = case parse args of
  Success opts -> pure opts
  Failure failed -> case said failed of
    (text, ExitSuccess) -> putStrLn text >> exitSuccess
    (text, _) -> die text
  CompletionInvoked _ -> die "completion isn't offered"

-- | What a failure to parse has to say, and whether it is one: asking for
-- the help isn't. Of a real one, only what was wrong, without the summary
-- of every option that the library adds, which buries it.
said :: ParserFailure ParserHelp -> (String, ExitCode)
said failed = case execFailure failed "cabal-tune" of
  (help', ExitSuccess, columns') -> (renderHelp columns' help', ExitSuccess)
  (help', code, columns') ->
    ( renderHelp columns' mempty{helpError = helpError help'} ++ "\nSee cabal-tune --help."
    , code
    )

-- | --version prints the version and stops, as --help does the help.
versioner :: Parser (a -> a)
versioner =
  infoOption ("cabal-tune " ++ showVersion version) $
    long "version" <> help "Show the version and stop"

parse :: [String] -> ParserResult Opts
parse args = execParserPure (prefs $ columns 80) described $ ours ++ "--" : theirs
  where
    (ours, theirs) = own args

-- | Our options, from the front of the arguments, and the rest, which
-- are cabal's: everything from the first argument that isn't an option
-- of ours, or after a "--".
--
-- The library can pass on options it doesn't know, but then goes on
-- taking ours from among them, and cabal has options by the same names,
-- such as --with-ghc.
own :: [String] -> ([String], [String])
own = \case
  [] -> ([], [])
  "--" : rest -> ([], rest)
  arg : given : rest
    | arg `elem` valued -> let (ours, theirs) = own rest in (arg : given : ours, theirs)
  arg : rest
    | name arg `elem` alone ++ valued -> let (ours, theirs) = own rest in (arg : ours, theirs)
  rest -> ([], rest)
  where
    name = takeWhile (/= '=')
    alone =
      [ "--search"
      , "--search-fit"
      , "--search-area"
      , "--haddock"
      , "--repl"
      , "--rebuild"
      , "--empty-store"
      , "--write"
      , "--help"
      , "-h"
      , "--version"
      ]
    valued = ["--max-memory", "--runs", "--sizes", "--with-ghc", "--work-dir", "--edit", "--write-to"]

described :: ParserInfo Opts
described =
  info (parser <**> helper <**> versioner) $
    fullDesc
      <> progDesc
        "Build a project from clean and report how much of the time GHC spent \
        \collecting garbage. With --search, repeat the build with other settings \
        \and say which to use."
      <> footer
        "Everything from the first argument that isn't one of these options is \
        \passed to cabal build, so give the targets and the options you build \
        \with, such as -O0 -j8 --ghc-options=-j8. The default target is all. \
        \--search sets the jobs itself and compares with the build as given."

parser :: Parser Opts
parser =
  build
    <$> searching
    <*> scenario
    <*> optional
      ( option count $
          long "runs"
            <> metavar "N"
            <> help
              "Builds per setting. The default is 1, or 2 for the first of \
              \--search-area and with --rebuild, --haddock and --repl, or 3 \
              \where the build takes under ten seconds"
      )
    <*> optional
      ( option megabytes $
          long "sizes"
            <> metavar "A,B,..."
            <> help
              "With --search-area, the areas to try, in megabytes, smallest \
              \first, and try all of them. The default is 16,32,64,128,256, \
              \stopping after a gain when two in a row are no faster"
      )
    <*> optional
      ( option bytes $
          long "max-memory"
            <> metavar "SIZE"
            <> help "Leave out settings that hold more than this at once, such as 8g or 6000m"
      )
    <*> optional
      ( strOption $
          long "with-ghc"
            <> metavar "GHC"
            <> help "The compiler, if the one the project builds with can't be found"
      )
    <*> optional
      ( strOption $
          long "work-dir"
            <> metavar "DIR"
            <> help "Where to build. The default is dist-newstyle/tune"
      )
    <*> optional
      ( flag'
          "cabal.tune.config"
          ( long "write"
              <> help
                "With a search, write the settings to cabal.tune.config, to \
                \import from cabal.project.local, and don't print them"
          )
          <|> option
            named
            ( long "write-to"
                <> metavar "FILE"
                <> help "As --write, to a file of another name"
            )
      )
    <*> optional
      ( strOption $
          long "edit"
            <> metavar "MODULE"
            <> help
              "With --rebuild, the module edited. The default is the one with \
              \the most object code in the largest component"
      )
    <*> switch
      ( long "empty-store"
          <> help
            "Time the build from an empty store, with all that the project \
            \depends on, as a build in CI is. The settings tried reach those \
            \packages too"
      )
    <*> many (strArgument $ metavar "CABAL BUILD ARGUMENT...")
  where
    build (search, method) = Opts search method
    searching =
      flag'
        (SearchAll, Steps)
        ( long "search"
            <> help
              "Try other numbers of jobs, GHC compiling in parallel by cabal's \
              \semaphore or with threads of its own, larger allocation areas \
              \(GHC's -A setting), and another linker if one is installed. \
              \It goes by steps, from eight jobs and threads"
        )
        <|> flag'
          (SearchAll, Fit)
          ( long "search-fit"
              <> help
                "As --search, but for the jobs and the threads fit a surface \
                \to seven builds spread over both and build where it expects \
                \the fastest. A few builds more"
          )
        <|> flag'
          (SearchArea, Steps)
          ( long "search-area"
              <> help
                "Try larger allocation areas only, leaving the jobs and the \
                \rest as the arguments have them"
          )
        <|> pure (Diagnose, Steps)
    scenario =
      flag'
        Haddock
        ( long "haddock"
            <> help
              "Time cabal haddock in place of cabal build, and with a search \
              \try threads and areas for haddock"
        )
        <|> flag'
          Repl
          ( long "repl"
              <> help
                "Time cabal repl starting, and with a search try threads and \
                \areas for GHCi"
          )
        <|> flag'
          Rebuild
          ( long "rebuild"
              <> help
                "Time cabal build after an edit to one module of a project \
                \that is built, say where the time goes, and with a search \
                \try threads, an area and other linkers"
          )
        <|> pure Build
    count = eitherReader $ \n -> case readMaybe n of
      Just k | k > 0 -> Right (k :: Int)
      _ -> Left $ "wants a count, not " ++ n
    megabytes = eitherReader $ \given -> case traverse readMaybe (splitOn ',' given) of
      Just sizes | not (null sizes), all (> 0) sizes -> Right (sizes :: [Int])
      _ -> Left $ "wants megabytes such as 16,32,64, not " ++ given
    bytes = eitherReader $ \m ->
      maybe (Left $ "wants a size such as 8g or 6000m, not " ++ m) Right $ size m
    named = eitherReader $ \file ->
      if null file then Left "wants a file name" else Right file

-- | A size in bytes from digits and a unit, @g@ or @m@.
size :: String -> Maybe Integer
size s = case span isDigit s of
  (digits@(_ : _), [unit]) -> (*) <$> readMaybe digits <*> scale (toLower unit)
  _ -> Nothing
  where
    scale = \case
      'g' -> Just $ 1024 * 1024 * 1024
      'm' -> Just $ 1024 * 1024
      _ -> Nothing

-- | Take cabal's option for the compiler out of its arguments.
withoutCompiler :: [String] -> (Maybe FilePath, [String])
withoutCompiler = \case
  [] -> (Nothing, [])
  given : ghc : rest
    | given `elem` ["-w", "--with-compiler", "--with-ghc"] ->
        (Just ghc, snd $ withoutCompiler rest)
  arg : rest
    | Just ghc <- attached arg -> (Just ghc, snd $ withoutCompiler rest)
    | otherwise -> (arg :) <$> withoutCompiler rest
  where
    attached arg =
      listToMaybe . filter (not . null) . mapMaybe (`stripPrefix` arg) $
        ["--with-compiler=", "--with-ghc=", "-w"]

-- | Take cabal's option for haddock out of its arguments.
withoutHaddock :: [String] -> (Maybe FilePath, [String])
withoutHaddock = \case
  [] -> (Nothing, [])
  "--with-haddock" : haddock : rest -> (Just haddock, snd $ withoutHaddock rest)
  arg : rest
    | Just haddock <- stripPrefix "--with-haddock=" arg ->
        (Just haddock, snd $ withoutHaddock rest)
    | otherwise -> (arg :) <$> withoutHaddock rest

splitOn :: Char -> String -> [String]
splitOn c s = case break (== c) s of
  (a, _ : rest) -> a : splitOn c rest
  (a, []) -> [a]
