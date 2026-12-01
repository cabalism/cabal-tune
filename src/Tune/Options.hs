-- | The tool's own options, and what it takes out of cabal's.
module Tune.Options
  ( Search (..)
  , Method (..)
  , Opts (..)
  , usage
  , options
  , size
  , withoutCompiler
  , withoutHaddock
  ) where

import Data.Char (isDigit, toLower)
import Data.List (stripPrefix)
import Data.Maybe (listToMaybe, mapMaybe)
import Text.PrettyPrint (render, text, vcat)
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

usage :: String
usage =
  render . vcat . map text $
    [ "Usage: cabal-tune [OPTION...] [CABAL BUILD ARGUMENT...]"
    , ""
    , "Build a project from clean and report how much of the time GHC spent"
    , "collecting garbage. With --search, repeat the build with other settings"
    , "and say which to use."
    , ""
    , "  --haddock         time cabal haddock in place of cabal build, and"
    , "                    with a search try threads and areas for haddock"
    , "  --repl            time cabal repl starting, and with a search try"
    , "                    threads and areas for GHCi"
    , "  --rebuild         time cabal build after an edit to one module of a"
    , "                    project that is built, say where the time goes, and"
    , "                    with a search try threads, an area and other linkers"
    , "  --edit MODULE     with --rebuild, the module edited (default the one"
    , "                    with the most object code in the largest component)"
    , "  --empty-store     time the build from an empty store, with all that the"
    , "                    project depends on, as a build in CI is. The settings"
    , "                    tried reach those packages too"
    , "  --search          try other numbers of jobs, GHC compiling in parallel"
    , "                    by cabal's semaphore or with threads of its own, and"
    , "                    larger allocation areas (GHC's -A setting), and"
    , "                    another linker if one is installed"
    , "  --search=fit      as --search, but for the jobs and GHC's threads fit a"
    , "                    surface to seven builds spread over both and build"
    , "                    where it expects the fastest, in place of starting"
    , "                    from eight of each. Some five builds more"
    , "  --search-area     try larger allocation areas only, leaving the jobs"
    , "                    and the rest as the arguments have them"
    , "  --max-memory SIZE leave out settings that hold more than this at once,"
    , "                    such as 8g or 6000m"
    , "  --runs N          builds per setting (default 1, or 2 for the first"
    , "                    of --search-area and with --haddock and --repl)"
    , "  --sizes A,B,...   with --search-area, the areas to try, in megabytes,"
    , "                    smallest first, and try all of them (default"
    , "                    16,32,64,128,256, stopping after a gain when two in"
    , "                    a row are no faster)"
    , "  --with-ghc GHC    the compiler, if the one the project builds with"
    , "                    can't be found"
    , "  --work-dir DIR    where to build (default dist-newstyle/tune)"
    , "  --write[=FILE]    with a search, write the settings to a file to"
    , "                    import from cabal.project.local (default"
    , "                    cabal.tune.config) and don't print them"
    , ""
    , "Everything from the first argument that isn't one of these options is"
    , "passed to cabal build, so give the targets and the options you build"
    , "with, such as -O0 -j8 --ghc-options=-j8. The default target is all."
    , "--search sets the jobs itself and compares with the build as given."
    ]

options :: [String] -> Either String Opts
options = go (Opts Diagnose Steps Build Nothing Nothing Nothing Nothing Nothing Nothing Nothing False [])
  where
    go o = \case
      "--haddock" : rest -> go o{optScenario = Haddock} rest
      "--repl" : rest -> go o{optScenario = Repl} rest
      "--rebuild" : rest -> go o{optScenario = Rebuild} rest
      "--empty-store" : rest -> go o{optStore = True} rest
      "--edit" : m : rest -> go o{optEdit = Just m} rest
      "--search" : rest -> go o{optSearch = SearchAll} rest
      "--search=steps" : rest -> go o{optSearch = SearchAll, optMethod = Steps} rest
      "--search=fit" : rest -> go o{optSearch = SearchAll, optMethod = Fit} rest
      "--search-area" : rest -> go o{optSearch = SearchArea} rest
      "--max-memory" : m : rest
        | Just bytes <- size m -> go o{optMemory = Just bytes} rest
        | otherwise -> Left $ "--max-memory wants a size such as 8g or 6000m, not " ++ m
      "--runs" : n : rest
        | Just k <- readMaybe n, k > 0 -> go o{optRuns = Just k} rest
        | otherwise -> Left $ "--runs wants a count, not " ++ n
      "--sizes" : s : rest
        | Just sizes <- traverse readMaybe (splitOn ',' s)
        , not (null sizes)
        , all (> 0) sizes ->
            go o{optSizes = Just sizes} rest
        | otherwise -> Left $ "--sizes wants megabytes such as 16,32,64, not " ++ s
      "--with-ghc" : g : rest -> go o{optGhc = Just g} rest
      "--work-dir" : d : rest -> go o{optWork = Just d} rest
      "--write" : rest -> go o{optWrite = Just "cabal.tune.config"} rest
      arg : rest
        | Just file <- stripPrefix "--write=" arg ->
            if null file
              then Left "--write= wants a file name"
              else go o{optWrite = Just file} rest
      ["--help"] -> Left usage
      "--" : rest -> Right o{optArgs = rest}
      rest -> Right o{optArgs = rest}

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
  flag : ghc : rest
    | flag `elem` ["-w", "--with-compiler", "--with-ghc"] ->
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
