module Main (main) where

import Control.Monad (replicateM)
import Data.Char (isDigit, toLower)
import Data.List (nub, stripPrefix)
import Data.Maybe (catMaybes, fromMaybe, isJust, listToMaybe, mapMaybe, maybeToList)
import GHC.Conc (getNumProcessors)
import System.Directory
  ( doesFileExist
  , getCurrentDirectory
  , makeAbsolute
  )
import System.Environment (getArgs, lookupEnv)
import System.Exit (die)
import System.FilePath (takeDirectory, (</>))
import System.IO (BufferMode (LineBuffering), hSetBuffering, readFile', stdout)
import Text.PrettyPrint (Doc, empty, render, text, vcat)
import Text.Read (readMaybe)
import Tune.Build
  ( Area (..)
  , Code (..)
  , Config (..)
  , Parallel (..)
  , Run (..)
  , Scenario (..)
  , Setup (..)
  , configLabel
  , findCompiler
  , findHaddock
  , measure
  , prepare
  )
import Tune.Report
  ( Row (..)
  , choose
  , configFile
  , diagnosis
  , fits
  , beats
  , margin
  , notes
  , peak
  , replSummary
  , rowArea
  , seconds
  , table
  , verdict
  )

-- | What to look for.
data Search
  = -- | Nothing: build once and report.
    Diagnose
  | -- | The allocation area, for the build as the arguments have it.
    SearchArea
  | -- | The jobs, how GHC compiles in parallel, and the allocation area.
    SearchAll
  deriving (Eq)

data Opts = Opts
  { optSearch :: Search
  , optScenario :: Scenario
  , optRuns :: Maybe Int
  , optSizes :: Maybe [Int]
  , optMemory :: Maybe Integer
  , optGhc :: Maybe FilePath
  , optWork :: Maybe FilePath
  , optWrite :: Maybe FilePath
  , optArgs :: [String]
  }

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
    , "  --search          try other numbers of jobs, GHC compiling in parallel"
    , "                    by cabal's semaphore or with threads of its own, and"
    , "                    larger allocation areas (GHC's -A setting)"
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
options = go (Opts Diagnose Build Nothing Nothing Nothing Nothing Nothing Nothing [])
  where
    go o = \case
      "--haddock" : rest -> go o{optScenario = Haddock} rest
      "--repl" : rest -> go o{optScenario = Repl} rest
      "--search" : rest -> go o{optSearch = SearchAll} rest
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

-- | The nearest directory at or above this one with a @cabal.project@,
-- or this one.
projectRoot :: FilePath -> IO FilePath
projectRoot start = go start
  where
    go dir = do
      found <- doesFileExist $ dir </> "cabal.project"
      let up = takeDirectory dir
      if
        | found -> pure dir
        | up == dir -> pure start
        | otherwise -> go up

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  -- cabal runs an external command as "cabal-tune tune ARGUMENT...".
  opts <- either die pure . options $ case args of
    "tune" : rest -> rest
    rest -> rest
  cabal <- fromMaybe "cabal" <$> lookupEnv "CABAL_EXTERNAL_CABAL_PATH"
  root <- projectRoot =<< getCurrentDirectory
  work <- makeAbsolute . fromMaybe (root </> "dist-newstyle" </> "tune") . optWork $ opts
  -- A compiler among cabal's arguments would take the place of our wrapper.
  let (theirs, others) = withoutCompiler $ optArgs opts
      (theirHaddock, rest) = withoutHaddock others
      scenario = optScenario opts
      -- The repl takes one target unless told otherwise, so leave it to
      -- cabal to pick the package of this directory.
      passed = if null rest && scenario /= Repl then ["all"] else rest
      given = case optGhc opts of
        Nothing -> theirs
        ours -> ours
  ghc <- either die pure =<< findCompiler cabal work passed given
  haddock <- case scenario of
    Haddock -> fmap Just . either die pure =<< findHaddock ghc theirHaddock
    _ -> pure Nothing
  let setup =
        Setup
          { setupCabal = cabal
          , setupGhc = ghc
          , setupHaddock = haddock
          , setupWork = work
          , setupArgs = passed
          }
      budget = optMemory opts
      -- Haddock and the repl take seconds, where one run tells too little.
      runs = fromMaybe (if scenario == Build then 1 else 2) $ optRuns opts
      asGiven = Config scenario AsGiven AsConfigured Source
  either die pure =<< prepare scenario setup
  case optSearch opts of
    Diagnose -> do
      base <- row setup runs asGiven
      objects <- case scenario of
        Repl -> do
          first <- row setup 1 asGiven{configCode = ObjectsFirst}
          later <- row setup runs asGiven{configCode = ObjectsLater}
          pure . vcat . map text $
            [ ""
            , "Keeping object code, with --repl-options=-fobject-code, the first start"
            , "took "
                ++ show1 (seconds first)
                ++ " s and later starts "
                ++ show1 (seconds later)
                ++ " s."
            ]
        _ -> pure empty
      putStrLn . render . vcat $ [text "", diagnosis base, objects, notes base]
    SearchArea -> do
      base <- row setup (fromMaybe 2 $ optRuns opts) asGiven
      let area megabytes = asGiven{configArea = Megabytes megabytes}
      rows <- case optSizes opts of
        Just sizes -> traverse (row setup runs . area) sizes
        Nothing -> climb setup runs base [16, 32, 64, 128, 256]
      report opts root budget base rows empty
    SearchAll -> do
      before <- row setup runs asGiven
      rows <- case scenario of
        Build -> explore setup runs budget before
        Haddock -> exploreThreads 4 8 setup runs budget before
        Repl -> exploreThreads 8 4 setup runs budget before
      -- The first build again, last, to see whether the machine has kept
      -- its speed. The gap between the two also widens the margin.
      after <- row setup 1 asGiven
      let base = before{rowRuns = rowRuns before ++ rowRuns after}
      case scenario of
        Repl -> do
          sources <- withoutArea setup runs budget base rows
          -- The same again for a repl that keeps object code: its first
          -- start, searched, and then later starts with what that chose.
          first <- row setup runs asGiven{configCode = ObjectsFirst}
          firsts <- withoutArea setup runs budget first =<< exploreThreads 8 4 setup runs budget first
          let chosen = rowConfig $ choose budget first firsts
          laters <-
            traverse (row setup runs)
              . nub
              $ [asGiven{configCode = ObjectsLater}, chosen{configCode = ObjectsLater}]
          putStrLn . render . vcat $
            [ text ""
            , table $ base : sources ++ first : firsts ++ laters
            , text ""
            , replSummary root budget (base, sources) (first, firsts) laters
            , drift before after
            ]
        _ -> report opts root budget base rows $ drift before after

-- | Say what the search found, and write the settings if asked to.
report :: Opts -> FilePath -> Maybe Integer -> Row -> [Row] -> Doc -> IO ()
report opts root budget base rows extra = do
  -- Only when there are settings to recommend. The file goes in the
  -- project's directory, so that the import can name it as it is.
  let chosen = rowConfig $ choose budget base rows
  written <- case optWrite opts of
    Just _ | configScenario chosen == Repl -> pure Nothing
    Just file | chosen /= rowConfig base -> do
      let path = root </> file
      there <- doesFileExist path
      existing <- if there then Just <$> readFile' path else pure Nothing
      case configFile existing chosen of
        Just contents -> writeFile path contents >> pure (Just file)
        Nothing -> do
          putStrLn $
            file ++ " is not a file cabal-tune wrote, so it is left alone. Name another with --write=FILE."
          pure Nothing
    _ -> pure Nothing
  putStrLn . render . vcat $
    [ text ""
    , table (base : rows)
    , text ""
    , verdict written budget base rows
    , extra
    , notes base
    ]

-- | A warning when the first build took much longer or shorter the second
-- time than the first.
drift :: Row -> Row -> Doc
drift before after
  | abs (seconds after - seconds before) > 0.05 * seconds before =
      vcat . map text $
        [ ""
        , "Note: as configured it took "
            ++ show1 (seconds before)
            ++ " s at the start of the search and "
            ++ show1 (seconds after)
            ++ " s at the end, so"
        , "something else was using the machine for part of it. Differences smaller"
        , "than that gap have been taken for noise; a search on a quiet machine"
        , "would tell more."
        ]
  | otherwise = empty

-- | Build with one configuration and say how it went. A build that fails
-- ends the program.
row :: Setup -> Int -> Config -> IO Row
row setup runs config = do
  results <- replicateM runs $ either die pure =<< measure setup config
  timed config results
  pure $ Row config results

-- | As 'row', but a build that fails only rules the configuration out: an
-- older cabal or GHC may not have what it asks for.
attempt :: Setup -> Int -> Config -> IO (Maybe Row)
attempt setup runs config = do
  results <- sequence <$> replicateM runs (measure setup config)
  case results of
    Right rs -> timed config rs >> pure (Just $ Row config rs)
    Left err -> do
      putStrLn $ configLabel config ++ ": left out, " ++ firstLine err
      pure Nothing
  where
    firstLine =
      fromMaybe "the build failed"
        . listToMaybe
        . filter (`notElem` ["", "the build failed:"])
        . lines

timed :: Config -> [Run] -> IO ()
timed config results =
  putStrLn . unwords $
    (configLabel config ++ ":") : [show1 (runSeconds r) ++ " s" | r <- results]

show1 :: Double -> String
show1 x = show (fromIntegral (round (10 * x) :: Int) / 10 :: Double)

-- | Try larger areas. Once one has beaten the build as configured, stop
-- when two in a row fail to beat the fastest so far by more than the
-- margin. Before that, go on: small areas can be slower and large ones
-- faster.
climb :: Setup -> Int -> Row -> [Int] -> IO [Row]
climb setup runs base = go base False (0 :: Int)
  where
    go _ _ _ [] = pure []
    go best gained misses (megabytes : sizes) = do
      r <- row setup runs (rowConfig base){configArea = Megabytes megabytes}
      let better = beats (margin base) r best
          misses' = if better then 0 else misses + 1
          best' = if seconds r < seconds best then r else best
      if (gained || better) && misses' >= 2
        then pure [r]
        else (r :) <$> go best' (gained || better) misses' sizes

-- | Look for the fastest way to run the build, one setting at a time.
-- The settings turned out nearly independent of each other when measured,
-- so this takes about eight builds where trying every combination would
-- take dozens.
--
-- 1. How GHC compiles in parallel: by cabal's semaphore, or with threads
--    of its own. Both with a 64 MB area, since the area changes which wins.
-- 2. The area, for the winner: half and double, and further out in
--    whichever direction is still gaining.
-- 3. The jobs: as many as the machine has cores, if that is more than the
--    eight (or fewer) of the first two steps.
-- 4. If everything so far holds more memory than allowed, smaller areas
--    and then fewer jobs until something fits.
explore :: Setup -> Int -> Maybe Integer -> Row -> IO [Row]
explore setup runs budget base = do
  cores <- getNumProcessors
  let first = max 1 $ min 8 cores
      try = attempt setup runs
      noise = margin base
  threads <- try $ Config Build (Threads first) (Megabytes 64) Source
  semaphore <- try $ Config Build (Semaphore first) (Megabytes 64) Source
  case pick noise threads semaphore of
    Nothing -> pure []
    Just start -> do
      let mode = case configParallel $ rowConfig start of
            Semaphore _ -> Semaphore
            _ -> Threads
          with n megabytes = Config Build (mode n) (Megabytes megabytes) Source
      -- Step 2.
      half <- try $ with first 32
      double <- try $ with first 128
      let near = start : catMaybes [half, double]
          fastest = minimum . map seconds $ near
          gaining r = seconds r <= (1 + noise) * fastest
          leading r = all (beats noise r) [o | o <- near, rowConfig o /= rowConfig r]
      quarter <- if maybe False gaining half then try $ with first 16 else pure Nothing
      fourfold <- if maybe False leading double then try $ with first 256 else pure Nothing
      let areas = near ++ catMaybes [quarter, fourfold]
          settled = choose budget base areas
          fitting = any (fits budget) areas
      -- Step 3, unless nothing so far fits, when more jobs won't either.
      more <-
        if cores > first && fitting && rowConfig settled /= rowConfig base
          then try $ Config Build (mode cores) (rowArea settled) Source
          else pure Nothing
      let tried = catMaybes [threads, semaphore] ++ drop 1 areas ++ catMaybes [more]
      -- Step 4, from whichever held the least.
      smaller <-
        if isJust budget && not fitting
          then
            shrink try budget (map rowConfig tried)
              . rowConfig
              . minimumOn (fromMaybe 0 . peak)
              $ areas
          else pure []
      pure $ tried ++ smaller
  where
    -- The faster, or if neither is by more than the margin, the one that
    -- held less memory.
    pick noise (Just a) (Just b)
      | beats noise a b = Just a
      | beats noise b a = Just b
      | fromMaybe 0 (peak a) <= fromMaybe 0 (peak b) = Just a
      | otherwise = Just b
    pick _ a b = listToMaybe $ catMaybes [a, b]
    minimumOn f = foldr1 $ \a b -> if f a <= f b then a else b

-- | Look for the fastest way to run haddock or start the repl: threads
-- for the GHC inside haddock or for GHCi, and a larger area. cabal's jobs
-- are left as given.
--
-- 1. The first number of threads (or as many as the machine has cores, if
--    fewer) with a 64 MB area.
-- 2. The area: half and double, and further out in whichever direction is
--    still gaining.
-- 3. The other number of threads, if the machine has the cores. Measured
--    by hand, haddock did as well with four threads as with more, and the
--    repl needed eight, so each starts at its own and tries the other's.
-- 4. If everything so far holds more memory than allowed, smaller areas
--    and then fewer threads until something fits.
exploreThreads :: Int -> Int -> Setup -> Int -> Maybe Integer -> Row -> IO [Row]
exploreThreads usual other setup runs budget base = do
  cores <- getNumProcessors
  let first = max 1 $ min usual cores
      try = attempt setup runs
      noise = margin base
      -- What is run, and for the repl how it loads modules, as the first.
      given = rowConfig base
      with n megabytes = given{configParallel = Threads n, configArea = Megabytes megabytes}
  started <- try $ with first 64
  case started of
    Nothing -> pure []
    Just start -> do
      half <- try $ with first 32
      double <- try $ with first 128
      let near = start : catMaybes [half, double]
          fastest = minimum . map seconds $ near
          gaining r = seconds r <= (1 + noise) * fastest
          leading r = all (beats noise r) [o | o <- near, rowConfig o /= rowConfig r]
      quarter <- if maybe False gaining half then try $ with first 16 else pure Nothing
      fourfold <- if maybe False leading double then try $ with first 256 else pure Nothing
      let areas = near ++ catMaybes [quarter, fourfold]
          settled = choose budget base areas
          fitting = any (fits budget) areas
      more <-
        if cores >= other && other /= first && fitting && rowConfig settled /= rowConfig base
          then try given{configParallel = Threads other, configArea = rowArea settled}
          else pure Nothing
      let tried = areas ++ catMaybes [more]
      smaller <-
        if isJust budget && not fitting
          then
            shrink try budget (map rowConfig tried)
              . rowConfig
              . foldr1 (\a b -> if fromMaybe 0 (peak a) <= fromMaybe 0 (peak b) then a else b)
              $ areas
          else pure []
      pure $ tried ++ smaller

-- | For the repl, also try what was chosen without its area, if that
-- hasn't been tried: it is all that a .ghci file can set.
withoutArea :: Setup -> Int -> Maybe Integer -> Row -> [Row] -> IO [Row]
withoutArea setup runs budget base rows
  | chosen == rowConfig base || bare `elem` map rowConfig rows = pure rows
  | otherwise = (rows ++) . maybeToList <$> attempt setup runs bare
  where
    chosen = rowConfig $ choose budget base rows
    bare = chosen{configArea = AsConfigured}

-- | Try smaller and smaller configurations until one keeps within the
-- memory allowed: first smaller areas, then fewer jobs. Those already
-- tried are passed over.
shrink
  :: (Config -> IO (Maybe Row))
  -> Maybe Integer
  -> [Config]
  -> Config
  -> IO [Row]
shrink try budget done config@(Config _ parallel area _) = go $ filter (`notElem` done) candidates
  where
    go [] = pure []
    go (c : cs) = do
      tried <- try c
      case tried of
        Just r
          | fits budget r -> pure [r]
          | otherwise -> (r :) <$> go cs
        Nothing -> go cs
    candidates =
      [config{configArea = a} | a <- smallerAreas]
        ++ [config{configParallel = mode n, configArea = AsConfigured} | n <- fewerJobs]
    smallerAreas = case area of
      Megabytes now -> [Megabytes a | a <- [32, 16], a < now] ++ [AsConfigured]
      AsConfigured -> []
    (mode, jobs) = case parallel of
      Semaphore n -> (Semaphore, n)
      Threads n -> (Threads, n)
      AsGiven -> (Threads, 1)
    fewerJobs = takeWhile (>= 2) . drop 1 . iterate (`div` 2) $ jobs
