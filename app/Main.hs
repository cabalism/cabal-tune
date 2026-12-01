module Main (main) where

import Control.Monad (replicateM, when)
import Data.List (nub)
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe, maybeToList)
import System.Directory
  ( doesFileExist
  , getCurrentDirectory
  , makeAbsolute
  , removeFile
  )
import System.Environment (getArgs, lookupEnv)
import System.Exit (die)
import System.FilePath (takeDirectory, (</>))
import System.IO (BufferMode (LineBuffering), hSetBuffering, readFile', stdout)
import Text.PrettyPrint (Doc, empty, render, text, vcat, ($$))
import Tune.Build
  ( Area (..)
  , Code (..)
  , Config (..)
  , Edit (..)
  , Linker (..)
  , Parallel (..)
  , GhcJobs (..)
  , Run (..)
  , Scenario (..)
  , Setup (..)
  , compilerGuard
  , configLabel
  , findCompiler
  , editedModule
  , findHaddock
  , linkers
  , measure
  , prepare
  , semaphoreUsed
  , split
  )
import Tune.Cores (usableCores)
import Tune.Fit (design, next)
import Tune.Options (Method (..), Opts (..), Search (..), options, withoutCompiler, withoutHaddock)
import Tune.Report
  ( Row (..)
  , choose
  , configFile
  , diagnosis
  , fits
  , lighter
  , marked
  , beats
  , contenders
  , noise
  , notes
  , refusals
  , peak
  , rebuildSplit
  , replSummary
  , rowArea
  , seconds
  , table
  , undecided
  , verdict
  )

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
          , setupStore = if optStore opts then Just (work </> "store") else Nothing
          , setupModule = optEdit opts
          , setupEdit = Edited
          }
      budget = optMemory opts
      -- Haddock and the repl take seconds, where one run tells too little.
      runs = fromMaybe (if scenario == Build then 1 else 2) $ optRuns opts
      asGiven = Config scenario AsGiven AsConfigured Source UsualLinker
  -- The compiler to put the settings under a condition on, where this
  -- cabal has conditions in project files, which is from 3.8.
  compiler <- compilerGuard cabal ghc
  when (optStore opts && scenario /= Build) $
    die "--empty-store is for the build, not with --rebuild, --haddock or --repl"
  either die pure =<< prepare scenario setup
  -- After the first builds, which make the directory.
  stale <- doesFileExist $ failuresFile setup
  when stale . removeFile $ failuresFile setup
  case optSearch opts of
    Diagnose | scenario == Rebuild -> do
      name <- editedModule setup
      let stage what edit = putStr (what ++ ", ") >> row setup{setupEdit = edit} runs asGiven
      checked <- stage "nothing changed" Checked
      relinked <- stage "linked again" Relinked
      edited <- stage "the module compiled again" Edited
      putStrLn . render . vcat $ [text "", rebuildSplit name checked relinked edited]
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
      warm scenario setup
      base <- row setup (fromMaybe 2 $ optRuns opts) asGiven
      each <- buildsOf opts scenario runs base
      let area megabytes = asGiven{configArea = Megabytes megabytes}
      rows <- case optSizes opts of
        Just sizes -> traverse (row setup each . area) sizes
        Nothing -> climb setup each base [16, 32, 64, 128, 256]
      confirmed <- confirm setup budget base rows
      (base', settled) <- settle setup budget base confirmed
      failed <- failures setup
      report opts compiler root budget base' settled failed
    SearchAll -> do
      warm scenario setup
      before <- row setup runs asGiven
      each <- buildsOf opts scenario runs before
      rows <- case scenario of
        Build -> explore (optMethod opts) setup each budget before
        Rebuild -> exploreRebuild setup runs budget before
        Haddock -> exploreThreads 4 8 setup runs budget before
        Repl -> exploreThreads 8 4 setup runs budget before
      -- The first build again, last, to see whether the machine has kept
      -- its speed. The gap between the two also counts as noise.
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
        _ -> do
          confirmed <- confirm setup budget base rows
          (base', settled) <- settle setup budget base confirmed
          failed <- failures setup
          report opts compiler root budget base' settled $ drift before after $$ failed

-- | How many times to build with each setting. Three, for a build of
-- under ten seconds, unless the number was given: such a build varies by
-- a good part of what the settings can gain it, and costs little to
-- repeat. Two searches of one 2 s build disagreed over whether anything
-- was faster, on the strength of one build that took 0.3 s longer.
--
-- The ten seconds are from one fast machine, and only save time: 'settle'
-- is what makes sure of a close call, however long the build.
buildsOf :: Opts -> Scenario -> Int -> Row -> IO Int
buildsOf opts scenario runs base
  | scenario == Build && isNothing (optRuns opts) && seconds base < 10 = do
      putStrLn "A build this short varies a good deal, so each setting is built three times."
      pure 3
  | otherwise = pure runs

-- | Build once without timing it, before a search of the build. The first
-- build of a search was the slower of the two as configured in three
-- searches of four, by up to 2%, and it is the one everything else is
-- compared with. With threads and a larger area, to have it over sooner:
-- it reads the same files whatever the settings. Haddock and the repl
-- have had an untimed run already.
warm :: Scenario -> Setup -> IO ()
warm scenario setup = case scenario of
  Build -> do
    cores <- usableCores
    putStrLn "Building once first, untimed."
    _ <- measure setup $ Config Build (Threads . max 1 $ min 8 cores) (Megabytes 64) Source UsualLinker
    pure ()
  _ -> pure ()

-- | Say what the search found, and write the settings if asked to.
report :: Opts -> Maybe String -> FilePath -> Maybe Integer -> Row -> [Row] -> Doc -> IO ()
report opts compiler root budget base rows extra = do
  -- Only when there are settings to recommend. The file goes in the
  -- project's directory, so that the import can name it as it is.
  let chosen = rowConfig $ choose budget base rows
  written <- case optWrite opts of
    Just _ | configScenario chosen `elem` [Repl, Rebuild] || optStore opts -> pure Nothing
    Just file | chosen /= rowConfig base -> do
      let path = root </> file
      there <- doesFileExist path
      existing <- if there then Just <$> readFile' path else pure Nothing
      case configFile compiler existing chosen of
        Just contents -> writeFile path contents >> pure (Just file)
        Nothing -> do
          putStrLn $
            file ++ " is not a file cabal-tune wrote, so it is left alone. Name another with --write=FILE."
          pure Nothing
    _ -> pure Nothing
  putStrLn . render . vcat $
    [ text ""
    , marked (base : rows)
    , text ""
    , verdict (optStore opts) compiler written budget base rows
    , extra
    , notes base
    , refusals base rows
    ]

-- | Build the closest of the settings once more, so that the choice among
-- them rests on two builds of each and on how much those two differ.
confirm :: Setup -> Maybe Integer -> Row -> [Row] -> IO [Row]
confirm setup budget base rows = case contenders budget base rows of
  [] -> pure rows
  close -> do
    putStrLn "The closest again, to tell them apart."
    traverse (again close) rows
  where
    again close r
      | rowConfig r `elem` close = do
          more <- attempt setup 1 $ rowConfig r
          pure $ maybe r (\m -> r{rowRuns = rowRuns r ++ rowRuns m}) more
      | otherwise = pure r

-- | Where the fastest setting looks faster than the build as configured
-- but not by more than the noise allows, build both again, three times at
-- most, until it is one or the other.
settle :: Setup -> Maybe Integer -> Row -> [Row] -> IO (Row, [Row])
settle setup budget = go (3 :: Int)
  where
    go 0 base rows = pure (base, rows)
    go n base rows = case undecided budget base rows of
      Nothing -> pure (base, rows)
      Just fastest -> do
        putStrLn "Too close to the build as configured to call, so both again."
        more <- attempt setup 1 $ rowConfig fastest
        again <- attempt setup 1 $ rowConfig base
        let add extra r = maybe r (\m -> r{rowRuns = rowRuns r ++ rowRuns m}) extra
            rows' = [if rowConfig r == rowConfig fastest then add more r else r | r <- rows]
        case (more, again) of
          (Nothing, Nothing) -> pure (base, rows)
          _ -> go (n - 1) (add again base) rows'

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
-- older cabal or GHC may not have what it asks for. So does a build asked
-- to use the semaphore whose compilers didn't, which ran as some other
-- configuration and would be recommended under the wrong name.
attempt :: Setup -> Int -> Config -> IO (Maybe Row)
attempt setup runs config = do
  results <- sequence <$> replicateM runs (measure setup config)
  case results of
    Right rs
      | Semaphore _ <- configParallel config
      , configScenario config `elem` [Build, Rebuild]
      , not (all semaphoreUsed rs) -> do
          putStrLn $ configLabel config ++ ": left out, " ++ unused rs
          pure Nothing
      | otherwise -> timed config rs >> pure (Just $ Row config rs)
    Left err -> do
      let said = firstLine err
      putStrLn $ configLabel config ++ ": left out, " ++ said
      appendFile (failuresFile setup) $ said ++ "\n"
      pure Nothing
  where
    firstLine =
      fromMaybe "the build failed"
        . listToMaybe
        . filter (`notElem` ["", "the build failed:"])
        . lines
    unused rs
      | any runSemaphoreRefused rs = "cabal and this GHC speak different versions of the semaphore protocol"
      | any ((SemaphoreOverridden `elem`) . runJobs) rs = "-j in the project's ghc-options took the semaphore's place"
      | otherwise = "no GHC took its jobs from the semaphore, which GHC has from 9.8"

-- | Where the reasons builds failed during a search are kept.
failuresFile :: Setup -> FilePath
failuresFile setup = setupWork setup </> "failed.txt"

-- | A warning when builds failed during a search. A setting that fails
-- one build in four isn't one to recommend without saying so, and such
-- failures come of compiling in parallel, which is what most settings
-- tried have in common.
failures :: Setup -> IO Doc
failures setup = do
  there <- doesFileExist $ failuresFile setup
  said <- if there then lines <$> readFile' (failuresFile setup) else pure []
  pure $ case said of
    [] -> empty
    first : _ ->
      vcat . map text $
        [ ""
        , "Note: " ++ show (length said) ++ " of the builds failed and their settings were left out. The"
        , "first said:"
        , "  " ++ first
        , "If that isn't a fault in the project, then builds with settings like"
        , "those above may fail now and then as well."
        ]

timed :: Config -> [Run] -> IO ()
timed config results =
  putStrLn . unwords $
    (configLabel config ++ ":") : [show1 (runSeconds r) ++ " s" | r <- results]

show1 :: Double -> String
show1 x = show (fromIntegral (round (10 * x) :: Int) / 10 :: Double)

-- | Try larger areas. Once one has beaten the build as configured, stop
-- when two in a row fail to beat the fastest so far by more than the
-- noise allows. Before that, go on: small areas can be slower and large
-- ones faster.
climb :: Setup -> Int -> Row -> [Int] -> IO [Row]
climb setup runs base = go base False (0 :: Int)
  where
    go _ _ _ [] = pure []
    go best gained misses (megabytes : sizes) = do
      r <- row setup runs (rowConfig base){configArea = Megabytes megabytes}
      let better = beats (noise [base]) r best
          misses' = if better then 0 else misses + 1
          best' = if seconds r < seconds best then r else best
      if (gained || better) && misses' >= 2
        then pure [r]
        else (r :) <$> go best' (gained || better) misses' sizes

-- | Look for the fastest way to run the build, one setting at a time.
-- The settings turned out nearly independent of each other when measured,
-- so this takes about ten builds where trying every combination would
-- take dozens.
--
-- 1. How GHC compiles in parallel: by cabal's semaphore, or with threads
--    of its own. Both with a 64 MB area, since the area changes which wins.
--    The semaphore shares its jobs among every GHC, where eight jobs of
--    GHCs with eight threads each can run up to 64, so the semaphore is
--    also tried with as many jobs as the machine has cores.
-- 2. The area, for the winner: half and double, and further out in
--    whichever direction is still gaining.
-- 3. The jobs: as many as the machine has cores, if that is more than
--    the winner had, and half as many on a machine of eight cores or
--    fewer. Then jobs and threads that differ: half the jobs with twice
--    the threads, and twice the jobs with the same threads.
-- 4. Another linker, if one is installed, with the best so far, and if
--    that gains, with the settings that hold less memory too.
-- 5. If everything so far holds more memory than allowed, smaller areas
--    and then fewer jobs until something fits.
--
-- With a fit, steps 1 and 3 give way to builds spread over the jobs and
-- the threads, a surface fitted to them, and the builds it expects to be
-- fastest: see 'guided'.
explore :: Method -> Setup -> Int -> Maybe Integer -> Row -> IO [Row]
explore method setup runs budget base = do
  cores <- usableCores
  let first = max 1 $ min 8 cores
      try = attempt setup runs
      deviation = noise [base]
      at parallel = Config Build parallel (Megabytes 64) Source UsualLinker
      -- Too small a machine has no seven different builds to fit to.
      fitted = method == Fit && length (design cores) >= 7
  when (method == Fit && not fitted) $
    putStrLn "Too few cores to fit a surface to, so searching a step at a time."
  -- Step 1. With a fit, the semaphore is tried once, with every core.
  spread <-
    if fitted
      then guided try cores . catMaybes =<< traverse (try . at . uncurry split) (design cores)
      else maybeToList <$> try (at $ Threads first)
  semaphore <- if fitted then pure Nothing else try . at $ Semaphore first
  shared <-
    if cores > first || fitted
      then try . at $ Semaphore cores
      else pure Nothing
  let threads = case spread of
        [] -> Nothing
        rows -> Just $ minimumOn seconds rows
      begun = spread ++ catMaybes [semaphore, shared]
  case pick deviation threads $ pick deviation semaphore shared of
    Nothing -> pure []
    Just start -> do
      let (mode, jobs) = case configParallel $ rowConfig start of
            Semaphore n -> (Semaphore, n)
            Threads n -> (Threads, n)
            Split j t -> (Threads, max j t)
            AsGiven -> (Threads, first)
          with megabytes = (rowConfig start){configArea = Megabytes megabytes}
      -- Step 2.
      half <- try $ with 32
      double <- try $ with 128
      let near = start : catMaybes [half, double]
          fastest = minimumOn seconds near
          gaining r = not $ beats deviation fastest r
          leading r = all (beats deviation r) [o | o <- near, rowConfig o /= rowConfig r]
      quarter <- if maybe False gaining half then try $ with 16 else pure Nothing
      fourfold <- if maybe False leading double then try $ with 256 else pure Nothing
      let areas = near ++ catMaybes [quarter, fourfold]
          settled = choose budget base areas
          fitting = any (fits budget) areas
          -- Step 3 is for a search by steps, and not when nothing so far
          -- fits, when more jobs won't either.
          stepping = not fitted && fitting && rowConfig settled /= rowConfig base
          also parallel = Config Build parallel (rowArea settled) Source UsualLinker
      more <-
        if stepping && cores > jobs
          then try . also $ mode cores
          else pure Nothing
      -- On a small machine, half the cores too: the count can be of
      -- hyperthreads, or of cores shared with other virtual machines.
      let halved = cores `div` 2
      fewer <-
        if stepping && cores <= 8 && halved >= 1 && halved /= jobs
          then try . also $ mode halved
          else pure Nothing
      -- Jobs and threads that differ: fewer packages at once with more
      -- threads each, and the reverse. Measured, a project's own packages
      -- wanted the first and a build from an empty store the second.
      let twice = min cores $ 2 * jobs
          crosses =
            [ c
            | stepping
            , Threads _ <- [configParallel $ rowConfig start]
            , c <- nub [also $ split (max 1 $ jobs `div` 2) twice, also $ split twice jobs]
            , c `notElem` map rowConfig (begun ++ areas ++ catMaybes [more, fewer])
            ]
      crossed <- catMaybes <$> traverse try crosses
      let sofar = begun ++ drop 1 areas ++ catMaybes [more, fewer] ++ crossed
          leader = choose budget base sofar
      -- Step 4: the first other linker there is, the fastest known first.
      found <- linkers
      linked <- case found of
        other : _ | rowConfig leader /= rowConfig base -> try (rowConfig leader){configLinker = other}
        _ -> pure Nothing
      -- The linker has nothing to do with memory, so where it gained, try
      -- it with the settings that hold less as well. Otherwise the one
      -- row it was tried with leaves those behind.
      lightly <- case (found, linked, lighter budget base sofar) of
        (other : _, Just with', Just light)
          | beats deviation with' leader -> try (rowConfig light){configLinker = other}
        _ -> pure Nothing
      let tried = sofar ++ catMaybes [linked, lightly]
      -- Step 5, from whichever held the least.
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
    -- The faster, or if neither is by more than the noise allows, the one that
    -- held less memory.
    pick deviation (Just a) (Just b)
      | beats deviation a b = Just a
      | beats deviation b a = Just b
      | fromMaybe 0 (peak a) <= fromMaybe 0 (peak b) = Just a
      | otherwise = Just b
    pick _ a b = listToMaybe $ catMaybes [a, b]
    minimumOn f = foldr1 $ \a b -> if f a <= f b then a else b

-- | Go on from builds spread over jobs and threads: fit a surface to
-- them, build where it expects the fastest if that is expected to beat
-- the fastest so far by 2%, fit again, and so on for four builds at most.
guided :: (Config -> IO (Maybe Row)) -> Int -> [Row] -> IO [Row]
guided try cores = go (4 :: Int)
  where
    go 0 rows = pure rows
    go n rows = case next 0.02 cores [(p, seconds r) | r <- rows, Just p <- [numbers r]] of
      Nothing -> pure rows
      Just (jobs, threads) -> do
        let config = Config Build (split jobs threads) (Megabytes 64) Source UsualLinker
        putStrLn $ "The fit expects this to be faster: " ++ configLabel config
        built <- try config
        maybe (pure rows) (\r -> go (n - 1) $ rows ++ [r]) built
    numbers r = case configParallel $ rowConfig r of
      Threads n -> Just (n, n)
      Split j t -> Just (j, t)
      _ -> Nothing

-- | Look for the fastest rebuild after an edit to one module: threads
-- for GHC and a 64 MB area, then each other linker installed with
-- whichever of those was chosen. A rebuild takes seconds, so every linker
-- is tried.
exploreRebuild :: Setup -> Int -> Maybe Integer -> Row -> IO [Row]
exploreRebuild setup runs budget base = do
  cores <- usableCores
  let try = attempt setup runs
      given = rowConfig base
  threads <- try given{configParallel = Threads . max 1 $ min 8 cores, configArea = Megabytes 64}
  let leader = rowConfig . choose budget base $ catMaybes [threads]
  found <- linkers
  linked <- traverse (\other -> try leader{configLinker = other}) found
  pure . catMaybes $ threads : linked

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
  cores <- usableCores
  let first = max 1 $ min usual cores
      try = attempt setup runs
      deviation = noise [base]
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
          fastest = foldr1 (\a b -> if seconds a <= seconds b then a else b) near
          gaining r = not $ beats deviation fastest r
          leading r = all (beats deviation r) [o | o <- near, rowConfig o /= rowConfig r]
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
shrink try budget done config@(Config _ parallel area _ _) = go $ filter (`notElem` done) candidates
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
      Split j t -> (Threads, max j t)
      AsGiven -> (Threads, 1)
    fewerJobs = takeWhile (>= 2) . drop 1 . iterate (`div` 2) $ jobs
