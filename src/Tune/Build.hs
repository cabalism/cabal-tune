-- | Clean builds of a project, with GHC's runtime statistics collected.
module Tune.Build
  ( Setup (..)
  , Area (..)
  , Scenario (..)
  , Code (..)
  , Parallel (..)
  , Config (..)
  , configLabel
  , withoutJobs
  , Run (..)
  , GhcJobs (..)
  , areaLabel
  , areaFlag
  , findCompiler
  , findHaddock
  , prepare
  , measure

    -- * Parts, for testing
  , compilerId
  , semaphoreRefused
  , ghcScript
  , haddockScript
  ) where

import Control.Exception (onException)
import Control.Monad (unless, when)
import Data.Char (isDigit, isSpace)
import Data.List (isInfixOf, isPrefixOf, stripPrefix, tails)
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Traversable (for)
import GHC.Clock (getMonotonicTime)
import System.Directory
  ( createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , findExecutable
  , getPermissions
  , listDirectory
  , removeDirectoryRecursive
  , removeFile
  , setOwnerExecutable
  , setPermissions
  )
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, takeExtension, takeFileName, (</>))
import System.IO (IOMode (ReadMode, WriteMode), readFile', withFile)
import System.Process
  ( CreateProcess (create_group, env, std_err, std_in, std_out)
  , StdStream (Inherit, UseHandle)
  , getPid
  , interruptProcessGroupOf
  , proc
  , readProcessWithExitCode
  , waitForProcess
  , withCreateProcess
  )
import Tune.Memory (pageSize, withPeak)
import Tune.Stats (Stats, readStatsDir)

data Setup = Setup
  { setupCabal :: FilePath
  , setupGhc :: FilePath
  -- ^ The project's compiler.
  , setupHaddock :: Maybe FilePath
  -- ^ The haddock that goes with the compiler, when documenting.
  , setupWork :: FilePath
  -- ^ A directory of our own for the wrapper, the builds and the statistics.
  , setupArgs :: [String]
  -- ^ Passed to @cabal build@: targets and any of its options.
  }

-- | The size of GHC's allocation area.
data Area
  = -- | Whatever the project and the user's configuration already give.
    AsConfigured
  | Megabytes Int
  deriving (Eq, Show)

areaLabel :: Area -> String
areaLabel = \case
  AsConfigured -> "as configured"
  Megabytes n -> "-A" ++ show n ++ "m"

areaFlag :: Area -> String
areaFlag = \case
  AsConfigured -> ""
  Megabytes n -> "-A" ++ show n ++ "m"

-- | What is run and timed.
data Scenario
  = -- | @cabal build@, from clean.
    Build
  | -- | @cabal haddock@, with everything it needs already built.
    Haddock
  | -- | @cabal repl@ until its first prompt, with the target's own modules
    -- loaded from source and everything it depends on already built.
    Repl
  deriving (Eq, Show)

-- | How the repl loads the modules of its targets. The others don't have
-- the choice, and are always 'Source'.
data Code
  = -- | From source, into the interpreter, every time it starts.
    Source
  | -- | Compiled to object code, by GHCi's @-fobject-code@, with none
    -- there yet: the first start of a repl kept that way.
    ObjectsFirst
  | -- | The same with the object code there already: a later start.
    ObjectsLater
  deriving (Eq, Show)

-- | How a build is run in parallel.
data Parallel
  = -- | As the arguments for cabal and the project say.
    AsGiven
  | -- | So many jobs, shared between cabal and every GHC by a semaphore.
    Semaphore Int
  | -- | So many packages at once, and as many threads in each GHC. For
    -- haddock and the repl, so many threads in haddock or GHCi, with
    -- cabal's jobs left as given.
    Threads Int
  deriving (Eq, Show)

-- | What a build is run with.
data Config = Config
  { configScenario :: Scenario
  , configParallel :: Parallel
  , configArea :: Area
  , configCode :: Code
  }
  deriving (Eq, Show)

configLabel :: Config -> String
configLabel (Config scenario parallel area code) = case (scenario, parallel) of
  (Build, AsGiven) -> areaLabel area
  (Haddock, AsGiven) -> case area of
    AsConfigured -> areaLabel area
    Megabytes _ -> "haddock " ++ areaFlag area
  (Build, Semaphore n) -> "-j" ++ show n ++ " --semaphore" ++ with
  (Build, Threads n) -> "-j" ++ show n ++ ", GHC -j" ++ show n ++ with
  (Haddock, Semaphore n) -> "haddock -j" ++ show n ++ with
  (Haddock, Threads n) -> "haddock -j" ++ show n ++ with
  (Repl, AsGiven) -> case (area, code) of
    (AsConfigured, Source) -> areaLabel area
    (AsConfigured, _) -> repl
    (Megabytes _, _) -> repl ++ " " ++ areaFlag area
  (Repl, Semaphore n) -> repl ++ " -j" ++ show n ++ with
  (Repl, Threads n) -> repl ++ " -j" ++ show n ++ with
  where
    repl = case code of
      Source -> "repl"
      ObjectsFirst -> "objects, first"
      ObjectsLater -> "objects, later"
    with = case area of
      AsConfigured -> ""
      Megabytes _ -> ", " ++ areaFlag area

-- | Take out of cabal's arguments what says how to build in parallel:
-- the jobs, the semaphore, and @-j@ among options for GHC.
withoutJobs :: [String] -> [String]
withoutJobs = \case
  [] -> []
  "--ghc-options" : value : rest -> ghcOptions value ++ withoutJobs rest
  arg : rest
    | arg `elem` ["--jobs", "--semaphore", "--no-semaphore"] -> withoutJobs rest
    | isJobs arg -> withoutJobs rest
    | "--jobs=" `isPrefixOf` arg -> withoutJobs rest
    | Just value <- stripPrefix "--ghc-options=" arg ->
        ghcOptions value ++ withoutJobs rest
    | otherwise -> arg : withoutJobs rest
  where
    isJobs arg = maybe False (all isDigit) $ stripPrefix "-j" arg
    ghcOptions value = case filter (not . isJobs) (words value) of
      [] -> []
      kept -> ["--ghc-options=" ++ unwords kept]

data Run = Run
  { runSeconds :: Double
  -- ^ How long @cabal build@ took.
  , runStats :: Stats
  , runPeak :: Maybe Integer
  -- ^ The most memory the whole build held at once, where we can tell.
  , runJobs :: [GhcJobs]
  -- ^ How each GHC that compiled modules was told to go about it.
  , runSemaphoreRefused :: Bool
  -- ^ Whether cabal or GHC said that they speak different versions of the
  -- semaphore protocol, which leaves GHC compiling one module at a time.
  }
  deriving (Show)

-- | What a GHC compiling a component was told about parallel jobs.
data GhcJobs
  = -- | Nothing, so one module at a time.
    OneAtATime
  | -- | To take jobs from cabal's semaphore.
    FromSemaphore
  | -- | To run threads of its own, with @-j@.
    OwnThreads
  | -- | Both, with @-j@ the later, which GHC obeys.
    SemaphoreOverridden
  deriving (Eq, Show)

-- | The project's compiler: the one given, or else the one named in the
-- plan that a dry run of the build writes. Every cabal that has @build@
-- writes that plan, but it gives only the version, so we look for that
-- version where @cabal path@ says the compiler is, if this cabal has the
-- command, and then on the @PATH@.
findCompiler
  :: FilePath
  -- ^ cabal
  -> FilePath
  -- ^ our work directory
  -> [String]
  -- ^ arguments for @cabal build@
  -> Maybe FilePath
  -> IO (Either String FilePath)
findCompiler cabal work args = \case
  Just given ->
    maybe (Left $ "can't find the compiler " ++ given) Right <$> resolve given
  Nothing -> do
    let dir = work </> "build"
        planFile = dir </> "cache" </> "plan.json"
    (code, out, err) <-
      readProcessWithExitCode
        cabal
        (["build", "--dry-run", "-v0", "--builddir=" ++ dir] ++ args)
        ""
    planned <- doesFileExist planFile
    if code /= ExitSuccess || not planned
      then pure . Left $ "can't plan the build:\n" ++ out ++ err
      else do
        plan <- readFile' planFile
        case compilerId plan of
          Just ('g' : 'h' : 'c' : '-' : version) -> do
            hint <- cabalPath
            maybe (Left $ missing version) Right
              <$> firstJustM
                (matching version)
                (maybe id (:) hint ["ghc-" ++ version, "ghc"])
          Just other ->
            pure . Left $ "the project builds with " ++ other ++ ", not GHC"
          Nothing ->
            pure . Left $ "no compiler named in " ++ planFile
  where
    resolve p
      | '/' `elem` p = (\there -> if there then Just p else Nothing) <$> doesFileExist p
      | otherwise = findExecutable p
    -- Where cabal says the compiler is. It doesn't see the arguments for
    -- the build, so this is checked against the plan like the others.
    cabalPath = do
      (code, out, _) <-
        readProcessWithExitCode cabal ["path", "--compiler-info", "-v0"] ""
      pure $
        if code == ExitSuccess
          then
            listToMaybe
              . mapMaybe (fmap (dropWhile isSpace) . stripPrefix "compiler-path:")
              . lines
              $ out
          else Nothing
    matching version name =
      resolve name >>= \case
        Nothing -> pure Nothing
        Just path -> do
          (code, out, _) <- readProcessWithExitCode path ["--numeric-version"] ""
          pure $
            if code == ExitSuccess && filter (not . isSpace) out == version
              then Just path
              else Nothing
    missing version =
      "the project builds with GHC "
        ++ version
        ++ ", but I can't find it: not from cabal path, nor as ghc-"
        ++ version
        ++ " or ghc on the PATH; say where it is with --with-ghc"

-- | The value of the @compiler-id@ field of a @plan.json@.
compilerId :: String -> Maybe String
compilerId =
  fmap (takeWhile (/= '"'))
    . listToMaybe
    . mapMaybe (stripPrefix "\"compiler-id\":\"")
    . tails
    . filter (not . isSpace)

firstJustM :: Monad m => (a -> m (Maybe b)) -> [a] -> m (Maybe b)
firstJustM _ [] = pure Nothing
firstJustM f (x : xs) = f x >>= maybe (firstJustM f xs) (pure . Just)

-- | Write the wrapper scripts, and build anything from outside the project
-- that isn't built yet so that it isn't timed. For haddock, build and
-- document everything once: later runs then document the targets alone.
prepare :: Scenario -> Setup -> IO (Either String ())
prepare scenario setup = do
  createDirectoryIfMissing True $ binDir setup
  pkg <- findGhcPkg $ setupGhc setup
  case pkg of
    Nothing -> pure . Left $ "can't find ghc-pkg beside " ++ setupGhc setup
    Just ghcPkg -> do
      script (wrapper setup) $ ghcScript (setupGhc setup)
      script (binDir setup </> "ghc-pkg") $ plainScript ghcPkg
      mapM_ (script (haddockWrapper setup) . haddockScript) $ setupHaddock setup
      clean setup
      (code, out, err) <- cabalRun Build setup ["--dry-run", "-v1"]
      if code /= ExitSuccess
        then pure . Left $ out ++ err
        else case scenario of
          Build -> do
            when ("requires " `isInfixOf` out) $ do
              putStrLn "Building dependencies first, untimed."
              _ <- cabalRun Build setup ["--only-dependencies", "-v0"]
              pure ()
            pure $ Right ()
          Haddock -> do
            putStrLn "Building and documenting once first, untimed."
            (first, said, failed) <- cabalRun Haddock setup ["-v0"]
            pure $
              if first == ExitSuccess
                then Right ()
                else Left . unlines . lastN 20 . lines $ said ++ failed
          Repl -> do
            putStrLn "Starting the repl once first, untimed."
            (first, said, failed) <- cabalRun Repl setup ["-v0"]
            -- What is compiled now is what the targets depend on. Object
            -- code that appears later is the repl's own.
            writeFile (objectsBefore setup) . unlines =<< objectFiles (buildDir setup)
            pure $
              if first == ExitSuccess
                then Right ()
                else Left . unlines . lastN 20 . lines $ said ++ failed

-- | One clean build, or one run of haddock over what is already built.
measure :: Setup -> Config -> IO (Either String Run)
measure given (Config scenario parallel area code) = do
  let setup = given{setupArgs = parallelArgs}
      parallelArgs = case (scenario, parallel) of
        (Build, Semaphore n) -> withoutJobs (setupArgs given) ++ ["-j" ++ show n, "--semaphore"]
        (Build, Threads n) -> withoutJobs (setupArgs given) ++ ["-j" ++ show n]
        (Repl, _) | code /= Source -> setupArgs given ++ ["--repl-options=-fobject-code"]
        _ -> setupArgs given
      -- Given to GHC last by the script, so that it wins over any other.
      ghcJobs = case (scenario, parallel) of
        (Build, Threads n) -> "-j" ++ show n
        (Repl, Threads n) -> "-j" ++ show n
        (Repl, Semaphore n) -> "-j" ++ show n
        _ -> ""
      -- Given by the script and not as haddock-options, a change to which
      -- has cabal document the project's other packages again.
      haddockJobs = case (scenario, parallel) of
        (Haddock, Threads n) -> "--optghc=-j" ++ show n
        (Haddock, Semaphore n) -> "--optghc=-j" ++ show n
        _ -> ""
      forGhc = if scenario == Haddock then "" else areaFlag area
      forHaddock = if scenario == Haddock then areaFlag area else ""
  case scenario of
    Build -> clean setup
    Haddock -> cleanStats setup
    Repl -> do
      cleanStats setup
      written <- replObjects setup
      case code of
        -- Leave what an earlier start wrote, or start once to write it.
        ObjectsLater -> when (null written) $ do
          _ <- cabalRun Repl setup ["-v0"]
          pure ()
        _ -> mapM_ removeFile written
  createDirectoryIfMissing True $ statsDir setup
  -- Plan first, so that planning isn't timed. The repl is already planned
  -- by its first, untimed start.
  (planned, out, err) <- case scenario of
    Repl -> pure (ExitSuccess, "", "")
    _ -> cabalRun scenario setup ["--dry-run", "-v0"]
  if planned /= ExitSuccess
    then pure . Left $ out ++ err
    else do
      base <- getEnvironment
      let vars =
            [ ("CABAL_TUNE_RTS", forGhc)
            , ("CABAL_TUNE_JOBS", ghcJobs)
            , ("CABAL_TUNE_HADDOCK_RTS", forHaddock)
            , ("CABAL_TUNE_HADDOCK_JOBS", haddockJobs)
            , ("CABAL_TUNE_STATS", statsDir setup)
            ]
          build =
            -- Not @-v0@, which hides cabal's warnings. The output goes
            -- to a file.
            (proc (setupCabal setup) (cabalArgs scenario setup ["-v1"]))
              { env = Just $ vars ++ filter ((`notElem` map fst vars) . fst) base
              , -- A group of its own, to tell its processes from others.
                create_group = True
              }
          logFile = setupWork setup </> "build.log"
      page <- pageSize
      start <- getMonotonicTime
      -- What the repl is told once it is ready.
      let quitFile = setupWork setup </> "quit.ghci"
      writeFile quitFile quit
      (exit, peak) <- withFile logFile WriteMode $ \h -> withFile quitFile ReadMode $ \input ->
        withCreateProcess
          build
            { std_out = UseHandle h
            , std_err = UseHandle h
            , std_in = if scenario == Repl then UseHandle input else Inherit
            }
          ( \_ _ _ p -> do
              -- The group has the number of its first process.
              group <- getPid p
              let wait = waitForProcess p `onException` interruptProcessGroupOf p
              case group of
                Nothing -> (,Nothing) <$> wait
                Just pid -> withPeak page (fromIntegral pid) wait
          )
      end <- getMonotonicTime
      -- Read it all now: the next build writes the same file.
      said <- readFile' logFile
      if exit /= ExitSuccess
        then pure . Left . ("the build failed:\n" ++) . unlines . lastN 20 . lines $ said
        else do
          stats <- readStatsDir $ statsDir setup
          jobs <- readJobs $ jobsFile setup
          pure . Right $ Run (end - start) stats peak jobs (semaphoreRefused said)

-- | What the wrapper wrote of each compiler's arguments.
readJobs :: FilePath -> IO [GhcJobs]
readJobs file = do
  there <- doesFileExist file
  if there then mapMaybe parse . lines <$> readFile' file else pure []
  where
    parse = \case
      "serial" -> Just OneAtATime
      "semaphore" -> Just FromSemaphore
      "threads" -> Just OwnThreads
      "overridden" -> Just SemaphoreOverridden
      _ -> Nothing

-- | Whether a build's output has cabal's warning that the compiler speaks
-- another version of the semaphore protocol, or GHC's that cabal does.
semaphoreRefused :: String -> Bool
semaphoreRefused said =
  any
    (`isInfixOf` said)
    ["Semaphore version mismatch", "protocol version mismatch"]

lastN :: Int -> [a] -> [a]
lastN n xs = drop (length xs - n) xs

binDir, buildDir, statsDir, jobsFile, wrapper, haddockWrapper :: Setup -> FilePath
binDir setup = setupWork setup </> "bin"
buildDir setup = setupWork setup </> "build"
statsDir setup = setupWork setup </> "stats"
jobsFile setup = statsDir setup ++ ".jobs"
wrapper setup = binDir setup </> "ghc"
haddockWrapper setup = binDir setup </> "haddock"

cabalArgs :: Scenario -> Setup -> [String] -> [String]
cabalArgs scenario setup extra =
  command
    ++ ["--builddir=" ++ buildDir setup, "-w", wrapper setup]
    ++ extra
    ++ setupArgs setup
  where
    command = case scenario of
      Build -> ["build"]
      Haddock -> ["haddock", "--with-haddock=" ++ haddockWrapper setup]
      Repl -> ["repl"]

-- | Run cabal and wait. A repl is told to quit as soon as it is ready.
cabalRun :: Scenario -> Setup -> [String] -> IO (ExitCode, String, String)
cabalRun scenario setup extra =
  readProcessWithExitCode
    (setupCabal setup)
    (cabalArgs scenario setup extra)
    (if scenario == Repl then quit else "")

quit :: String
quit = ":quit\n"

-- | The object code the repl has written for its targets: what is in the
-- build directory now that wasn't there after the first start.
replObjects :: Setup -> IO [FilePath]
replObjects setup = do
  listed <- doesFileExist $ objectsBefore setup
  before <- if listed then lines <$> readFile' (objectsBefore setup) else pure []
  filter (`notElem` before) <$> objectFiles (buildDir setup)

objectsBefore :: Setup -> FilePath
objectsBefore setup = setupWork setup </> "objects.before"

-- | The object and interface files under a directory.
objectFiles :: FilePath -> IO [FilePath]
objectFiles dir = do
  there <- doesDirectoryExist dir
  entries <- if there then listDirectory dir else pure []
  fmap concat . for entries $ \entry -> do
    let path = dir </> entry
    isDir <- doesDirectoryExist path
    if
      | isDir -> objectFiles path
      | any (`isPrefixOf` takeExtension entry) [".o", ".hi", ".dyn_o", ".dyn_hi"] -> pure [path]
      | otherwise -> pure []

-- | Remove the last build and its statistics.
clean :: Setup -> IO ()
clean setup = removeDir (buildDir setup) >> cleanStats setup

-- | Remove the statistics of the last build or run.
cleanStats :: Setup -> IO ()
cleanStats setup = do
  removeDir $ statsDir setup
  listed <- doesFileExist $ jobsFile setup
  when listed . removeFile $ jobsFile setup

removeDir :: FilePath -> IO ()
removeDir dir = do
  there <- doesDirectoryExist dir
  when there $ removeDirectoryRecursive dir

-- | The haddock that goes with a compiler: the one given, or else one
-- beside the compiler that says it is for the same version of GHC.
findHaddock :: FilePath -> Maybe FilePath -> IO (Either String FilePath)
findHaddock ghc = \case
  Just given -> do
    found <- if '/' `elem` given then pure (Just given) else findExecutable given
    pure $ maybe (Left $ "can't find the haddock " ++ given) Right found
  Nothing -> do
    version <- numeric ghc ["--numeric-version"]
    found <- firstJustM (matching version) candidates
    pure $ maybe (Left missing) Right found
  where
    dir = takeDirectory ghc
    suffix = fromMaybe "" . stripPrefix "ghc" . takeFileName $ ghc
    candidates =
      [ dir </> "haddock" ++ suffix
      , dir </> "haddock-ghc" ++ suffix
      , dir </> "haddock"
      ]
    numeric program args = do
      there <- doesFileExist program
      if there
        then do
          (code, out, _) <- readProcessWithExitCode program args ""
          pure $ if code == ExitSuccess then Just (filter (not . isSpace) out) else Nothing
        else pure Nothing
    matching version program = do
      theirs <- numeric program ["--ghc-version"]
      pure $ if isJust version && theirs == version then Just program else Nothing
    missing =
      "can't find a haddock for this compiler beside "
        ++ ghc
        ++ "; say where it is with --with-haddock"

-- | The @ghc-pkg@ that goes with a compiler: beside it, with the same
-- suffix, which is where cabal looks.
findGhcPkg :: FilePath -> IO (Maybe FilePath)
findGhcPkg ghc = firstThat doesFileExist candidates
  where
    dir = takeDirectory ghc
    suffix = maybe "" id . stripPrefix "ghc" . takeFileName $ ghc
    candidates = [dir </> "ghc-pkg" ++ suffix, dir </> "ghc-pkg"]
    firstThat _ [] = pure Nothing
    firstThat test (x : xs) = do
      ok <- test x
      if ok then pure (Just x) else firstThat test xs

script :: FilePath -> String -> IO ()
script file text = do
  writeFile file text
  perms <- getPermissions file
  unless ("#!" `isPrefixOf` text) $ fail "script without an interpreter line"
  setPermissions file $ setOwnerExecutable True perms

-- | Runs the compiler with the allocation area under test, and has it
-- write its statistics to a file of its own. A build runs many compiler
-- processes, and GHC's own option names one fixed file. Also notes what
-- each compiler that makes a component is told about parallel jobs, from
-- its arguments and any response files, where the later of @-j@ and
-- @-jsem@ is the one GHC obeys. When the search asks for threads, it gives
-- such a compiler, or one started for the repl, @-j@ last of all.
ghcScript :: FilePath -> String
ghcScript ghc =
  unlines
    [ "#!/bin/sh"
    , "# Written by cabal-tune."
    , "if [ -n \"$CABAL_TUNE_STATS\" ]; then"
    , "  jobs=serial"
    , "  make="
    , "  interactive="
    , "  look() {"
    , "    case \"$1\" in"
    , "      --make) make=yes ;;"
    , "      --interactive) interactive=yes ;;"
    , "      -jsem*) jobs=semaphore ;;"
    , "      -j | -j[0-9]*)"
    , "        case $jobs in"
    , "          semaphore | overridden) jobs=overridden ;;"
    , "          *) jobs=threads ;;"
    , "        esac ;;"
    , "    esac"
    , "  }"
    , "  for a in \"$@\"; do"
    , "    case \"$a\" in"
    , "      @*) while IFS= read -r line; do look \"$line\"; done < \"${a#@}\" ;;"
    , "      *) look \"$a\" ;;"
    , "    esac"
    , "  done"
    , "  ours="
    , "  if [ -n \"$make\" ]; then"
    , "    ours=$CABAL_TUNE_JOBS"
    , "    if [ -n \"$ours\" ]; then jobs=threads; fi"
    , "    echo $jobs >> \"$CABAL_TUNE_STATS.jobs\""
    , "  fi"
    , "  if [ -n \"$interactive\" ]; then ours=$CABAL_TUNE_JOBS; fi"
    , "  exec " ++ quote ghc ++ " \"$@\" $ours +RTS $CABAL_TUNE_RTS \\"
    , "    \"-t$(mktemp \"$CABAL_TUNE_STATS/XXXXXXXX\")\" --machine-readable -RTS"
    , "else"
    , "  exec " ++ quote ghc ++ " \"$@\""
    , "fi"
    ]

-- | Runs haddock with the settings under test, when it is given a file
-- of arguments, which is how cabal has it write documentation, and has it
-- write its statistics as the compiler does.
haddockScript :: FilePath -> String
haddockScript haddock =
  unlines
    [ "#!/bin/sh"
    , "# Written by cabal-tune."
    , "if [ -n \"$CABAL_TUNE_STATS\" ]; then"
    , "  ours="
    , "  for a in \"$@\"; do"
    , "    case \"$a\" in @*) ours=$CABAL_TUNE_HADDOCK_JOBS ;; esac"
    , "  done"
    , "  exec " ++ quote haddock ++ " \"$@\" $ours +RTS $CABAL_TUNE_HADDOCK_RTS \\"
    , "    \"-t$(mktemp \"$CABAL_TUNE_STATS/XXXXXXXX\")\" --machine-readable -RTS"
    , "else"
    , "  exec " ++ quote haddock ++ " \"$@\""
    , "fi"
    ]

plainScript :: FilePath -> String
plainScript program =
  unlines
    [ "#!/bin/sh"
    , "# Written by cabal-tune."
    , "exec " ++ quote program ++ " \"$@\""
    ]

quote :: String -> String
quote s = "'" ++ concatMap (\c -> if c == '\'' then "'\\''" else [c]) s ++ "'"
