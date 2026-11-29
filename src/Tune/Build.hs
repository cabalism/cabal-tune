-- | Clean builds of a project, with GHC's runtime statistics collected.
module Tune.Build
  ( Setup (..)
  , Area (..)
  , Parallel (..)
  , Config (..)
  , configLabel
  , withoutJobs
  , Run (..)
  , GhcJobs (..)
  , areaLabel
  , areaFlag
  , findCompiler
  , prepare
  , measure
  ) where

import Control.Exception (onException)
import Control.Monad (unless, when)
import Data.Char (isDigit, isSpace)
import Data.List (isInfixOf, isPrefixOf, stripPrefix, tails)
import Data.Maybe (listToMaybe, mapMaybe)
import GHC.Clock (getMonotonicTime)
import System.Directory
  ( createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , findExecutable
  , getPermissions
  , removeDirectoryRecursive
  , removeFile
  , setOwnerExecutable
  , setPermissions
  )
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO (IOMode (WriteMode), readFile', withFile)
import System.Process
  ( CreateProcess (create_group, env, std_err, std_out)
  , StdStream (UseHandle)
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

-- | How a build is run in parallel.
data Parallel
  = -- | As the arguments for cabal and the project say.
    AsGiven
  | -- | So many jobs, shared between cabal and every GHC by a semaphore.
    Semaphore Int
  | -- | So many packages at once, and as many threads in each GHC.
    Threads Int
  deriving (Eq, Show)

-- | What a build is run with.
data Config = Config
  { configParallel :: Parallel
  , configArea :: Area
  }
  deriving (Eq, Show)

configLabel :: Config -> String
configLabel (Config parallel area) = case (parallel, area) of
  (AsGiven, _) -> areaLabel area
  (Semaphore n, _) -> "-j" ++ show n ++ " --semaphore" ++ with
  (Threads n, _) -> "-j" ++ show n ++ ", GHC -j" ++ show n ++ with
  where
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
-- that isn't built yet so that it isn't timed.
prepare :: Setup -> IO (Either String ())
prepare setup = do
  createDirectoryIfMissing True $ binDir setup
  pkg <- findGhcPkg $ setupGhc setup
  case pkg of
    Nothing -> pure . Left $ "can't find ghc-pkg beside " ++ setupGhc setup
    Just ghcPkg -> do
      script (wrapper setup) $ ghcScript (setupGhc setup)
      script (binDir setup </> "ghc-pkg") $ plainScript ghcPkg
      clean setup
      (code, out, err) <- cabalBuild setup ["--dry-run", "-v1"]
      if code /= ExitSuccess
        then pure . Left $ out ++ err
        else do
          when ("requires " `isInfixOf` out) $ do
            putStrLn "Building dependencies first, untimed."
            _ <- cabalBuild setup ["--only-dependencies", "-v0"]
            pure ()
          pure $ Right ()

-- | One clean build.
measure :: Setup -> Config -> IO (Either String Run)
measure given (Config parallel area) = do
  let setup = given{setupArgs = parallelArgs}
      parallelArgs = case parallel of
        AsGiven -> setupArgs given
        Semaphore n -> withoutJobs (setupArgs given) ++ ["-j" ++ show n, "--semaphore"]
        Threads n -> withoutJobs (setupArgs given) ++ ["-j" ++ show n]
      -- Given to GHC last by the script, so that it wins over any other.
      ghcJobs = case parallel of
        Threads n -> "-j" ++ show n
        _ -> ""
  clean setup
  createDirectoryIfMissing True $ statsDir setup
  (planned, out, err) <- cabalBuild setup ["--dry-run", "-v0"]
  if planned /= ExitSuccess
    then pure . Left $ out ++ err
    else do
      base <- getEnvironment
      let vars =
            [ ("CABAL_TUNE_RTS", areaFlag area)
            , ("CABAL_TUNE_JOBS", ghcJobs)
            , ("CABAL_TUNE_STATS", statsDir setup)
            ]
          build =
            -- Not @-v0@, which hides cabal's warnings. The output goes
            -- to a file.
            (proc (setupCabal setup) (buildArgs setup ["-v1"]))
              { env = Just $ vars ++ filter ((`notElem` map fst vars) . fst) base
              , -- A group of its own, to tell its processes from others.
                create_group = True
              }
          logFile = setupWork setup </> "build.log"
      page <- pageSize
      start <- getMonotonicTime
      (code, peak) <- withFile logFile WriteMode $ \h ->
        withCreateProcess
          build{std_out = UseHandle h, std_err = UseHandle h}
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
      if code /= ExitSuccess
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

binDir, buildDir, statsDir, jobsFile, wrapper :: Setup -> FilePath
binDir setup = setupWork setup </> "bin"
buildDir setup = setupWork setup </> "build"
statsDir setup = setupWork setup </> "stats"
jobsFile setup = statsDir setup ++ ".jobs"
wrapper setup = binDir setup </> "ghc"

buildArgs :: Setup -> [String] -> [String]
buildArgs setup extra =
  ["build", "--builddir=" ++ buildDir setup, "-w", wrapper setup]
    ++ extra
    ++ setupArgs setup

cabalBuild :: Setup -> [String] -> IO (ExitCode, String, String)
cabalBuild setup extra =
  readProcessWithExitCode (setupCabal setup) (buildArgs setup extra) ""

-- | Remove the last build and its statistics.
clean :: Setup -> IO ()
clean setup = do
  mapM_ remove [buildDir setup, statsDir setup]
  listed <- doesFileExist $ jobsFile setup
  when listed . removeFile $ jobsFile setup
  where
    remove dir = do
      there <- doesDirectoryExist dir
      when there $ removeDirectoryRecursive dir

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
-- such a compiler @-j@ last of all.
ghcScript :: FilePath -> String
ghcScript ghc =
  unlines
    [ "#!/bin/sh"
    , "# Written by cabal-tune."
    , "if [ -n \"$CABAL_TUNE_STATS\" ]; then"
    , "  jobs=serial"
    , "  make="
    , "  look() {"
    , "    case \"$1\" in"
    , "      --make) make=yes ;;"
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
    , "  exec " ++ quote ghc ++ " \"$@\" $ours +RTS $CABAL_TUNE_RTS \\"
    , "    \"-t$(mktemp \"$CABAL_TUNE_STATS/XXXXXXXX\")\" --machine-readable -RTS"
    , "else"
    , "  exec " ++ quote ghc ++ " \"$@\""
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
