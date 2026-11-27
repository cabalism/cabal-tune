-- | Clean builds of a project, with GHC's runtime statistics collected.
module Tune.Build
  ( Setup (..)
  , Area (..)
  , Run (..)
  , areaLabel
  , areaFlag
  , findCompiler
  , prepare
  , measure
  ) where

import Control.Monad (unless, when)
import Data.Char (isSpace)
import Data.List (isInfixOf, isPrefixOf, stripPrefix)
import Data.Maybe (listToMaybe, mapMaybe)
import GHC.Clock (getMonotonicTime)
import System.Directory
  ( createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , findExecutable
  , getPermissions
  , removeDirectoryRecursive
  , setOwnerExecutable
  , setPermissions
  )
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO (IOMode (WriteMode), withFile)
import System.Process
  ( CreateProcess (env, std_err, std_out)
  , StdStream (UseHandle)
  , proc
  , readProcessWithExitCode
  , waitForProcess
  , withCreateProcess
  )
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

data Run = Run
  { runSeconds :: Double
  -- ^ How long @cabal build@ took.
  , runStats :: Stats
  }
  deriving (Show)

-- | Ask cabal which compiler the project builds with.
findCompiler :: FilePath -> Maybe FilePath -> IO (Either String FilePath)
findCompiler cabal given = do
  (code, out, err) <-
    readProcessWithExitCode
      cabal
      (["path", "--compiler-info", "-v0"] ++ maybe [] (\g -> ["-w", g]) given)
      ""
  let path =
        listToMaybe
          . mapMaybe (fmap (dropWhile isSpace) . stripPrefix "compiler-path:")
          . lines
          $ out
  case (code, path) of
    (ExitSuccess, Just p) ->
      maybe (Left $ "can't find the compiler " ++ p) Right <$> resolve p
    _ ->
      pure . Left . unlines $
        [ "can't ask cabal for the compiler (cabal path --compiler-info):"
        , err
        ]
  where
    resolve p
      | '/' `elem` p = (\there -> if there then Just p else Nothing) <$> doesFileExist p
      | otherwise = findExecutable p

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

-- | One clean build with the given allocation area.
measure :: Setup -> Area -> IO (Either String Run)
measure setup area = do
  clean setup
  createDirectoryIfMissing True $ statsDir setup
  (planned, out, err) <- cabalBuild setup ["--dry-run", "-v0"]
  if planned /= ExitSuccess
    then pure . Left $ out ++ err
    else do
      base <- getEnvironment
      let vars =
            [ ("CABAL_TUNE_RTS", areaFlag area)
            , ("CABAL_TUNE_STATS", statsDir setup)
            ]
          build =
            (proc (setupCabal setup) (buildArgs setup ["-v0"]))
              { env = Just $ vars ++ filter ((`notElem` map fst vars) . fst) base
              }
          logFile = setupWork setup </> "build.log"
      start <- getMonotonicTime
      code <- withFile logFile WriteMode $ \h ->
        withCreateProcess
          build{std_out = UseHandle h, std_err = UseHandle h}
          (\_ _ _ p -> waitForProcess p)
      end <- getMonotonicTime
      if code /= ExitSuccess
        then
          Left . ("the build failed:\n" ++) . unlines . lastN 20 . lines
            <$> readFile logFile
        else Right . Run (end - start) <$> readStatsDir (statsDir setup)

lastN :: Int -> [a] -> [a]
lastN n xs = drop (length xs - n) xs

binDir, buildDir, statsDir, wrapper :: Setup -> FilePath
binDir setup = setupWork setup </> "bin"
buildDir setup = setupWork setup </> "build"
statsDir setup = setupWork setup </> "stats"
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
clean setup = mapM_ remove [buildDir setup, statsDir setup]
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
-- processes, and GHC's own option names one fixed file.
ghcScript :: FilePath -> String
ghcScript ghc =
  unlines
    [ "#!/bin/sh"
    , "# Written by cabal-tune."
    , "if [ -n \"$CABAL_TUNE_STATS\" ]; then"
    , "  exec " ++ quote ghc ++ " \"$@\" +RTS $CABAL_TUNE_RTS \\"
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
