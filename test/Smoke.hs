{-# LANGUAGE MultiWayIf #-}

-- | Runs the tool on two small projects, one of a single package and one
-- of several. These need cabal and GHC on the @PATH@, and take about four
-- minutes.
--
-- They are here for faults that only show when builds are really run.
-- Two got past testing by hand: a search that failed on its second build,
-- and a tool built without the threaded runtime, which saw one core and
-- couldn't sample memory.
module Main (main) where

import Control.Monad (when)
import Data.List (intercalate, isInfixOf, isPrefixOf, isSuffixOf)
import System.Directory
  ( createDirectory
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  )
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process
  ( CreateProcess (cwd)
  , proc
  , readCreateProcessWithExitCode
  , readProcess
  )
import Test.Tasty (TestTree, defaultMain, localOption, testGroup)
import Tune.Cores (usableCores)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))
import Test.Tasty.Runners (NumThreads (..))

main :: IO ()
main =
  -- One at a time: each runs cabal, and their timings would disturb each
  -- other's.
  defaultMain . localOption (NumThreads 1) . testGroup "cabal-tune on small projects" $
    [ diagnosis
    , search
    , searchFit
    , searchArea
    , emptyStore
    , emptyStoreElsewhere
    , haddock
    , repl
    , rebuild
    , rebuildSearch
    , semaphore
    , severalDiagnosis
    , severalSearch
    , severalHaddock
    , severalRepl
    ]

diagnosis :: TestTree
diagnosis = testCase "a diagnosis of the build" . withProject $ \dir -> do
  out <- tune dir ["-j2"]
  out `has` "The build took"
  out `has` "collecting garbage"
  -- Two jobs and nothing else leaves GHC compiling one module at a time.
  out `has` "Note: GHC compiled one module at a time."

-- The searches build once with each setting. Builds this short would
-- have three each, which tells whether an answer is steady and not
-- whether a search runs. The search of the area keeps the three.
search :: TestTree
search = testCase "a search of the whole configuration" . withProject $ \dir -> do
  out <- tune dir ["--search", "--runs", "1", "-j2"]
  cores <- usableCores
  -- The build as configured is timed first and last, with the rest
  -- between, so every build after the first has worked.
  baselines out
  -- The first setting tried has eight jobs, or as many as there are cores.
  let first = min 8 cores
  out `has` ("-j" ++ show first ++ ", GHC -j" ++ show first ++ ", -A64m:")
  -- With eight cores or fewer, half of them are tried too.
  when (cores > 3) $
    assertBool ("no setting should have one job on " ++ show cores ++ " cores:\n" ++ out)
      . not
      $ "-j1," `isInfixOf` out
  -- The table, and under it one answer or the other.
  out `has` "most at once"
  assertBool ("neither a recommendation nor a refusal:\n" ++ out) $
    any (`isInfixOf` out) ["\nUse ", "\nNothing tried was faster"]
  -- On Linux the memory held at once is measured for every row.
  proc' <- doesDirectoryExist "/proc/self"
  when proc' $ case filter ("as configured " `isPrefixOf`) (lines out) of
    row : _ ->
      assertBool ("no memory figure in: " ++ row) $
        any (`isSuffixOf` row) [" MB", " GB"]
    [] -> assertFailure $ "no row for the build as configured:\n" ++ out

-- | A search times the build as configured twice, and once more for each
-- time it finds the fastest setting too close to it to call.
baselines :: String -> IO ()
baselines out = count "as configured:" @?= 2 + count "Too close to the build as configured"
  where
    count prefix = length . filter (prefix `isPrefixOf`) $ lines out

searchFit :: TestTree
searchFit = testCase "a search by a fitted surface" . withProject $ \dir -> do
  out <- tune dir ["--search-fit", "--runs", "1", "-j2"]
  cores <- usableCores
  if cores >= 4
    then do
      -- Jobs and threads that differ are among the builds fitted to.
      out `has` ("-j" ++ show (cores `div` 4) ++ ", GHC -j" ++ show cores ++ ", -A64m:")
      out `has` ("-j" ++ show cores ++ " --semaphore, -A64m:")
    else out `has` "Too few cores to fit a surface to"
  assertBool ("neither a recommendation nor a refusal:\n" ++ out) $
    any (`isInfixOf` out) ["\nUse ", "\nNothing tried was faster"]

searchArea :: TestTree
searchArea = testCase "a search of the area, written to a file" . withProject $ \dir -> do
  out <- tune dir ["--search-area", "--sizes", "16,64", "--write", "-j2", "--ghc-options=-j2"]
  -- Both areas were timed.
  out `has` "\n-A16m: "
  out `has` "\n-A64m: "
  -- On a build this small either answer can come out. If settings were
  -- written, the file is one of ours and names the part.
  written <- doesFileExist $ dir </> "cabal.tune.config"
  if written
    then do
      out `has` "Wrote cabal.tune.config."
      file <- readFile $ dir </> "cabal.tune.config"
      file `has` "-- Written by cabal-tune."
      file `has` "-- cabal-tune: build"
      file `has` "ghc-options: +RTS -A"
    else out `has` "Nothing tried was faster"

emptyStore :: TestTree
emptyStore = testCase "a search from an empty store" . withProject $ \dir -> do
  out <- tune dir ["--empty-store", "--search", "--runs", "1", "-j2"]
  out `has` "Building from an empty store each time"
  baselines out
  out `has` "most at once"
  -- The settings reach what the project depends on, and come with the
  -- warning against keeping them beside the others.
  when ("\nUse " `isInfixOf` out) $ do
    out `has` "package *"
    out `has` "WARNING"
  -- The store is the tool's own, in its work directory.
  assertBool "the tool's store" =<< doesDirectoryExist (dir </> "dist-newstyle" </> "tune" </> "store")

emptyStoreElsewhere :: TestTree
emptyStoreElsewhere = testCase "an empty store is for the build alone" . withProject $ \dir -> do
  err <- tuneFails dir ["--empty-store", "--rebuild"]
  err `has` "--empty-store is for the build"

haddock :: TestTree
haddock = testCase "a diagnosis of haddock" . withProject $ \dir -> do
  out <- tune dir ["--haddock", "-j2"]
  out `has` "Building and documenting once first, untimed."
  out `has` "The haddock run took"

repl :: TestTree
repl = testCase "a diagnosis of the repl, from source and keeping object code" . withProject $ \dir -> do
  out <- tune dir ["--repl", "-j2"]
  out `has` "Starting the repl took"
  out `has` "objects, first:"
  out `has` "objects, later:"
  out `has` "Keeping object code"

rebuild :: TestTree
rebuild = testCase "where the time of a rebuild goes" . withProject $ \dir -> do
  out <- tune dir ["--rebuild", "-j2"]
  out `has` "Rebuilds are after an edit to "
  out `has` "A rebuild after an edit to "
  out `has` "s for cabal and GHC to find what is up to date"
  out `has` "s linking"
  out `has` "s compiling the module"

rebuildSearch :: TestTree
rebuildSearch = testCase "a search of the rebuild" . withProject $ \dir -> do
  out <- tune dir ["--rebuild", "--search", "--runs", "1", "-j2"]
  cores <- usableCores
  let first = min 8 cores
  out `has` ("-j" ++ show first ++ ", GHC -j" ++ show first ++ ", -A64m:")
  assertBool ("neither a recommendation nor a refusal:\n" ++ out) $
    any (`isInfixOf` out) ["\nUse ", "\nNothing tried was faster"]

-- | What the tool says of @--semaphore@ depends on the cabal and the GHC
-- on the @PATH@. Where they speak the same version of the protocol GHC
-- takes its jobs from cabal and there is nothing to say. Where they don't,
-- or GHC is too old to know of it, the build goes on one module at a time
-- and the tool must say so.
semaphore :: TestTree
semaphore = testCase "whether --semaphore had GHC compile in parallel" . withProject $ \dir -> do
  cabal <- version <$> readProcess "cabal" ["--numeric-version"] ""
  ghc <- version <$> readProcess "ghc" ["--numeric-version"] ""
  info <- readProcess "ghc" ["--info"] ""
  -- Before 3.12 cabal has no such option.
  when (cabal >= [3, 12]) $ do
    out <- tune dir ["-j2", "--semaphore"]
    let cabalSecond = cabal >= [3, 18]
        ghcSecond = "Semaphore version" `isInfixOf` info
    if
      | ghc < [9, 8] -> out `has` "Note: GHC compiled one module at a time."
      | cabalSecond == ghcSecond ->
          assertBool ("a note where the two agree:\n" ++ out) . not $ "Note:" `isInfixOf` out
      | otherwise -> out `has` "Note: --semaphore had no effect on this build. This cabal and this GHC"
  where
    version = map (read :: String -> Int) . words . map (\c -> if c == '.' then ' ' else c) . takeWhile (/= '\n')

severalDiagnosis :: TestTree
severalDiagnosis = testCase "several packages: a diagnosis of the build" . withProjects $ \dir -> do
  out <- tune dir ["-j2", "all"]
  out `has` "The build took"
  -- Each package has a compiler of its own, and all of them are counted.
  case [n | l <- lines out, (n, "processes") : _ <- [pairs $ words l]] of
    n : _ -> assertBool ("fewer than three processes:\n" ++ out) $ (read n :: Int) >= 3
    [] -> assertFailure $ "no count of processes:\n" ++ out
  out `has` "Note: GHC compiled one module at a time."
  where
    pairs ws = dropWhile ((/= "processes") . snd) $ zip ws (drop 1 ws)

severalSearch :: TestTree
severalSearch = testCase "several packages: a search of the whole configuration" . withProjects $ \dir -> do
  out <- tune dir ["--search", "--runs", "1", "--write", "-j2", "all"]
  baselines out
  out `has` "--semaphore, -A64m:"
  out `has` "most at once"
  -- The file goes beside the project file, not into a package.
  written <- doesFileExist $ dir </> "cabal.tune.config"
  if written
    then out `has` "Wrote cabal.tune.config."
    else out `has` "Nothing tried was faster"
  inPackage <- doesFileExist $ dir </> "top" </> "cabal.tune.config"
  assertBool "a settings file in a package's directory" $ not inPackage

severalHaddock :: TestTree
severalHaddock = testCase "several packages: a diagnosis of haddock" . withProjects $ \dir -> do
  out <- tune dir ["--haddock", "-j2", "all"]
  out `has` "The haddock run took"

severalRepl :: TestTree
severalRepl = testCase "several packages: a diagnosis of the repl for one of them" . withProjects $ \dir -> do
  out <- tune dir ["--repl", "-j2", "middle"]
  out `has` "Starting the repl took"
  out `has` "objects, later:"

-- | Run the tool in a project, and give what it printed. It must succeed.
tune :: FilePath -> [String] -> IO String
tune dir args = do
  (code, out, err) <- readCreateProcessWithExitCode (proc "cabal-tune" args){cwd = Just dir} ""
  case code of
    ExitSuccess -> pure out
    ExitFailure n ->
      assertFailure $
        unlines ["cabal-tune " ++ unwords args ++ " failed with " ++ show n ++ ":", out, err]

-- | Run the tool in a project, and give what it said on failing. It must
-- fail.
tuneFails :: FilePath -> [String] -> IO String
tuneFails dir args = do
  (code, out, err) <- readCreateProcessWithExitCode (proc "cabal-tune" args){cwd = Just dir} ""
  case code of
    ExitFailure _ -> pure err
    ExitSuccess -> assertFailure $ unlines ["cabal-tune " ++ unwords args ++ " succeeded:", out]

has :: String -> String -> Assertion
has text part = assertBool ("expected " ++ show part ++ " in:\n" ++ text) $ part `isInfixOf` text

-- | A project of one package with three modules, each needing the last.
withProject :: (FilePath -> IO a) -> IO a
withProject act = withSystemTempDirectory "cabal-tune-smoke" $ \dir -> do
  let file name = writeFile (dir </> name) . unlines
  file "cabal.project" ["packages: ."]
  file
    "small.cabal"
    [ "cabal-version: 2.4"
    , "name: small"
    , "version: 0"
    , "library"
    , "  exposed-modules: A B C"
    , "  build-depends: base"
    , "  default-language: Haskell2010"
    ]
  file "A.hs" ["-- | One.", "module A (a) where", "", "-- | One.", "a :: Int", "a = 1"]
  file "B.hs" ["-- | Two.", "module B (b) where", "", "import A (a)", "", "-- | Two.", "b :: Int", "b = a + 1"]
  file "C.hs" ["-- | Three.", "module C (c) where", "", "import B (b)", "", "-- | Three.", "c :: Int", "c = b + 1"]
  act dir

-- | A project of three packages in directories of their own: a library,
-- a library that needs it, and a library and an executable that need
-- both.
withProjects :: (FilePath -> IO a) -> IO a
withProjects act = withSystemTempDirectory "cabal-tune-smoke" $ \dir -> do
  let file name = writeFile (dir </> name) . unlines
      package name needs modules = do
        createDirectory $ dir </> name
        file
          (name </> name ++ ".cabal")
          [ "cabal-version: 2.4"
          , "name: " ++ name
          , "version: 0"
          , "library"
          , "  exposed-modules: " ++ unwords (map fst modules)
          , "  build-depends: " ++ intercalate ", " ("base" : needs)
          , "  default-language: Haskell2010"
          ]
        mapM_ (source name) modules
      -- A module's file, under a directory for each part of its name.
      source name (m, body) = do
        let path = name </> map (\c -> if c == '.' then '/' else c) m ++ ".hs"
        createDirectoryIfMissing True . takeDirectory $ dir </> path
        file path body
      value m name imports body =
        ( m
        , ["-- | A value.", "module " ++ m ++ " (" ++ name ++ ") where", ""]
            ++ map ("import " ++) imports
            ++ ["", "-- | A value.", name ++ " :: Int", name ++ " = " ++ body]
        )
  file "cabal.project" ["packages: base-of middle top"]
  package
    "base-of"
    []
    [value "Base.A" "baseA" [] "1", value "Base.B" "baseB" ["Base.A (baseA)"] "baseA + 1"]
  package
    "middle"
    ["base-of"]
    [ value "Middle.A" "middleA" ["Base.B (baseB)"] "baseB + 1"
    , value "Middle.B" "middleB" ["Middle.A (middleA)"] "middleA + 1"
    ]
  package
    "top"
    ["base-of", "middle"]
    [value "Top" "top" ["Base.A (baseA)", "Middle.B (middleB)"] "baseA + middleB"]
  appendFile (dir </> "top" </> "top.cabal") . unlines $
    [ "executable top"
    , "  main-is: Main.hs"
    , "  hs-source-dirs: app"
    , "  build-depends: base, top"
    , "  default-language: Haskell2010"
    ]
  createDirectory $ dir </> "top" </> "app"
  file ("top" </> "app" </> "Main.hs") ["module Main (main) where", "", "import Top (top)", "", "main :: IO ()", "main = print top"]
  act dir
