-- | Runs the tool on a small project. These need cabal and GHC on the
-- @PATH@, and take about a minute.
--
-- They are here for faults that only show when builds are really run.
-- Two got past testing by hand: a search that failed on its second build,
-- and a tool built without the threaded runtime, which saw one core and
-- couldn't sample memory.
module Main (main) where

import Control.Monad (when)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf)
import GHC.Conc (getNumProcessors)
import System.Directory (doesDirectoryExist, doesFileExist)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess (cwd), proc, readCreateProcessWithExitCode)
import Test.Tasty (TestTree, defaultMain, localOption, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))
import Test.Tasty.Runners (NumThreads (..))

main :: IO ()
main =
  -- One at a time: each runs cabal, and their timings would disturb each
  -- other's.
  defaultMain . localOption (NumThreads 1) . testGroup "cabal-tune on a small project" $
    [ diagnosis
    , search
    , searchArea
    , haddock
    , repl
    ]

diagnosis :: TestTree
diagnosis = testCase "a diagnosis of the build" . withProject $ \dir -> do
  out <- tune dir ["-j2"]
  out `has` "The build took"
  out `has` "collecting garbage"
  -- Two jobs and nothing else leaves GHC compiling one module at a time.
  out `has` "Note: GHC compiled one module at a time."

search :: TestTree
search = testCase "a search of the whole configuration" . withProject $ \dir -> do
  out <- tune dir ["--search", "-j2"]
  cores <- getNumProcessors
  -- The build as configured is timed first and last, with the rest
  -- between, so every build after the first has worked.
  length (filter ("as configured:" `isPrefixOf`) $ lines out) @?= 2
  -- The first setting tried has eight jobs, or as many as there are cores.
  let first = min 8 cores
  out `has` ("-j" ++ show first ++ ", GHC -j" ++ show first ++ ", -A64m:")
  when (cores > 1) $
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

-- | Run the tool in a project, and give what it printed. It must succeed.
tune :: FilePath -> [String] -> IO String
tune dir args = do
  (code, out, err) <- readCreateProcessWithExitCode (proc "cabal-tune" args){cwd = Just dir} ""
  case code of
    ExitSuccess -> pure out
    ExitFailure n ->
      assertFailure $
        unlines ["cabal-tune " ++ unwords args ++ " failed with " ++ show n ++ ":", out, err]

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
