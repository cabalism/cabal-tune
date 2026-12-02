-- | Tests of the parts that don't need a build.
module Main (main) where

import Data.List (isInfixOf, isPrefixOf, nub)
import Data.Either (isLeft)
import Data.Maybe (isNothing)
import System.Directory
  ( createDirectory
  , doesFileExist
  , getPermissions
  , setOwnerExecutable
  , setPermissions
  )
import System.Environment (getEnvironment)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess (env), proc, readCreateProcess)
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))
import Text.PrettyPrint (render)
import Tune.Build
  ( Area (..)
  , Code (..)
  , Config (..)
  , GhcJobs (..)
  , Linker (..)
  , Parallel (..)
  , Run (..)
  , Scenario (..)
  , compilerId
  , configLabel
  , failureOf
  , ghcScript
  , guardVersion
  , haddockScript
  , largestIn
  , moduleOf
  , semaphoreRefused
  , semaphoreUsed
  , split
  , withoutJobs
  )
import Tune.Cores (ancestors, ownGroup, quota, quotaV1)
import Tune.Fit (candidates, design, next, quadratic)
import Tune.Memory (residentPages)
import Tune.Options
  ( Method (..)
  , Opts (..)
  , Search (..)
  , options
  , size
  , withoutCompiler
  , withoutHaddock
  )
import Tune.Report
  ( Row (..)
  , beats
  , choose
  , lighter
  , configFile
  , fits
  , noise
  , threshold
  , contenders
  , undecided
  , deviation
  , frontier
  , marked
  , notes
  , rebuildSplit
  , replSummary
  , stanza
  , stanzaFor
  , table
  , verdict
  )
import Tune.Stats (Stats (..), gcShare, readStats)

main :: IO ()
main =
  defaultMain . testGroup "cabal-tune" $
    [ optionTests
    , argumentTests
    , labelTests
    , planTests
    , statsTests
    , coreTests
    , fitTests
    , memoryTests
    , chooseTests
    , stanzaTests
    , fileTests
    , noteTests
    , scriptTests
    ]

gigabyte, megabyte :: Integer
gigabyte = 1024 * megabyte
megabyte = 1024 * 1024

optionTests :: TestTree
optionTests =
  testGroup
    "options"
    [ testCase "a search with a memory limit, then cabal's arguments" $ do
        let parsed = options ["--search", "--max-memory", "8g", "-O0", "-j8", "all"]
        fmap optSearch parsed @?= Right SearchAll
        fmap optMemory parsed @?= Right (Just $ 8 * gigabyte)
        fmap optArgs parsed @?= Right ["-O0", "-j8", "all"]
    , testCase "a value can follow an equals sign or a space" $ do
        fmap optMemory (options ["--search", "--max-memory=8g", "all"]) @?= Right (Just $ 8 * gigabyte)
        options ["--search", "--max-memory=8g", "all"] @?= options ["--search", "--max-memory", "8g", "all"]
        fmap optRuns (options ["--runs=3"]) @?= Right (Just 3)
        fmap optSizes (options ["--search-area", "--sizes=16,64"]) @?= Right (Just [16, 64])
        fmap optEdit (options ["--rebuild", "--edit=A.B"]) @?= Right (Just "A.B")
        fmap optGhc (options ["--with-ghc=ghc-9.12.4"]) @?= Right (Just "ghc-9.12.4")
        fmap optWork (options ["--work-dir=/tmp/w"]) @?= Right (Just "/tmp/w")
        -- A bad value is still caught, and cabal's own options are left alone.
        assertBool "a bad size" . isLeft $ options ["--max-memory=lots"]
        fmap optArgs (options ["--ghc-options=-j8", "all"]) @?= Right ["--ghc-options=-j8", "all"]
    , testCase "--version is answered, not passed to cabal" $
        case options ["--version"] of
          Left text -> assertBool text $ "cabal-tune 0." `isPrefixOf` text
          Right opts -> assertFailure $ "parsed as " ++ show opts
    , testCase "two scenarios, or two kinds of search, are refused" $ do
        assertBool "haddock and repl" . isLeft $ options ["--haddock", "--repl"]
        assertBool "search and search-area" . isLeft $ options ["--search", "--search-area"]
    , testCase "what is wrong is said without a summary of every option" $ do
        options ["--runs", "many"] @?= Left "option --runs: wants a count, not many\nSee cabal-tune --help."
        options ["--max-memory=lots"] @?= Left "option --max-memory: wants a size such as 8g or 6000m, not lots\nSee cabal-tune --help."
    , testCase "the help names every option and where the rest go" $ do
        let help = either id (const "") $ options ["--help"]
        mapM_
          (\o -> assertBool (o ++ " in the help") $ o `isInfixOf` help)
          ["--search", "--search-fit", "--search-area", "--write-to", "--empty-store", "--rebuild", "--edit", "--haddock", "--repl", "--max-memory", "--runs", "--sizes", "--with-ghc", "--work-dir", "--write"]
        assertBool "the rest" $ "passed to cabal build" `isInfixOf` unwords (words help)
    , testCase "no options is a diagnosis of the build" $ do
        fmap optSearch (options []) @?= Right Diagnose
        fmap optScenario (options []) @?= Right Build
    , testCase "the method of a search" $ do
        fmap optMethod (options ["--search"]) @?= Right Steps
        fmap optMethod (options ["--search-fit", "all"]) @?= Right Fit
        fmap optSearch (options ["--search-fit", "all"]) @?= Right SearchAll
        assertBool "one or the other" . isLeft $ options ["--search", "--search-fit"]
    , testCase "a build from an empty store" $ do
        fmap optStore (options ["--empty-store", "--search", "all"]) @?= Right True
        fmap optStore (options ["--search", "all"]) @?= Right False
    , testCase "a rebuild, and the module edited" $ do
        let parsed = options ["--rebuild", "--edit", "A.B", "--search", "all"]
        fmap optScenario parsed @?= Right Rebuild
        fmap optEdit parsed @?= Right (Just "A.B")
        fmap optSearch parsed @?= Right SearchAll
        fmap optEdit (options ["--rebuild"]) @?= Right Nothing
    , testCase "the scenarios" $ do
        fmap optScenario (options ["--haddock", "all"]) @?= Right Haddock
        fmap optScenario (options ["--repl"]) @?= Right Repl
    , testCase "--write has a name of its own, and --write-to takes another" $ do
        fmap optWrite (options ["--write", "all"]) @?= Right (Just "cabal.tune.config")
        fmap optWrite (options ["--write-to", "mine.config"]) @?= Right (Just "mine.config")
        fmap optWrite (options ["--write-to=mine.config", "all"]) @?= Right (Just "mine.config")
        fmap optArgs (options ["--write", "all"]) @?= Right ["all"]
        fmap optWrite (options ["all"]) @?= Right Nothing
    , testCase "--write-to without a name, or with --write, is refused" $ do
        assertLeft $ options ["--write-to="]
        assertLeft $ options ["--write", "--write-to", "mine.config"]
    , testCase "a count of runs must be positive" $ do
        fmap optRuns (options ["--runs", "3"]) @?= Right (Just 3)
        assertLeft $ options ["--runs", "0"]
        assertLeft $ options ["--runs", "many"]
    , testCase "sizes of areas" $ do
        fmap optSizes (options ["--sizes", "16,32,64"]) @?= Right (Just [16, 32, 64])
        assertLeft $ options ["--sizes", "16,,64"]
    , testCase "a memory limit needs a unit" $ do
        size "8g" @?= Just (8 * gigabyte)
        size "8G" @?= Just (8 * gigabyte)
        size "6000m" @?= Just (6000 * megabyte)
        size "8" @?= Nothing
        size "g" @?= Nothing
        assertLeft $ options ["--max-memory", "lots"]
    , testCase "after -- everything is cabal's" $
        fmap optArgs (options ["--", "--search"]) @?= Right ["--search"]
    , testCase "an option of ours after cabal's is left to cabal" $
        fmap optArgs (options ["-O0", "--search"]) @?= Right ["-O0", "--search"]
    ]
  where
    assertLeft = assertBool "expected a refusal" . either (const True) (const False)

argumentTests :: TestTree
argumentTests =
  testGroup
    "cabal's arguments"
    [ testCase "the compiler is taken out, however it is given" $ do
        withoutCompiler ["-O0", "-w", "ghc-9.10.3", "all"] @?= (Just "ghc-9.10.3", ["-O0", "all"])
        withoutCompiler ["--with-compiler=/opt/ghc", "all"] @?= (Just "/opt/ghc", ["all"])
        withoutCompiler ["--with-ghc", "ghc", "all"] @?= (Just "ghc", ["all"])
        withoutCompiler ["-wghc-9.6.7"] @?= (Just "ghc-9.6.7", [])
        withoutCompiler ["-O0", "all"] @?= (Nothing, ["-O0", "all"])
    , testCase "haddock is taken out" $ do
        withoutHaddock ["--with-haddock", "/opt/haddock", "all"] @?= (Just "/opt/haddock", ["all"])
        withoutHaddock ["--with-haddock=h", "all"] @?= (Just "h", ["all"])
        withoutHaddock ["all"] @?= (Nothing, ["all"])
    , testCase "what says how to build in parallel is taken out" $
        withoutJobs ["-O0", "-j8", "--semaphore", "--jobs=4", "all", "-j", "--no-semaphore"]
          @?= ["-O0", "all"]
    , testCase "-j among options for GHC goes, and the others stay" $ do
        withoutJobs ["--ghc-options=-j8 -Wall", "all"] @?= ["--ghc-options=-Wall", "all"]
        withoutJobs ["--ghc-options=-j8", "all"] @?= ["all"]
        withoutJobs ["--ghc-options", "-j2 -O0", "all"] @?= ["--ghc-options=-O0", "all"]
    , testCase "other arguments beginning -j are left" $
        withoutJobs ["-jobs-are-not-this"] @?= ["-jobs-are-not-this"]
    ]

labelTests :: TestTree
labelTests =
  testGroup
    "labels"
    [ testCase "the build" $ do
        configLabel (Config Build AsGiven AsConfigured Source UsualLinker) @?= "as configured"
        configLabel (Config Build AsGiven (Megabytes 64) Source UsualLinker) @?= "-A64m"
        configLabel (Config Build (Threads 8) (Megabytes 32) Source UsualLinker) @?= "-j8, GHC -j8, -A32m"
        configLabel (Config Build (Semaphore 8) AsConfigured Source UsualLinker) @?= "-j8 --semaphore"
    , testCase "jobs and threads that differ" $ do
        configLabel (Config Build (split 4 16) (Megabytes 64) Source UsualLinker) @?= "-j4, GHC -j16, -A64m"
        split 8 8 @?= Threads 8
        split 4 16 @?= Split 4 16
    , testCase "another linker" $ do
        configLabel (Config Build AsGiven AsConfigured Source (Linker "mold")) @?= "mold"
        configLabel (Config Build (Threads 8) (Megabytes 32) Source (Linker "mold")) @?= "-j8, GHC -j8, -A32m, mold"
        configLabel (Config Rebuild (Threads 8) (Megabytes 64) Source (Linker "gold")) @?= "-j8, GHC -j8, -A64m, gold"
    , testCase "haddock" $ do
        configLabel (Config Haddock AsGiven AsConfigured Source UsualLinker) @?= "as configured"
        configLabel (Config Haddock (Threads 4) (Megabytes 64) Source UsualLinker) @?= "haddock -j4, -A64m"
    , testCase "the repl, from source and with object code" $ do
        configLabel (Config Repl (Threads 8) (Megabytes 64) Source UsualLinker) @?= "repl -j8, -A64m"
        configLabel (Config Repl AsGiven AsConfigured ObjectsFirst UsualLinker) @?= "objects, first"
        configLabel (Config Repl (Threads 8) AsConfigured ObjectsLater UsualLinker) @?= "objects, later -j8"
    ]

planTests :: TestTree
planTests =
  testGroup
    "what cabal says"
    [ testCase "the compiler in a plan" $ do
        compilerId "{\"cabal-version\":\"3.19\",\"compiler-id\":\"ghc-9.10.3\",\"os\":\"linux\"}"
          @?= Just "ghc-9.10.3"
        compilerId "{ \"compiler-id\" : \"ghc-10.0.0.20261109\" }" @?= Just "ghc-10.0.0.20261109"
        compilerId "{\"os\":\"linux\"}" @?= Nothing
    , testCase "a refused semaphore, from cabal and from GHC" $ do
        assertBool "cabal's warning" . semaphoreRefused $
          "Warning: Semaphore version mismatch (cabal-install uses v2, but ...)"
        assertBool "GHC's warning" . semaphoreRefused $
          "Failed to open -jsem semaphore: protocol version mismatch (got v1, supported v2)"
        assertBool "an ordinary build" . not . semaphoreRefused $
          "[1 of 2] Compiling A"
    ]

-- | What GHC writes with @+RTS -tFILE --machine-readable@, cut down.
sample :: String
sample =
  unlines
    [ "'ghc' '--make' +RTS '-A32m' '--machine-readable' "
    , " [(\"bytes allocated\", \"2538984\")"
    , " ,(\"num_GCs\", \"7\")"
    , " ,(\"mut_wall_seconds\", \"3.5\")"
    , " ,(\"GC_wall_seconds\", \"0.5\")"
    , " ,(\"max_mem_in_use_bytes\", \"35651584\")"
    , " ]"
    ]

statsTests :: TestTree
statsTests =
  testGroup
    "GHC's statistics"
    [ testCase "read from what GHC writes" $
        readStats sample @?= Just (Stats 3.5 0.5 7 35651584 1)
    , testCase "nothing from anything else" $ do
        readStats "" @?= Nothing
        readStats "'ghc' '--info'\n[(\"num_GCs\", \"7\")]" @?= Nothing
    , testCase "added up: times and counts summed, the largest memory kept" $
        Stats 3 1 10 500 1 <> Stats 2 1 5 900 2 @?= Stats 5 2 15 900 3
    , testCase "the share of time collecting garbage" $ do
        gcShare (Stats 3 1 0 0 1) @?= 0.25
        gcShare mempty @?= 0
    ]

-- | Pandoc's own packages built with a 64 MB area: cabal's jobs, GHC's
-- threads and the seconds.
grid :: [((Int, Int), Double)]
grid =
  [ ((j, t), s)
  | (j, row) <- zip levels times
  , (t, s) <- zip levels row
  ]
  where
    levels = [1, 2, 4, 8, 16]
    times =
      [ [77.1, 51.7, 38.8, 33.4, 32.1]
      , [75.2, 48.4, 35.7, 30.4, 29.5]
      , [75.0, 48.6, 35.7, 30.4, 29.2]
      , [74.7, 48.5, 35.6, 30.4, 29.5]
      , [75.3, 49.0, 35.9, 30.4, 29.3]
      ]

fitTests :: TestTree
fitTests =
  testGroup
    "the fitted surface"
    [ testCase "no fit to fewer than seven builds, or to builds in a line" $ do
        assertBool "six" . isNothing . quadratic $ take 6 grid
        assertBool "one row of the grid" . isNothing $ quadratic [p | p@((j, _), _) <- grid, j == 1]
    , testCase "fitted to nine builds it predicts the other sixteen within 4%" $ do
        let nine = [p | p@((j, t), _) <- grid, j `elem` [1, 4, 16], t `elem` [1, 4, 16]]
        case quadratic nine of
          Nothing -> assertFailure "no fit"
          Just predict -> do
            let errors = [abs (predict p / s - 1) | (p, s) <- grid, (p, s) `notElem` nine]
            assertBool (show $ maximum errors) $ maximum errors < 0.04
    , testCase "seven builds to start from, within the cores" $ do
        design 24 @?= [(12, 12), (24, 24), (6, 24), (24, 6), (6, 6), (6, 12), (12, 6)]
        length (design 8) @?= 7
        assertBool "too small a machine" $ length (design 2) < 7
    , testCase "the candidates are powers of two and the design's own numbers, not far below it" $ do
        nub (map fst $ candidates 24) @?= [4, 6, 8, 12, 16, 24]
        nub (map fst $ candidates 8) @?= [1, 2, 4, 8]
    , testCase "the next build is where the surface is lowest, if low enough" $ do
        -- Nine builds with four threads at most, where sixteen are best.
        let few = [p | p@((j, t), _) <- grid, j `elem` [1, 4, 16], t <= 4]
        case next 0.02 64 few of
          Just (_, t) -> assertBool (show t) $ t >= 8
          Nothing -> assertFailure "nothing to build next"
        -- Nothing is expected to beat the fastest by nine parts in ten.
        next 0.9 64 few @?= Nothing
    , testCase "nothing to build next once the fastest corner is built" $ do
        let seven = [p | p@(k, _) <- grid, k `elem` [(1, 1), (1, 16), (16, 1), (16, 16), (4, 4), (1, 4), (4, 1)]]
        next 0.02 16 seven @?= Nothing
    ]

coreTests :: TestTree
coreTests =
  testGroup
    "the cores a build can use"
    [ testCase "a limit on processor time, in cores, rounded up" $ do
        quota "200000 100000\n" @?= Just 2
        quota "150000 100000\n" @?= Just 2
        quota "50000 100000\n" @?= Just 1
    , testCase "no limit" $ do
        quota "max 100000\n" @?= Nothing
        quota "" @?= Nothing
    , testCase "the first version's two files" $ do
        quotaV1 (Just "400000\n") (Just "100000\n") @?= Just 4
        quotaV1 (Just "-1\n") (Just "100000\n") @?= Nothing
        quotaV1 Nothing Nothing @?= Nothing
    , testCase "the group a process is in" $ do
        ownGroup "0::/user.slice/a.scope\n" @?= Just "/user.slice/a.scope"
        ownGroup "0::/\n" @?= Just "/"
        ownGroup "12:cpu,cpuacct:/docker/abc\n" @?= Nothing
    , testCase "a group and those it is within" $
        ancestors "/user.slice/a.scope" @?= ["/user.slice/a.scope", "/user.slice", "/"]
    ]

memoryTests :: TestTree
memoryTests =
  testGroup
    "a process's memory"
    [ testCase "its resident pages, when it is in the group" $
        residentPages 4242 (stat "ghc" 4242 1500) @?= Just 1500
    , testCase "nothing when it is in another group" $
        residentPages 4242 (stat "ghc" 77 1500) @?= Nothing
    , testCase "a name with spaces and brackets doesn't shift the fields" $
        residentPages 4242 (stat "odd (name) 1 2 3" 4242 9) @?= Just 9
    , testCase "nothing from a file cut short" $
        residentPages 4242 "10 (ghc) S 1 4242" @?= Nothing
    ]
  where
    -- The 52 fields of /proc/PID/stat, with zeros where we don't look.
    stat :: String -> Integer -> Integer -> String
    stat name grp rss =
      unwords $
        ["10", "(" ++ name ++ ")", "S", "1", show grp]
          ++ replicate 18 "0"
          ++ [show rss]
          ++ replicate 28 "0"

-- | A row of one build.
built :: Config -> Double -> Maybe Integer -> Row
built config secs peak' = Row config [run secs peak']

run :: Double -> Maybe Integer -> Run
run secs peak' = Run secs mempty peak' [] False

asGiven :: Config
asGiven = Config Build AsGiven AsConfigured Source UsualLinker

threads :: Int -> Int -> Config
threads n megabytes = Config Build (Threads n) (Megabytes megabytes) Source UsualLinker

chooseTests :: TestTree
chooseTests =
  testGroup
    "choosing"
    [ testCase "there is no noise to measure without repeated builds" $
        noise [base, fast] @?= 0
    , testCase "the noise is the deviation of repeated builds, in seconds" $
        -- Two rows of two builds, each 1 s either side of its mean.
        noise
          [ Row asGiven [run 9 Nothing, run 11 Nothing]
          , Row (threads 8 64) [run 4 Nothing, run 6 Nothing]
          , fast
          ]
          @?= sqrt 2
    , testCase "without noise a difference has to be 2% of the slower" $
        threshold 0 fast base @?= 0.2
    , testCase "with noise, two deviations of the difference if that is more" $ do
        threshold 1 fast base @?= 2 * sqrt 2
        -- More builds of each narrow it.
        threshold 1 (Row asGiven [run 5 Nothing, run 5 Nothing]) (Row asGiven [run 10 Nothing, run 10 Nothing])
          @?= 2
    , testCase "one beats another only by more than the noise allows" $ do
        assertBool "5 beats 10" $ beats 0 (built asGiven 5 Nothing) base
        assertBool "9.9 doesn't beat 10" . not $ beats 0 (built asGiven 9.9 Nothing) base
        assertBool "8 doesn't beat 10 when builds vary by 1 s" . not $ beats 1 (built asGiven 8 Nothing) base
    , testCase "builds that vary widen what is taken for the same" $
        -- As configured 9 s and 11 s: 5 s and 6 s can't be told apart, so
        -- the one that holds least is chosen.
        rowConfig (choose Nothing (Row asGiven [run 9 (Just gigabyte), run 11 (Just gigabyte)]) [fast, nearly, slower])
          @?= rowConfig slower
    , testCase "faster, but not by more than the noise allows, is undecided" $ do
        -- 2.4 s as configured, and a setting built in 1.9 s and 2.2 s.
        let slow = Row asGiven [run 2.4 Nothing, run 2.4 Nothing]
            wobbly = Row (threads 8 16) [run 1.9 Nothing, run 2.2 Nothing]
            steady = Row (threads 8 16) [run 1.9 Nothing, run 1.9 Nothing]
        fmap rowConfig (undecided Nothing slow [wobbly]) @?= Just (threads 8 16)
        -- Clearly faster, or not faster at all, is decided.
        fmap rowConfig (undecided Nothing slow [steady]) @?= Nothing
        fmap rowConfig (undecided Nothing slow [Row (threads 8 16) [run 2.39 Nothing, run 2.41 Nothing]]) @?= Nothing
    , testCase "the closest built once are built again" $
        contenders Nothing pandoc tried @?= [threads 24 64, threads 8 128, threads 8 64]
    , testCase "not those built twice, over the limit or slower than as configured" $ do
        contenders Nothing pandoc [Row (threads 8 64) [run 34 Nothing, run 34 Nothing]] @?= []
        contenders (Just $ 2048 * megabyte) pandoc tried @?= [threads 8 64, threads 8 32]
        contenders Nothing base [built (threads 8 64) 10.5 Nothing] @?= []
    , testCase "the noise is from the settings tried when those were repeated" $ do
        -- A search of pandoc. As configured took 74.0 s first and 72.5 s
        -- last, a gap far wider than the settings tried varied by.
        let first = Row asGiven [run 74.0 (Just $ 1400 * megabyte), run 72.5 (Just $ 1400 * megabyte)]
            twice config a b held = Row config [run a (Just $ held * megabyte), run b (Just $ held * megabyte)]
            again =
              [ twice (threads 8 64) 28.5 28.5 2150
              , built (threads 8 32) 29.3 (Just $ 1843 * megabyte)
              , twice (threads 8 128) 28.0 28.3 3174
              , twice (threads 24 64) 27.5 27.4 3277
              ]
        assertBool "under a second" $ deviation first again < 0.2
        deviation first [built (threads 8 32) 29.3 Nothing] @?= noise [first]
        rowConfig (choose Nothing first again) @?= threads 24 64
        fmap rowConfig (lighter Nothing first again) @?= Just (threads 8 64)
    , testCase "the frontier leaves out what another beats on time and memory" $
        -- The semaphore row is slower than -A32m and holds more.
        frontier (pandoc : tried)
          @?= [asGiven, threads 8 64, threads 8 32, threads 8 128, threads 24 64]
    , testCase "there is no frontier where memory isn't known" $
        frontier [base, built (threads 8 64) 5 Nothing] @?= []
    , testCase "the table stars the frontier" $ do
        let said = render $ marked (pandoc : tried)
        assertBool said $ "-j8, GHC -j8, -A32m *" `isInfixOf` said
        assertBool said . not $ "-j8 --semaphore, -A64m *" `isInfixOf` said
    , testCase "of those within the margin of the fastest, the least memory" $
        rowConfig (choose Nothing base [fast, nearly, slower]) @?= rowConfig nearly
    , testCase "nothing faster leaves the build as configured" $
        rowConfig (choose Nothing base [built (threads 8 64) 10.5 (Just gigabyte)])
          @?= asGiven
    , testCase "within the margin of the build as configured is not faster" $
        rowConfig (choose Nothing base [built (threads 8 64) 9.9 (Just gigabyte)])
          @?= asGiven
    , testCase "a limit leaves out what held more" $ do
        assertBool "under" $ fits (Just gigabyte) slower
        assertBool "over" . not $ fits (Just gigabyte) fast
        assertBool "unknown memory fits" $ fits (Just gigabyte) (built asGiven 1 Nothing)
        rowConfig (choose (Just gigabyte) base [fast, nearly, slower]) @?= rowConfig slower
    , testCase "a limit nothing keeps to leaves the build as configured" $
        rowConfig (choose (Just megabyte) base [fast, nearly, slower]) @?= asGiven
    , testCase "without memory figures, the earliest within the margin" $
        rowConfig
          ( choose
              Nothing
              base
              [built (threads 8 32) 5.05 Nothing, built (threads 8 64) 5 Nothing]
          )
          @?= threads 8 32
    , testCase "a little slower for much less memory is offered as well" $ do
        -- The search of pandoc: -A128m is chosen, within the margin of
        -- the fastest, and -A32m is 3% slower for 1.2 GB less.
        rowConfig (choose Nothing pandoc tried) @?= threads 8 128
        fmap rowConfig (lighter Nothing pandoc tried) @?= Just (threads 8 32)
    , testCase "nothing is offered when the saving in memory is small" $
        fmap rowConfig (lighter Nothing base [nearly, built (threads 8 32) 5.1 (Just $ 1800 * megabyte)])
          @?= Nothing
    , testCase "nothing is offered that is more than 5% slower" $
        fmap rowConfig (lighter Nothing base [fast, nearly, slower]) @?= Nothing
    , testCase "what is offered keeps to the limit" $
        fmap rowConfig (lighter (Just $ 1800 * megabyte) pandoc tried) @?= Nothing
    , testCase "the report gives the settings offered" $ do
        let said = render $ verdict False Nothing Nothing Nothing pandoc tried
        assertBool said $ "Or, to hold less memory, use -j8, GHC -j8, -A32m:" `isInfixOf` said
        assertBool said $ "34.5 s, 3% slower, holding 1.7 GB at once, 1.2 GB less." `isInfixOf` said
        assertBool said $ "ghc-options: -j8 +RTS -A32m -RTS" `isInfixOf` said
    ]
  where
    pandoc = built asGiven 78.2 (Just $ 1400 * megabyte)
    tried =
      [ built (threads 8 64) 34.0 (Just $ 2048 * megabyte)
      , built (Config Build (Semaphore 8) (Megabytes 64) Source UsualLinker) 37.7 (Just $ 1900 * megabyte)
      , built (threads 8 32) 34.5 (Just $ 1741 * megabyte)
      , built (threads 8 128) 33.5 (Just $ 2970 * megabyte)
      , built (threads 24 64) 32.9 (Just $ 3277 * megabyte)
      ]
    base = built asGiven 10 (Just gigabyte)
    fast = built (threads 8 128) 5 (Just $ 3 * gigabyte)
    nearly = built (threads 8 64) 5.05 (Just $ 2 * gigabyte)
    slower = built (threads 8 16) 6 (Just $ gigabyte `div` 2)

stanzaTests :: TestTree
stanzaTests =
  testGroup
    "settings"
    [ testCase "threads and an area for the build" $
        shown (threads 8 32)
          @?= ["jobs: 8", "program-options", "  ghc-options: -j8 +RTS -A32m -RTS"]
    , testCase "the semaphore and an area for the build" $
        shown (Config Build (Semaphore 8) (Megabytes 64) Source UsualLinker)
          @?= ["jobs: 8", "semaphore: True", "program-options", "  ghc-options: +RTS -A64m -RTS"]
    , testCase "an area alone" $
        shown (Config Build AsGiven (Megabytes 64) Source UsualLinker)
          @?= ["program-options", "  ghc-options: +RTS -A64m -RTS"]
    , testCase "threads alone" $
        shown (Config Build (Threads 4) AsConfigured Source UsualLinker)
          @?= ["jobs: 4", "program-options", "  ghc-options: -j4"]
    , testCase "haddock" $
        shown (Config Haddock (Threads 4) (Megabytes 32) Source UsualLinker)
          @?= ["program-options", "  haddock-options: --optghc=-j4 +RTS -A32m -RTS"]
    , testCase "the repl is a command line" $
        shown (Config Repl (Threads 8) (Megabytes 32) Source UsualLinker)
          @?= ["cabal repl --repl-options=-j8 --repl-options=\"+RTS -A32m -RTS\""]
    , testCase "jobs for cabal and other threads for GHC" $
        shown (Config Build (Split 4 16) (Megabytes 64) Source UsualLinker)
          @?= ["jobs: 4", "program-options", "  ghc-options: -j16 +RTS -A64m -RTS"]
    , testCase "another linker is an option for GHC, for the build and a rebuild" $ do
        shown (Config Build (Threads 8) (Megabytes 64) Source (Linker "mold"))
          @?= ["jobs: 8", "program-options", "  ghc-options: -j8 -optl-fuse-ld=mold +RTS -A64m -RTS"]
        shown (Config Rebuild AsGiven AsConfigured Source (Linker "mold"))
          @?= ["program-options", "  ghc-options: -optl-fuse-ld=mold"]
        shown (Config Haddock (Threads 4) AsConfigured Source (Linker "mold"))
          @?= ["program-options", "  haddock-options: --optghc=-j4"]
    , testCase "from an empty store the jobs and the area are for every package" $ do
        (lines . render . stanzaFor True $ Config Build (Split 16 8) (Megabytes 64) Source (Linker "mold"))
          @?= [ "jobs: 16"
              , "package *"
              , "  ghc-options: -j8 +RTS -A64m -RTS"
              , "program-options"
              , "  ghc-options: -optl-fuse-ld=mold"
              ]
        (lines . render . stanzaFor True $ Config Build (Semaphore 16) (Megabytes 64) Source UsualLinker)
          @?= ["jobs: 16", "semaphore: True", "package *", "  ghc-options: +RTS -A64m -RTS"]
        -- Haddock's are its own either way.
        (lines . render . stanzaFor True $ Config Haddock (Threads 4) AsConfigured Source UsualLinker)
          @?= ["program-options", "  haddock-options: --optghc=-j4"]
    , testCase "the repl keeping object code" $
        shown (Config Repl (Threads 8) AsConfigured ObjectsFirst UsualLinker)
          @?= ["cabal repl --repl-options=-fobject-code --repl-options=-j8"]
    ]
  where
    shown = lines . render . stanza

fileTests :: TestTree
fileTests =
  testGroup
    "the file of settings"
    [ testCase "a new file has a heading and the part searched" $
        fmap lines (configFile Nothing Nothing (threads 8 32))
          @?= Just (heading ++ buildPart)
    , testCase "a search of haddock keeps the build's part" $
        fmap lines (configFile Nothing (Just . unlines $ heading ++ buildPart) haddock)
          @?= Just (heading ++ buildPart ++ haddockPart)
    , testCase "a search of the build keeps haddock's part, and comes first" $
        fmap lines (configFile Nothing (Just . unlines $ heading ++ haddockPart) (threads 8 32))
          @?= Just (heading ++ buildPart ++ haddockPart)
    , testCase "a part is replaced by a new search of the same" $
        fmap lines (configFile Nothing (Just . unlines $ heading ++ buildPart ++ haddockPart) (threads 4 64))
          @?= Just
            ( heading
                ++ ["-- cabal-tune: build", "jobs: 4", "program-options", "  ghc-options: -j4 +RTS -A64m -RTS"]
                ++ haddockPart
            )
    , testCase "a file from before the parts were named is the build's" $
        fmap lines (configFile Nothing (Just . unlines $ heading ++ drop 1 buildPart) haddock)
          @?= Just (heading ++ buildPart ++ haddockPart)
    , testCase "with a compiler, the part is under a condition on it and named for it" $
        fmap lines (configFile (Just "9.12.4") Nothing (threads 8 32))
          @?= Just (heading ++ guardedPart)
    , testCase "each compiler has a part of its own" $
        fmap lines (configFile (Just "9.10.3") (Just . unlines $ heading ++ guardedPart ++ haddockPart) (threads 4 64))
          @?= Just
            ( heading
                ++ guardedPart
                ++ [ "-- cabal-tune: build ghc-9.10.3"
                   , "if impl(ghc == 9.10.3)"
                   , "  jobs: 4"
                   , "  program-options"
                   , "    ghc-options: -j4 +RTS -A64m -RTS"
                   ]
                ++ haddockPart
            )
    , testCase "a part for every compiler gives way to one for a compiler" $
        fmap lines (configFile (Just "9.12.4") (Just . unlines $ heading ++ buildPart ++ haddockPart) (threads 8 32))
          @?= Just (heading ++ guardedPart ++ haddockPart)
    , testCase "with no compiler to name, the part replaces all of its kind" $
        fmap lines (configFile Nothing (Just . unlines $ heading ++ guardedPart ++ haddockPart) (threads 8 32))
          @?= Just (heading ++ buildPart ++ haddockPart)
    , testCase "the settings printed are under the condition too" $ do
        let told = render $ verdict False (Just "9.12.4") Nothing Nothing pandoc' tried'
        told `has'` "  if impl(ghc == 9.12.4)\n    jobs: 8\n    program-options\n      ghc-options: -j8 +RTS -A64m -RTS"
        told `has'` "The condition keeps these to GHC 9.12.4, which they were found for."
    , testCase "settings from an empty store come with a warning not to mix them" $ do
        let told = render $ verdict True Nothing Nothing Nothing pandoc' tried'
        told `has'` "To use it for a build of this project from an empty store, on this machine:"
        told `has'` "package *"
        told `has'` "WARNING: these are for a build from an empty store, as in CI"
        told `has'` "Don't put them beside the settings from a search"
        assertBool "no word of cabal.project.local" . not $ "cabal.project.local" `isInfixOf` told
    , testCase "the advice names the file to import as the other way, and what configure does" $ do
        let printed = render $ verdict False Nothing Nothing Nothing pandoc' tried'
            written = render $ verdict False Nothing (Just "cabal.tune.config") Nothing pandoc' tried'
        printed `has'` "Or run again with --write to have them in a file of their own"
        printed `has'` "as cabal.project.local~, so put these back after running it."
        written `has'` "import: cabal.tune.config"
        written `has'` "as cabal.project.local~, so put the import back after running it."
    , testCase "a condition on the compiler needs cabal 3.8" $ do
        guardVersion "3.16.1.0\n" "9.12.4\n" @?= Just "9.12.4"
        guardVersion "3.8.1.0" "10.0.0.20261109" @?= Just "10.0.0.20261109"
        guardVersion "3.6.2.0" "9.2.8" @?= Nothing
        guardVersion "" "9.12.4" @?= Nothing
    , testCase "a file we didn't write is refused" $
        configFile Nothing (Just "packages: .\n") haddock @?= Nothing
    ]
  where
    haddock = Config Haddock (Threads 4) (Megabytes 32) Source UsualLinker
    pandoc' = built asGiven 78 (Just $ 1400 * megabyte)
    tried' = [built (threads 8 64) 34 (Just $ 2048 * megabyte)]
    has' text part = assertBool ("expected " ++ show part ++ " in " ++ show text) $ part `isInfixOf` text
    guardedPart =
      [ "-- cabal-tune: build ghc-9.12.4"
      , "if impl(ghc == 9.12.4)"
      , "  jobs: 8"
      , "  program-options"
      , "    ghc-options: -j8 +RTS -A32m -RTS"
      ]
    heading =
      [ "-- Written by cabal-tune. Settings for this project on this machine."
      , "-- Import it from cabal.project.local, and leave it out of version control."
      ]
    buildPart =
      [ "-- cabal-tune: build"
      , "jobs: 8"
      , "program-options"
      , "  ghc-options: -j8 +RTS -A32m -RTS"
      ]
    haddockPart =
      [ "-- cabal-tune: haddock"
      , "program-options"
      , "  haddock-options: --optghc=-j4 +RTS -A32m -RTS"
      ]

noteTests :: TestTree
noteTests =
  testGroup
    "notes on how GHC was run"
    [ testCase "GHC compiling one module at a time" $
        said [OneAtATime, OneAtATime] False `has` "one module at a time"
    , testCase "the semaphore overridden by -j" $
        said [SemaphoreOverridden, OwnThreads] False `has` "obeys the later"
    , testCase "the semaphore refused" $
        said [OneAtATime] True `has` "different versions of the semaphore protocol"
    , testCase "nothing to say of a build that compiled in parallel" $ do
        said [OwnThreads] False @?= ""
        said [FromSemaphore] False @?= ""
    , testCase "nothing to say of haddock" $
        render (notes $ Row (Config Haddock AsGiven AsConfigured Source UsualLinker) [Run 1 mempty Nothing [OneAtATime] False])
          @?= ""
    , testCase "the repl's file of commands is named by its path, unless that has a space" $ do
        let at config secs = built config secs Nothing
            source = at (Config Repl AsGiven AsConfigured Source UsualLinker) 5
            fast = at (Config Repl (Threads 8) AsConfigured Source UsualLinker) 2
            said root = render $ replSummary root Nothing (source, [fast]) (source, [fast]) []
        said "/home/me/project" `has` "--repl-options=-ghci-script=/home/me/project/.ghci"
        said "/home/me/my project" `has` "has a space in it"
        assertBool "no option with a space in it" . not $ "-ghci-script=" `isInfixOf` said "/home/me/my project"
    , testCase "the note on one module at a time is right for one who gave --semaphore" $
        said [OneAtATime] False `has` "which needs cabal 3.12 and GHC 9.8 or later"
    , testCase "a build used the semaphore only if its compilers took jobs from it" $ do
        let ran jobs refused = Run 1 mempty Nothing jobs refused
        assertBool "used" . semaphoreUsed $ ran [FromSemaphore, FromSemaphore] False
        assertBool "refused" . not . semaphoreUsed $ ran [OneAtATime] True
        assertBool "none took jobs from it" . not . semaphoreUsed $ ran [OwnThreads] False
        assertBool "overridden" . not . semaphoreUsed $ ran [FromSemaphore, SemaphoreOverridden] False
    , testCase "a compiler without the semaphore isn't one that refused it" $ do
        -- What cabal says of GHC before 9.8. The note for it is the one on
        -- compiling one module at a time, not the one on protocol versions.
        let warned = "Warning: -jsem is not supported by the selected compiler, falling back to\nnormal parallelism control."
        assertBool "not a refusal" . not $ semaphoreRefused warned
        assertBool "nor a use" . not . semaphoreUsed $ Run 1 mempty Nothing [OneAtATime] (semaphoreRefused warned)
    , testCase "what a failed build says went wrong, past its warnings" $ do
        failureOf
          ( unlines
              [ "lib/A.hs:3:1: warning: [GHC-66111] [-Wunused-imports]"
              , "    The import of ‘B’ is redundant"
              , "<no location info>: error:"
              , "    libHSghc-internal.so: withBinaryFile: invalid argument (Bad file descriptor)"
              , ""
              , "Error: [Cabal-7125]"
              ]
          )
          @?= "libHSghc-internal.so: withBinaryFile: invalid argument (Bad file descriptor)"
        failureOf "Resolving dependencies...\nError: [Cabal-7107]\nCould not resolve dependencies:\n" @?= "Error: [Cabal-7107]"
        failureOf "" @?= "the build failed"
    , testCase "where a rebuild's time goes" $ do
        let at secs = built (Config Rebuild AsGiven AsConfigured Source UsualLinker) secs Nothing
            parts = lines . render $ rebuildSplit "A.B" (at 5.4) (at 9.1) (at 10.9)
        take 4 parts
          @?= [ "A rebuild after an edit to A.B took 10.9 s:"
              , "  5.4 s for cabal and GHC to find what is up to date"
              , "  3.7 s linking"
              , "  1.8 s compiling the module"
              ]
    , testCase "the module an object file is of" $ do
        moduleOf "/w/build" "/w/build/Text/Pandoc/Shared.o" @?= "Text.Pandoc.Shared"
        moduleOf "/w/build" "/w/build/Main.o" @?= "Main"
    , testCase "the edit is to the largest module of the component with the most" $ do
        largestIn
          [ ("exe", "x", [("x/Main.o", 900)])
          , ("lib", "l", [("l/A.o", 10), ("l/B.o", 30), ("l/C.o", 20)])
          ]
          @?= Just ("lib", "l", "l/B.o")
        largestIn ([] :: [(String, String, [(FilePath, Integer)])]) @?= Nothing
    , testCase "the table has a line for each row under its heading" $
        length (lines . render $ table [built asGiven 10 Nothing, built (threads 8 64) 5 Nothing])
          @?= 3
    ]
  where
    said jobs refused = render . notes $ Row asGiven [Run 1 mempty Nothing jobs refused]
    has text part = assertBool ("expected " ++ show part ++ " in " ++ show text) $ part `isInfixOf` text

-- | The scripts that stand in for the compiler and haddock, run with a
-- program in their place that prints its arguments one to a line.
scriptTests :: TestTree
scriptTests =
  testGroup
    "the scripts"
    [ testCase "a compiler making a component gets the threads and the area, last" $
        withScripts $ \dir ghc _ -> do
          out <- run' dir ghc [("CABAL_TUNE_JOBS", "-j8"), ("CABAL_TUNE_RTS", "-A64m")] ["--make", "-jsem", "s", "A.hs"]
          take 4 out @?= ["--make", "-jsem", "s", "A.hs"]
          take 3 (drop 4 out) @?= ["-j8", "+RTS", "-A64m"]
          drop (length out - 2) out @?= ["--machine-readable", "-RTS"]
          noted dir >>= (@?= ["threads"])
    , testCase "a compiler making a component gets the linker, and no other does" $
        withScripts $ \dir ghc _ -> do
          out <- run' dir ghc [("CABAL_TUNE_LINK", "-optl-fuse-ld=mold")] ["--make", "A.hs"]
          take 3 out @?= ["--make", "A.hs", "-optl-fuse-ld=mold"]
          other <- run' dir ghc [("CABAL_TUNE_LINK", "-optl-fuse-ld=mold")] ["--info"]
          take 2 other @?= ["--info", "+RTS"]
    , testCase "it notes a compiler that takes jobs from the semaphore" $
        withScripts $ \dir ghc _ -> do
          _ <- run' dir ghc [] ["--make", "-jsem", "s", "A.hs"]
          noted dir >>= (@?= ["semaphore"])
    , testCase "it notes -j after the semaphore as overriding it" $
        withScripts $ \dir ghc _ -> do
          _ <- run' dir ghc [] ["--make", "-jsem", "s", "-j4", "A.hs"]
          noted dir >>= (@?= ["overridden"])
    , testCase "it notes a compiler told nothing as compiling one at a time" $
        withScripts $ \dir ghc _ -> do
          _ <- run' dir ghc [] ["--make", "A.hs"]
          noted dir >>= (@?= ["serial"])
    , testCase "it reads a file of arguments" $
        withScripts $ \dir ghc _ -> do
          writeFile (dir </> "args") "--make\n-j4\nA.hs\n"
          _ <- run' dir ghc [] ['@' : dir </> "args"]
          noted dir >>= (@?= ["threads"])
    , testCase "a compiler asked something else gets no threads and isn't noted" $
        withScripts $ \dir ghc _ -> do
          out <- run' dir ghc [("CABAL_TUNE_JOBS", "-j8")] ["--info"]
          take 2 out @?= ["--info", "+RTS"]
          noted dir >>= (@?= [])
    , testCase "a compiler started for the repl gets the threads" $
        withScripts $ \dir ghc _ -> do
          out <- run' dir ghc [("CABAL_TUNE_JOBS", "-j8")] ["--interactive", "A.hs"]
          take 3 out @?= ["--interactive", "A.hs", "-j8"]
    , testCase "outside a timed build the compiler is run as it is" $
        withScripts $ \dir ghc _ -> do
          base <- getEnvironment
          out <- lines <$> readCreateProcess (proc ghc ["--make", "A.hs"]){env = Just $ without base} ""
          out @?= ["--make", "A.hs"]
          doesFileExist (dir </> "stats.jobs") >>= (@?= False)
    , testCase "haddock writing documentation gets the threads and the area" $
        withScripts $ \dir _ haddock -> do
          writeFile (dir </> "args") "--html\n"
          let arg = '@' : dir </> "args"
          out <-
            run'
              dir
              haddock
              [("CABAL_TUNE_HADDOCK_JOBS", "--optghc=-j4"), ("CABAL_TUNE_HADDOCK_RTS", "-A32m")]
              [arg]
          take 4 out @?= [arg, "--optghc=-j4", "+RTS", "-A32m"]
    , testCase "haddock asked its version gets no threads" $
        withScripts $ \dir _ haddock -> do
          out <- run' dir haddock [("CABAL_TUNE_HADDOCK_JOBS", "--optghc=-j4")] ["--version"]
          take 2 out @?= ["--version", "+RTS"]
    ]
  where
    ours = ["CABAL_TUNE_STATS", "CABAL_TUNE_JOBS", "CABAL_TUNE_RTS", "CABAL_TUNE_HADDOCK_JOBS", "CABAL_TUNE_HADDOCK_RTS"]
    without = filter ((`notElem` ours) . fst)
    -- Run a script as a timed build does, and give the arguments the
    -- program in the compiler's place was handed.
    run' dir script vars args = do
      base <- getEnvironment
      let stats = ("CABAL_TUNE_STATS", dir </> "stats")
      lines <$> readCreateProcess (proc script args){env = Just $ stats : vars ++ without base} ""
    noted dir = do
      there <- doesFileExist $ dir </> "stats.jobs"
      if there then lines <$> readFile (dir </> "stats.jobs") else pure []
    withScripts act = withSystemTempDirectory "cabal-tune-test" $ \dir -> do
      createDirectory $ dir </> "stats"
      let echo = dir </> "echo-arguments"
          ghc = dir </> "ghc"
          haddock = dir </> "haddock"
      executable echo "#!/bin/sh\nfor a in \"$@\"; do printf '%s\\n' \"$a\"; done\n"
      executable ghc $ ghcScript echo
      executable haddock $ haddockScript echo
      act dir ghc haddock :: IO ()
    executable file text = do
      writeFile file text
      perms <- getPermissions file
      setPermissions file $ setOwnerExecutable True perms
