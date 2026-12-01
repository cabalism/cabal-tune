-- | What to tell the user about the builds.
module Tune.Report
  ( Row (..)
  , rowArea
  , seconds
  , peak
  , mean
  , noise
  , deviation
  , threshold
  , beats
  , choose
  , lighter
  , contenders
  , undecided
  , frontier
  , marked
  , fits
  , diagnosis
  , rebuildSplit
  , table
  , verdict
  , stanza
  , stanzaFor
  , configFile
  , guarded
  , notes
  , refusals
  , replSummary
  ) where

import Data.Char (isSpace)
import Data.List (isPrefixOf, sortOn, transpose)
import Data.Maybe (fromMaybe, isNothing, listToMaybe)
import Numeric (showFFloat)
import Text.PrettyPrint
  ( Doc
  , empty
  , hsep
  , nest
  , render
  , text
  , vcat
  , ($$)
  , (<+>)
  )
import Tune.Build
  ( Area (..)
  , Code (..)
  , Config (..)
  , GhcJobs (..)
  , Linker (..)
  , Parallel (..)
  , Run (..)
  , Scenario (..)
  , areaFlag
  , configLabel
  )
import Tune.Stats (Stats (..), gcShare)

-- | The builds made with one configuration.
data Row = Row
  { rowConfig :: Config
  , rowRuns :: [Run]
  }

rowArea :: Row -> Area
rowArea = configArea . rowConfig

-- | The most memory any of a row's builds held at once, if we could tell
-- for all of them.
peak :: Row -> Maybe Integer
peak = fmap maximum . traverse runPeak . rowRuns

mean :: [Double] -> Double
mean xs = sum xs / fromIntegral (length xs)

-- | How long a row's builds took, on average.
seconds :: Row -> Double
seconds = mean . map runSeconds . rowRuns

-- | The standard deviation, in seconds, of builds with the same settings:
-- pooled over the rows that have more than one build, and zero if none
-- has.
--
-- In seconds and not as a share of the time: measured over repeated
-- builds, a 30 s build and a 74 s build of the same packages both varied
-- by about 0.2 s.
noise :: [Row] -> Double
noise rows
  | freedom == 0 = 0
  | otherwise = sqrt $ sum squares / fromIntegral freedom
  where
    repeated = [map runSeconds runs | Row _ runs <- rows, length runs > 1]
    freedom = sum [length times - 1 | times <- repeated]
    squares = [(t - mean times) ^ (2 :: Int) | times <- repeated, t <- times]

-- | The noise for choosing among what a search tried. From the settings
-- tried, where any were built more than once, and otherwise from the
-- builds as configured. Those are the first and the last builds of a
-- search, so the gap between them holds whatever changed on the machine
-- in between as well, and the first is often the slower for coming to
-- cold caches.
deviation :: Row -> [Row] -> Double
deviation base rows
  | any ((> 1) . length . rowRuns) rows = noise rows
  | otherwise = noise [base]

-- | The least difference in seconds between two rows that is taken for
-- real: two standard deviations of the difference between their means,
-- or 2% of the slower's time if that is more. The first asks whether the
-- difference is there at all and the second whether it is worth having.
threshold :: Double -> Row -> Row -> Double
threshold varying a b =
  (2 * varying * sqrt (1 / builds a + 1 / builds b))
    `max` (0.02 * max (seconds a) (seconds b))
  where
    builds = fromIntegral . length . rowRuns

-- | Whether the first row's builds were faster than the second's by more
-- than the noise allows for.
beats :: Double -> Row -> Row -> Bool
beats varying a b = seconds b - seconds a > threshold varying a b

-- | Of the rows that fit in the memory allowed, beat the build as
-- configured and aren't beaten by the fastest, the one that holds the
-- least memory, or the earliest of them where memory isn't known. The
-- build as configured if there is none.
choose :: Maybe Integer -> Row -> [Row] -> Row
choose budget base rows =
  fromMaybe base . listToMaybe . sortOn (fromMaybe 0 . peak) . filter good $ rows
  where
    best = minimumOn seconds $ base : filter (fits budget) rows
    good r =
      fits budget r
        && beats varying r base
        && not (beats varying best r)
    varying = deviation base rows
    minimumOn f = foldr1 $ \a b -> if f a <= f b then a else b

-- | Settings that hold a good deal less memory than those chosen for
-- little more time, if there are any: of the rows that fit in the memory
-- allowed, beat the build as configured, take no more than 5% longer than
-- the chosen row and hold at most four fifths of its memory, the one that
-- holds the least.
--
-- The choice keeps to the noise of the fastest, and a row just outside
-- it can cost far less memory. This is that row.
lighter :: Maybe Integer -> Row -> [Row] -> Maybe Row
lighter budget base rows = do
  most <- peak chosen
  let good r =
        fits budget r
          && beats (deviation base rows) r base
          && seconds r <= 1.05 * seconds chosen
          && maybe False (\held -> 5 * held <= 4 * most) (peak r)
  listToMaybe . sortOn (fromMaybe 0 . peak) . filter good $ rows
  where
    chosen = choose budget base rows

-- | The settings worth building once more before choosing: of the rows
-- built only once that fit in the memory allowed and are faster than the
-- build as configured, the three fastest within 5% of the fastest. The
-- choice is among these, and a second build of each says how much builds
-- with the same settings vary.
contenders :: Maybe Integer -> Row -> [Row] -> [Config]
contenders budget base rows =
  map rowConfig . take 3 . sortOn seconds $
    [ r
    | r <- fitting
    , length (rowRuns r) == 1
    , seconds r < seconds base
    , seconds r <= 1.05 * fastest
    ]
  where
    fitting = filter (fits budget) rows
    fastest = minimum . map seconds $ fitting

-- | The fastest of the rows, where a search can't yet say whether it is
-- faster than the build as configured: it took at least 2% less time,
-- but not by more than the noise allows, so nothing is chosen. More
-- builds of the two would settle it either way.
--
-- This is the test of whether to build again that doesn't depend on the
-- machine. How long a build must be for one timing of it to do differs
-- from one machine to the next, with how much its builds vary.
undecided :: Maybe Integer -> Row -> [Row] -> Maybe Row
undecided budget base rows = case sortOn seconds $ filter (fits budget) rows of
  fastest : _
    | rowConfig (choose budget base rows) == rowConfig base
    , seconds fastest < 0.98 * seconds base ->
        Just fastest
  _ -> Nothing

-- | Whether a row's builds kept within the memory allowed.
fits :: Maybe Integer -> Row -> Bool
fits budget r = fromMaybe True $ (<=) <$> peak r <*> budget

fixed :: Int -> Double -> String
fixed places x = showFFloat (Just places) x ""

percent :: Double -> String
percent x = fixed 0 (100 * x) ++ "%"

megabytes :: Integer -> String
megabytes bytes
  | mb >= 1024 = fixed 1 (mb / 1024) ++ " GB"
  | otherwise = fixed 0 mb ++ " MB"
  where
    mb = fromIntegral bytes / (1024 * 1024) :: Double

-- | The statistics of a row's builds, averaged.
average :: Row -> Stats
average (Row _ runs) =
  Stats
    { statMutator = mean . map statMutator $ stats
    , statGc = mean . map statGc $ stats
    , statCollections = round . mean . map (fromIntegral . statCollections) $ stats
    , statPeakBytes = maximum . map statPeakBytes $ stats
    , statProcesses = maximum . map statProcesses $ stats
    }
  where
    stats = map runStats runs

-- | What one build as configured says about garbage collection.
diagnosis :: Row -> Doc
diagnosis row =
  vcat
    [ text what <+> text "took" <+> text (fixed 1 $ seconds row) <+> text "s."
    , hsep
        [ text who <+> text "spent"
        , text (fixed 1 $ statGc s)
        , text "s collecting garbage,"
        , text (percent $ gcShare s)
        , text "of the"
        , text (fixed 1 $ statGc s + statMutator s)
        , text "s its"
        , text (show $ statProcesses s)
        , text "processes ran for."
        ]
    , text "The largest process held" <+> (text (megabytes $ statPeakBytes s) <> text ".")
    , maybe
        empty
        (\most -> text "All its processes held" <+> text (megabytes most) <+> text "at once at most.")
        (peak row)
    , text ""
    , text "A larger allocation area can save some of that garbage collection"
    , text "time, though how much depends on the machine and on how many"
    , text "modules GHC compiles at once. Run with --search to measure it."
    ]
  where
    s = average row
    (what, who) = case configScenario $ rowConfig row of
      Build -> ("The build", "GHC")
      Rebuild -> ("The rebuild", "GHC")
      Haddock -> ("The haddock run", "Haddock and GHC")
      Repl -> ("Starting the repl", "GHC")

-- | The settings that no others were both faster than and held less
-- memory than: the trade-offs worth choosing among. None where the memory
-- of some row isn't known.
frontier :: [Row] -> [Config]
frontier rows = case traverse peak rows of
  Nothing -> []
  Just _ -> [rowConfig r | r <- rows, not $ any (`dominates` r) rows]
  where
    a `dominates` b =
      seconds a <= seconds b
        && peak a <= peak b
        && (seconds a < seconds b || peak a < peak b)

-- | Where the time of a rebuild after an edit to one module goes, from
-- three rebuilds that each have one more thing to do than the last: find
-- everything up to date, link the executables, compile the module.
rebuildSplit :: String -> Row -> Row -> Row -> Doc
rebuildSplit name checked relinked edited =
  vcat
    [ text "A rebuild after an edit to" <+> text name <+> text "took" <+> text (fixed 1 $ seconds edited) <+> text "s:"
    , nest 2 . vcat $
        [ part (seconds checked) "for cabal and GHC to find what is up to date"
        , part (seconds relinked - seconds checked) "linking"
        , part (seconds edited - seconds relinked) "compiling the module"
        ]
    , text ""
    , text "The first two are the same after any edit, and no number of jobs or size"
    , text "of area takes much off them. Another linker can shorten the linking: run"
    , text "with --rebuild --search to try those installed."
    ]
  where
    part secs what = text (fixed 1 $ max 0 secs) <+> text "s" <+> text what

table :: [Row] -> Doc
table = tableWith []

-- | The table with a star against each of the settings on the 'frontier',
-- and a line to say what the star means.
marked :: [Row] -> Doc
marked rows = case frontier rows of
  [] -> table rows
  best ->
    vcat
      [ tableWith best rows
      , text ""
      , text "* no other settings were both faster and held less memory at once."
      ]

tableWith :: [Config] -> [Row] -> Doc
tableWith starred rows = vcat . map (text . trimEnd . unwords) . pad $ header : map cells rows
  where
    header = ["settings", "time (s)", "GC (s)", "GC share", "largest process", "most at once"]
    cells row =
      [ configLabel (rowConfig row) ++ (if rowConfig row `elem` starred then " *" else "")
      , range . map runSeconds . rowRuns $ row
      , fixed 1 $ statGc s
      , percent $ gcShare s
      , megabytes $ statPeakBytes s
      , maybe "-" megabytes $ peak row
      ]
      where
        s = average row
    range xs
      | fixed 1 lo == fixed 1 hi = fixed 1 lo
      | otherwise = fixed 1 lo ++ "-" ++ fixed 1 hi
      where
        lo = minimum xs
        hi = maximum xs
    pad table' =
      [ [c ++ replicate (w - length c + 2) ' ' | (c, w) <- zip r widths]
      | r <- table'
      ]
      where
        widths = map (maximum . map length) . transpose $ table'
    trimEnd = reverse . dropWhile (== ' ') . reverse

-- | Which settings to use, and what they cost. The settings are shown, or
-- if they were written to a file, how to import it.
verdict
  :: Bool
  -- ^ whether the builds were from an empty store, so that the settings
  -- are for every package
  -> Maybe String
  -- ^ the compiler's version, to put the settings under a condition on
  -> Maybe FilePath
  -- ^ the file the settings were written to
  -> Maybe Integer
  -- ^ the memory allowed
  -> Row
  -> [Row]
  -> Doc
verdict everything compiler written budget base rows
  | rowConfig chosen == rowConfig base =
      vcat
        [ text "Nothing tried was faster than the settings as configured by more than"
        , text (fixed (if least < 1 then 2 else 1) least)
            <+> text "s, the difference taken for noise. Leave the settings as they are."
        , overBudget
        ]
  | otherwise =
      vcat
        [ text "Use" <+> (text (configLabel config) <> text ":")
        , nest 2 . hsep $
            [ text (fixed 1 $ seconds chosen)
            , text "s against"
            , text (fixed 1 $ seconds base)
            , text "s as configured,"
            , text (percent $ 1 - seconds chosen / seconds base)
            , text "faster."
            ]
        , nest 2 . hsep $
            [ text "The largest process grows from"
            , text (megabytes . statPeakBytes . average $ base)
            , text "to"
            , text (megabytes . statPeakBytes . average $ chosen) <> text "."
            ]
        , nest 2 atOnce
        , overBudget
        , text ""
        , use
        , otherLinker
        , maybe empty (\row -> text "" $$ instead row) (lighter budget base rows)
        , text ""
        , afterwards
        ]
  where
    chosen = choose budget base rows
    config = rowConfig chosen
    -- Against the fastest of what was tried.
    least = case sortOn seconds $ filter (fits budget) rows of
      fastest : _ -> threshold (deviation base rows) fastest base
      [] -> threshold (noise [base]) base base
    atOnce = case (peak base, peak chosen) of
      (Just before, Just after) ->
        hsep
          [ text "The most memory held at once goes from"
          , text (megabytes before)
          , text "to"
          , text (megabytes after) <> text "."
          ]
      _ -> empty
    -- Settings that cost less memory, with what they give up.
    instead row =
      vcat
        [ text "Or, to hold less memory, use" <+> (text (configLabel $ rowConfig row) <> text ":")
        , nest 2 . hsep $
            [ text (fixed 1 $ seconds row)
            , text "s,"
            , text (percent $ seconds row / seconds chosen - 1)
            , text "slower,"
            , maybe empty saving ((,) <$> peak chosen <*> peak row)
            ]
        , nest 2 . settings $ rowConfig row
        ]
    saving (most, held) =
      hsep
        [ text "holding"
        , text (megabytes held)
        , text "at once,"
        , text (megabytes $ most - held)
        , text "less."
        ]
    overBudget = case budget of
      Just allowed
        | any (not . fits budget) rows ->
            vcat
              [ text "Settings that held more than"
                  <+> text (megabytes allowed)
                  <+> text "at once were left out."
              , if fits budget base
                  then empty
                  else
                    text "As configured it holds more than that itself,"
                      <+> (text (maybe "" megabytes $ peak base) <> text ".")
              ]
      _ -> empty
    use = case written of
      _
        | configScenario config == Repl ->
            vcat
              [ text "To use it, start the repl with:"
              , text ""
              , nest 2 $ stanza config
              , text ""
              , text "A project file has no setting for the repl alone. Options for GHC in"
              , text "one reach the repl as well as the build, so if the settings from a"
              , text "search of the build are in ghc-options there, the repl has those."
              ]
      Nothing ->
        vcat
          [ text $
              if everything
                then "To use it for a build of this project from an empty store, on this machine:"
                else "To use it for this project on this machine, add to cabal.project.local:"
          , text ""
          , nest 2 $ settings config
          , condition
          , reach
          , if everything then empty else elsewhere
          ]
      Just file ->
        vcat
          [ text "Wrote" <+> (text file <> text ". To use it, add to cabal.project.local:")
          , text ""
          , nest 2 $ text "import:" <+> text file
          , text ""
          , overwritten "the import"
          ]
    otherLinker = case configLinker config of
      Linker name ->
        vcat
          [ text ""
          , text "This links executables with" <+> text name <+> text "in place of GHC's usual linker."
          ]
      UsualLinker -> empty
    -- The other way to keep the settings, and what can lose them.
    elsewhere =
      vcat
        [ text ""
        , text "Or run again with --write to have them in a file of their own, for"
        , text "cabal.project.local to import."
        , text ""
        , overwritten "these"
        ]
    -- What cabal configure does to the file the settings go in.
    overwritten what =
      vcat
        [ text "cabal configure writes cabal.project.local afresh and keeps the old one"
        , text "as cabal.project.local~, so put" <+> text what <+> text "back after running it."
        ]
    -- The repl's are a command line, with no condition to put them under.
    settings c
      | configScenario c == Repl = stanza c
      | otherwise = guarded compiler $ stanzaFor everything c
    reach
      | everything =
          vcat
            [ text ""
            , text "WARNING: these are for a build from an empty store, as in CI, and not"
            , text "for everyday builds. Don't put them beside the settings from a search"
            , text "without --empty-store. Those go under program-options and these under"
            , text "package *, which reaches the project's own packages as well as what it"
            , text "depends on, so with both the project's packages get two lots of"
            , text "options for GHC and the later wins. Keep these in the project file"
            , text "that the build in CI uses, or on its command line."
            ]
      | otherwise = empty
    condition = case compiler of
      Just version ->
        vcat
          [ text ""
          , text "The condition keeps these to GHC" <+> (text version <> text ", which they were found for.")
          ]
      Nothing -> empty
    afterwards = case (configScenario config, configParallel config) of
      (Haddock, _) -> empty
      (Repl, _) -> empty
      (_, AsGiven) -> sticks
      (_, _) ->
        vcat
          [ sticks
          , text "Leave -j, --semaphore and -j in ghc-options out of your own build"
          , text "command: what is on the command line overrides these."
          ]
    sticks =
      vcat
        [ text "cabal takes up a change to the options for GHC only when it next"
        , text "configures the packages, so run cabal clean first to see the effect."
        ]

-- | The project settings for a configuration.
stanza :: Config -> Doc
stanza (Config Repl parallel area code _) =
  hsep $ text "cabal repl" : map (text . ("--repl-options=" ++)) (objects ++ threads ++ runtime)
  where
    objects = ["-fobject-code" | code /= Source]
    threads = case parallel of
      AsGiven -> []
      Semaphore n -> ["-j" ++ show n]
      Threads n -> ["-j" ++ show n]
      Split _ t -> ["-j" ++ show t]
    runtime = case area of
      AsConfigured -> []
      Megabytes _ -> ["\"+RTS " ++ areaFlag area ++ " -RTS\""]
stanza config = stanzaFor False config

-- | The project settings for a configuration, for the project's own
-- packages or, where the build is one from an empty store, for every
-- package. The jobs and the area then go under @package *@, which
-- reaches what the project depends on and doesn't change the identity of
-- those packages in the store. The linker stays with the project's own,
-- as an option cabal might count in that identity.
stanzaFor :: Bool -> Config -> Doc
stanzaFor _ config@(Config Repl _ _ _ _) = stanza config
stanzaFor everything (Config scenario parallel area _ linker) = vcat $ cabal ++ program
  where
    building = scenario `elem` [Build, Rebuild]
    cabal = case parallel of
      Semaphore n | building -> [jobs n, text "semaphore: True"]
      Threads n | building -> [jobs n]
      Split j _ | building -> [jobs j]
      _ -> []
    jobs n = text "jobs:" <+> text (show n)
    program
      | everything && building =
          under "package *" (threads ++ runtime) ++ under "program-options" link
      | otherwise = under "program-options" $ threads ++ link ++ runtime
    under heading = \case
      [] -> []
      options -> [text heading $$ nest 2 (text field <+> hsep options)]
    field = case scenario of
      Haddock -> "haddock-options:"
      _ -> "ghc-options:"
    threads = case (scenario, parallel) of
      (Haddock, Threads n) -> [text $ "--optghc=-j" ++ show n]
      (Haddock, Semaphore n) -> [text $ "--optghc=-j" ++ show n]
      (_, Threads n) | building -> [text $ "-j" ++ show n]
      (Haddock, Split _ t) -> [text $ "--optghc=-j" ++ show t]
      (_, Split _ t) | building -> [text $ "-j" ++ show t]
      _ -> []
    link = case linker of
      Linker name | building -> [text $ "-optl-fuse-ld=" ++ name]
      _ -> []
    runtime = case area of
      AsConfigured -> []
      Megabytes _ -> [text "+RTS", text (areaFlag area), text "-RTS"]

-- | Settings under a condition on the compiler, so that they apply only
-- with the compiler they were found for: what suits one can be far from
-- what suits another. As they are where there is no compiler to name,
-- which is with a cabal older than 3.8, that has no conditions.
guarded :: Maybe String -> Doc -> Doc
guarded compiler settings = case compiler of
  Just version -> text ("if impl(ghc == " ++ version ++ ")") $$ nest 2 settings
  Nothing -> settings

-- | A file of the settings, for a project file to import. It has a part
-- for the build and a part for haddock for each compiler searched with,
-- each under a line that names it and under a condition on that compiler.
-- Given what the file holds now, this replaces the part for the
-- configuration's own scenario and compiler and keeps the others. Nothing
-- if the file holds something we didn't write.
--
-- A part that names no compiler applies with every compiler, so it gives
-- way to one that does, and where there is no compiler to name the part
-- written takes the place of all those of its scenario.
configFile :: Maybe String -> Maybe String -> Config -> Maybe String
configFile compiler existing config = case existing of
  Nothing -> Just $ assemble []
  Just old
    | take 1 (lines old) == take 1 heading -> Just . assemble . parts . drop (length heading) . lines $ old
    | otherwise -> Nothing
  where
    heading =
      [ "-- Written by cabal-tune. Settings for this project on this machine."
      , "-- Import it from cabal.project.local, and leave it out of version control."
      ]
    prefix = "-- cabal-tune: "
    word = \case
      Haddock -> "haddock"
      _ -> "build"
    ours = word $ configScenario config
    mark = prefix ++ ours ++ maybe "" (" ghc-" ++) compiler
    -- The scenario a line that names a part is of.
    scenarioOf = take 1 . words . drop (length prefix)
    isMark = isPrefixOf prefix
    -- Each part's naming line and its lines. Lines before any such line
    -- are from a version that wrote only the build's settings.
    parts ls = case break isMark ls of
      (before, rest) -> [(prefix ++ "build", before) | not (null before)] ++ markedParts rest
    markedParts = \case
      [] -> []
      m : rest ->
        let (body, more) = break isMark rest
         in (m, body) : markedParts more
    -- Whether a part gives way to the one being written.
    replaced m =
      m == mark
        || (scenarioOf m == [ours] && (isNothing compiler || m == prefix ++ ours))
    assemble kept =
      unlines $
        heading
          ++ concat
            [ m : body
            | which <- ["build", "haddock"]
            , (m, body) <-
                [part | part@(m', _) <- kept, scenarioOf m' == [which], not (replaced m')]
                  ++ [(mark, lines . render . guarded compiler $ stanza config) | which == ours]
            ]

-- | Warnings about how the build ran GHC, each a way of asking for a
-- parallel build and getting less than was asked for.
notes :: Row -> Doc
notes (Row config runs)
  | configScenario config /= Build = empty
  | otherwise = vcat . concatMap (\ls -> text "" : map text ls) $ found
  where
    jobs = concatMap runJobs runs
    refused = any runSemaphoreRefused runs
    found =
      [mismatch | refused]
        ++ [overridden | SemaphoreOverridden `elem` jobs]
        ++ [serial | not refused, not (null jobs), all (== OneAtATime) jobs]
    mismatch =
      [ "Note: --semaphore had no effect on this build. This cabal and this GHC"
      , "speak different versions of the semaphore protocol, so GHC compiled one"
      , "module at a time, as with -jN alone. cabal speaks version 2 from 3.18,"
      , "and a GHC that does has a \"Semaphore version\" line in ghc --info."
      , "Unless the two agree, drop --semaphore and give GHC threads of its own"
      , "with -jN in ghc-options."
      ]
    overridden =
      [ "Note: --semaphore had no effect on this build. GHC was given both the"
      , "semaphore and -jN from ghc-options, and obeys the later, which is -jN."
      , "Each GHC ran its own threads, outside cabal's count of jobs. Use one or"
      , "the other."
      ]
    serial =
      [ "Note: GHC compiled one module at a time. cabal's -jN builds packages"
      , "side by side but doesn't make GHC compile in parallel. For that, give"
      , "GHC threads of its own with -jN in ghc-options, or add --semaphore,"
      , "which needs cabal 3.12 and GHC 9.8 or later."
      ]

-- | A warning when the settings a search tried with the semaphore built
-- no faster for it, because cabal and GHC don't speak the same version of
-- its protocol. Nothing when the build as configured has the same
-- warning already.
refusals :: Row -> [Row] -> Doc
refusals base rows
  | any runSemaphoreRefused (rowRuns base) = empty
  | any (any runSemaphoreRefused . rowRuns) rows =
      vcat . map text $
        [ ""
        , "Note: --semaphore had no effect in the builds that tried it. This cabal"
        , "and this GHC speak different versions of the semaphore protocol, so in"
        , "those GHC compiled one module at a time, as with -jN alone. cabal speaks"
        , "version 2 from 3.18, and a GHC that does has a \"Semaphore version\" line"
        , "in ghc --info."
        ]
  | otherwise = empty

-- | The two ways to run the repl side by side: loading from source at
-- every start, and keeping object code. Each is given the settings its
-- own search chose.
replSummary
  :: FilePath
  -- ^ the project's directory
  -> Maybe Integer
  -- ^ the memory allowed
  -> (Row, [Row])
  -- ^ from source: as configured, and what was tried
  -> (Row, [Row])
  -- ^ the first start with object code, likewise
  -> [Row]
  -- ^ later starts with object code
  -> Doc
replSummary root budget (source, sources) (first, firsts) laters =
  vcat
    [ text "Two ways to run the repl:"
    , text ""
    , text "1. Loading from source at every start,"
        <+> text (fixed 1 $ seconds bestSource)
        <+> text "s each time"
        <+> (was source bestSource <> text ":")
    , text ""
    , nest 5 . stanza $ rowConfig bestSource
    , text ""
    , nest 3 $ dotGhci bestSource sources
    , text ""
    , text "2. Keeping object code,"
        <+> text (fixed 1 $ seconds bestFirst)
        <+> text "s the first time"
        <+> was first bestFirst
        <+> text "and"
        <+> (text later <> text " s after that:")
    , text ""
    , nest 5 . stanza $ rowConfig bestFirst
    , text ""
    , nest 3 $ dotGhci bestFirst firsts
    , text ""
    , agree
    , text "With object code only the modules edited, and any that then need it,"
    , text "are compiled again at the next start or :reload, but compiling one takes"
    , text "longer than loading it from source would."
    ]
  where
    -- The part of the settings that a .ghci file can hold, and how long
    -- that took if it was tried: the threads and the object code, but not
    -- the area, which GHCi won't take once it has started.
    dotGhci best rows = case configParallel $ rowConfig best of
      AsGiven -> empty
      parallel ->
        vcat
          [ text "To have it without the options, put this in a file named .ghci where"
          , text "GHCi starts: the package's directory, or the project's for a multi-repl"
          , text "of several targets. It can't set the area" <> took <> text ":"
          , text ""
          , nest 2 . vcat . map text $ commands
          , beside
          ]
        where
          -- cabal splits repl-options at spaces, with no way to quote one.
          beside
            | any isSpace root =
                vcat
                  [ text "One such file beside the project can't be named at each start: the"
                  , text "project's path has a space in it, which --repl-options can't carry."
                  ]
            | otherwise =
                vcat
                  [ text "Or keep one such file beside the project and name it at each start:"
                  , text ""
                  , nest 2 . text $ "cabal repl --repl-options=-ghci-script=" ++ root ++ "/.ghci"
                  ]
          commands =
            [":set -fobject-code" | configCode (rowConfig best) /= Source]
              ++ [":set -j" ++ show n | n <- threads parallel]
          threads = \case
            Threads n -> [n]
            Semaphore n -> [n]
            Split _ t -> [t]
            AsGiven -> []
          bare = [r | r <- rows, configParallel (rowConfig r) == parallel, rowArea r == AsConfigured]
          took = case bare of
            r : _
              | rowArea best == AsConfigured -> empty
              | otherwise -> text ", and without it took" <+> text (fixed 1 $ seconds r) <+> text "s"
            [] -> empty
    -- What it took as configured, when the settings chosen are others.
    was base chosen
      | rowConfig base == rowConfig chosen = empty
      | otherwise = text ("(" ++ fixed 1 (seconds base)) <+> text "s as configured)"
    bestSource = choose budget source sources
    bestFirst = choose budget first firsts
    later = case laters of
      [] -> "?"
      rows -> fixed 1 . minimum . map seconds $ rows
    settings r = (configParallel $ rowConfig r, configArea $ rowConfig r)
    agree
      | settings bestSource == settings bestFirst =
          text "The same threads and area suit both."
      | otherwise =
          text "The two were fastest with different threads or areas, as shown."
