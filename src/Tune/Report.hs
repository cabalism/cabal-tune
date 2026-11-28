-- | What to tell the user about the builds.
module Tune.Report
  ( Row (..)
  , mean
  , spread
  , margin
  , choose
  , diagnosis
  , table
  , verdict
  , stanza
  , configFile
  , notes
  ) where

import Data.List (find, transpose)
import Data.Maybe (fromMaybe)
import Numeric (showFFloat)
import Text.PrettyPrint
  ( Doc
  , empty
  , hsep
  , nest
  , text
  , vcat
  , ($$)
  , (<+>)
  )
import Tune.Build (Area (..), GhcJobs (..), Run (..), areaFlag, areaLabel)
import Tune.Stats (Stats (..), gcShare)

-- | The builds made with one allocation area.
data Row = Row
  { rowArea :: Area
  , rowRuns :: [Run]
  }

mean :: [Double] -> Double
mean xs = sum xs / fromIntegral (length xs)

-- | The gap between the slowest and the fastest of some builds.
spread :: [Run] -> Double
spread runs = maximum times - minimum times
  where
    times = map runSeconds runs

seconds :: Row -> Double
seconds = mean . map runSeconds . rowRuns

-- | A difference smaller than this is taken for noise: the spread between
-- the first builds, or 2% of their time if that is more.
margin :: Row -> Double
margin base = spread (rowRuns base) `max` (0.02 * seconds base)

-- | The smallest area that beats the build as configured by more than the
-- margin and builds within the margin of the fastest, or the build as
-- configured if there is none. The others are in order of size.
choose :: Row -> [Row] -> Row
choose base rows = fromMaybe base . find good $ rows
  where
    best = minimum . map seconds $ base : rows
    good r =
      seconds r < seconds base - margin base
        && seconds r <= best + margin base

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
    [ text "The build took" <+> text (fixed 1 $ seconds row) <+> text "s."
    , hsep
        [ text "GHC spent"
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
    , text ""
    , text "A larger allocation area can save some of that garbage collection"
    , text "time, though how much depends on the machine and on how many"
    , text "modules GHC compiles at once. Run with --search to measure it."
    ]
  where
    s = average row

table :: [Row] -> Doc
table rows = vcat . map (text . trimEnd . unwords) . pad $ header : map cells rows
  where
    header = ["area", "build (s)", "GC (s)", "GC share", "collections", "largest process"]
    cells row =
      [ areaLabel $ rowArea row
      , range . map runSeconds . rowRuns $ row
      , fixed 1 $ statGc s
      , percent $ gcShare s
      , show $ statCollections s
      , megabytes $ statPeakBytes s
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

-- | Which area to use, and what it costs. The settings are shown, or if
-- they were written to a file, how to import it.
verdict :: Maybe FilePath -> Row -> [Row] -> Doc
verdict written base rows = case rowArea chosen of
  AsConfigured ->
    vcat
      [ text "No larger allocation area built faster by more than"
          <+> text (fixed 1 noise)
          <+> text "s, the difference"
      , text "taken for noise. Leave the setting as it is."
      ]
  area ->
    vcat
      [ hsep
          [ text "Use"
          , text (areaFlag area) <> text ":"
          , text (fixed 1 $ seconds chosen)
          , text "s against"
          , text (fixed 1 $ seconds base)
          , text "s as configured,"
          , text (percent $ 1 - seconds chosen / seconds base)
          , text "faster."
          ]
      , hsep
          [ text "The largest GHC process grows from"
          , text (megabytes . statPeakBytes . average $ base)
          , text "to"
          , text (megabytes . statPeakBytes . average $ chosen) <> text "."
          ]
      , larger
      , text ""
      , use area
      , text ""
      , text "cabal takes up a change to these options only when it next configures"
      , text "the packages, so run cabal clean first to see the effect."
      ]
  where
    chosen = choose base rows
    noise = margin base
    use area = case written of
      Nothing ->
        vcat
          [ text "To use it for this project on this machine, add to cabal.project.local:"
          , text ""
          , nest 2 $ stanza area
          ]
      Just file ->
        vcat
          [ text "Wrote" <+> (text file <> text ". To use it, add to cabal.project.local:")
          , text ""
          , nest 2 $ text "import:" <+> text file
          ]
    larger
      | any ((> seconds chosen - noise) . seconds) after =
          text "Larger areas were no faster by more than"
            <+> text (fixed 1 noise)
            <+> text "s."
      | otherwise = empty
    after = drop 1 . dropWhile ((/= rowArea chosen) . rowArea) $ rows

-- | The project setting for an allocation area.
stanza :: Area -> Doc
stanza area =
  text "program-options"
    $$ nest 2 (text "ghc-options: +RTS" <+> text (areaFlag area) <+> text "-RTS")

-- | A file of the settings, for a project file to import.
configFile :: Area -> Doc
configFile area =
  vcat
    [ text "-- Written by cabal-tune. Settings for this project on this machine."
    , text "-- Import it from cabal.project.local, and leave it out of version control."
    , stanza area
    ]

-- | Warnings about how the build ran GHC, each a way of asking for a
-- parallel build and getting less than was asked for.
notes :: Row -> Doc
notes (Row _ runs) = vcat . concatMap (\ls -> text "" : map text ls) $ found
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
      , "side by side but doesn't make GHC compile in parallel. For that, add"
      , "--semaphore, or -jN to ghc-options."
      ]
