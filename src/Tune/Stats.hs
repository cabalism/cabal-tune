-- | What GHC's runtime reports about one or more compiler processes.
module Tune.Stats
  ( Stats (..)
  , gcShare
  , readStats
  , readStatsDir
  ) where

import Control.Exception (IOException, try)
import Data.Maybe (catMaybes)
import System.Directory (listDirectory)
import System.FilePath ((</>))
import Text.Read (readMaybe)

-- | Times are elapsed seconds. Added together over the processes of a
-- build, they come to more than the build took when processes overlap.
data Stats = Stats
  { statMutator :: !Double
  -- ^ Time spent compiling.
  , statGc :: !Double
  -- ^ Time spent collecting garbage.
  , statCollections :: !Int
  , statPeakBytes :: !Integer
  -- ^ The most memory any one process held.
  , statProcesses :: !Int
  }
  deriving (Eq, Show)

instance Semigroup Stats where
  a <> b =
    Stats
      { statMutator = statMutator a + statMutator b
      , statGc = statGc a + statGc b
      , statCollections = statCollections a + statCollections b
      , statPeakBytes = statPeakBytes a `max` statPeakBytes b
      , statProcesses = statProcesses a + statProcesses b
      }

instance Monoid Stats where
  mempty = Stats 0 0 0 0 0

-- | The part of the compilers' time that went on garbage collection.
gcShare :: Stats -> Double
gcShare s
  | whole > 0 = statGc s / whole
  | otherwise = 0
  where
    whole = statGc s + statMutator s

-- | Read what @+RTS -tFILE --machine-readable@ wrote: the command line,
-- then a list of pairs in Haskell syntax.
readStats :: String -> Maybe Stats
readStats text = do
  pairs <- readMaybe . drop 1 . dropWhile (/= '\n') $ text :: Maybe [(String, String)]
  let field :: Read a => String -> Maybe a
      field name = readMaybe =<< lookup name pairs
  Stats
    <$> field "mut_wall_seconds"
    <*> field "GC_wall_seconds"
    <*> field "num_GCs"
    <*> field "max_mem_in_use_bytes"
    <*> pure 1

-- | Add up every statistics file in a directory. A file that can't be
-- read, such as one left by a compiler that was killed, is left out.
readStatsDir :: FilePath -> IO Stats
readStatsDir dir = do
  names <- listDirectory dir
  fmap (mconcat . catMaybes) . traverse (readOne . (dir </>)) $ names
  where
    readOne file =
      either (const Nothing) readStats
        <$> (try (readFile' file) :: IO (Either IOException String))
    readFile' file = do
      text <- readFile file
      length text `seq` pure text
