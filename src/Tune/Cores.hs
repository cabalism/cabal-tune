-- | How many cores a build can use.
module Tune.Cores
  ( usableCores
  , quota
  , quotaV1
  , ownGroup
  , ancestors
  ) where

import Control.Exception (IOException, try)
import Data.List (stripPrefix)
import Data.Maybe (catMaybes, listToMaybe, mapMaybe)
import GHC.Conc (getNumProcessors)
import System.FilePath (takeDirectory, (</>))
import System.IO (readFile')
import Text.Read (readMaybe)

-- | The cores this process may run on, or fewer if a control group allows
-- it less processor time than that, as a container's limit does.
--
-- The count from the runtime keeps to the cores a process is pinned to,
-- but not to a limit on its time: a container allowed two cores' worth
-- on a machine of 24 is told 24.
usableCores :: IO Int
usableCores = do
  cores <- getNumProcessors
  group <- maybe "/" id . (>>= ownGroup) <$> readMaybeFile "/proc/self/cgroup"
  second <- for (ancestors group) $ \dir ->
    (>>= quota) <$> readMaybeFile ("/sys/fs/cgroup" </> dropWhile (== '/') dir </> "cpu.max")
  first <-
    quotaV1
      <$> readMaybeFile "/sys/fs/cgroup/cpu/cpu.cfs_quota_us"
      <*> readMaybeFile "/sys/fs/cgroup/cpu/cpu.cfs_period_us"
  pure . max 1 . minimum $ cores : catMaybes (first : second)
  where
    for = flip traverse
    readMaybeFile file = either (const Nothing) Just <$> (try (readFile' file) :: IO (Either IOException String))

-- | The cores' worth of time a @cpu.max@ file allows, rounded up, if it
-- sets a limit: "200000 100000" is two, and "max 100000" is no limit.
quota :: String -> Maybe Int
quota said = case words said of
  [allowed, period] -> share <$> readMaybe allowed <*> readMaybe period
  _ -> Nothing

-- | The same from the two files of the first version of control groups,
-- where a quota of -1 is no limit.
quotaV1 :: Maybe String -> Maybe String -> Maybe Int
quotaV1 allowed period = do
  a <- readMaybe . filter (/= '\n') =<< allowed
  p <- readMaybe . filter (/= '\n') =<< period
  if a > 0 then Just $ share a p else Nothing

share :: Integer -> Integer -> Int
share allowed period
  | period <= 0 = maxBound
  | otherwise = fromIntegral $ (allowed + period - 1) `div` period

-- | The control group a process is in, from its @cgroup@ file, where the
-- second version has a line "0::/path".
ownGroup :: String -> Maybe FilePath
ownGroup = listToMaybe . mapMaybe (stripPrefix "0::") . lines

-- | A group and every group it is within, up to the root. A limit on any
-- of them holds for the process.
ancestors :: FilePath -> [FilePath]
ancestors dir
  | up == dir = [dir]
  | otherwise = dir : ancestors up
  where
    up = takeDirectory dir
