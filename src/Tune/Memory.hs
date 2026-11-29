-- | The memory a group of processes holds, sampled while they run.
--
-- GHC's own statistics give the most memory each compiler process held,
-- but not how much several held at the same moment, which is what a
-- machine has to have. For that we add up the resident memory of every
-- process in the build's process group, a few times a second, and keep
-- the largest sum. It needs @\/proc@, so Linux.
module Tune.Memory
  ( pageSize
  , withPeak
  , residentPages
  ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar
  ( newEmptyMVar
  , putMVar
  , takeMVar
  , tryReadMVar
  )
import Control.Exception (IOException, finally, try)
import Control.Monad (unless)
import Data.Char (isDigit)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Maybe (catMaybes, isJust)
import System.Directory (listDirectory)
import System.IO (readFile')
import System.Process (readProcess)
import Text.Read (readMaybe)

-- | The size in bytes of a page of memory, which is the unit @\/proc@
-- counts in.
pageSize :: IO Integer
pageSize = do
  said <- try $ readProcess "getconf" ["PAGESIZE"] "" :: IO (Either IOException String)
  pure $ case said of
    Right out | Just n <- readMaybe (filter isDigit out) -> n
    _ -> 4096

-- | Run an action, and say the most memory the processes of a group held
-- at once while it ran, or nothing where that can't be found out.
withPeak
  :: Integer
  -- ^ the page size
  -> Integer
  -- ^ the process group
  -> IO a
  -> IO (a, Maybe Integer)
withPeak page group act = do
  peak <- newIORef Nothing
  stop <- newEmptyMVar
  stopped <- newEmptyMVar
  let loop = do
        now <- sample page group
        modifyIORef' peak $ \before -> max before now
        asked <- isJust <$> tryReadMVar stop
        unless asked $ threadDelay 200000 >> loop
  _ <- forkIO $ loop `finally` putMVar stopped ()
  result <- act `finally` (putMVar stop () >> takeMVar stopped)
  (,) result <$> readIORef peak

-- | The resident memory in bytes of the processes in a group, now.
sample :: Integer -> Integer -> IO (Maybe Integer)
sample page group = do
  listed <- try $ listDirectory "/proc" :: IO (Either IOException [FilePath])
  case listed of
    Left _ -> pure Nothing
    Right entries -> do
      found <- traverse resident . filter (all isDigit) $ entries
      pure . Just . (* page) . sum . catMaybes $ found
  where
    -- A process can end between the listing and the read.
    resident pid = do
      read' <- try . readFile' $ "/proc/" ++ pid ++ "/stat" :: IO (Either IOException String)
      pure $ either (const Nothing) (residentPages group) read'

-- | The resident pages of a process, from its @stat@ file, if it is in
-- the group.
--
-- The fields are "pid (name) state parent group ...". The name can hold
-- spaces and brackets, so count from the last closing bracket: the group
-- is the third field after it and the resident pages the twenty-second.
residentPages :: Integer -> String -> Maybe Integer
residentPages group stat = case words . afterName $ stat of
  fields
    | (_ : _ : grp : _) <- fields
    , readMaybe grp == Just group
    , (rss : _) <- drop 21 fields ->
        readMaybe rss
  _ -> Nothing
  where
    afterName = reverse . takeWhile (/= ')') . reverse
