module Main (main) where

import Control.Monad (replicateM)
import Data.List (stripPrefix)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import System.Directory
  ( doesFileExist
  , getCurrentDirectory
  , makeAbsolute
  )
import System.Environment (getArgs, lookupEnv)
import System.Exit (die)
import System.FilePath (takeDirectory, (</>))
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import Text.PrettyPrint (render, text, vcat)
import Text.Read (readMaybe)
import Tune.Build
  ( Area (..)
  , Run (..)
  , Setup (..)
  , areaLabel
  , findCompiler
  , measure
  , prepare
  )
import Tune.Report (Row (..), choose, configFile, diagnosis, margin, mean, notes, table, verdict)

data Opts = Opts
  { optSearch :: Bool
  , optRuns :: Maybe Int
  , optSizes :: Maybe [Int]
  , optGhc :: Maybe FilePath
  , optWork :: Maybe FilePath
  , optWrite :: Maybe FilePath
  , optArgs :: [String]
  }

usage :: String
usage =
  render . vcat . map text $
    [ "Usage: cabal-tune [OPTION...] [CABAL BUILD ARGUMENT...]"
    , ""
    , "Build a project from clean and report how much of the time GHC spent"
    , "collecting garbage. With --search, repeat the build with larger"
    , "allocation areas (GHC's -A setting) and say which to use."
    , ""
    , "  --search         try larger allocation areas"
    , "  --runs N         builds per area (default 1, or 2 with --search)"
    , "  --sizes A,B,...  areas to try, in megabytes, smallest first, and"
    , "                   try all of them (default 16,32,64,128,256, stopping"
    , "                   after a gain when two in a row are no faster)"
    , "  --with-ghc GHC   the compiler, if the one the project builds with"
    , "                   can't be found"
    , "  --work-dir DIR   where to build (default dist-newstyle/tune)"
    , "  --write[=FILE]   with --search, write the settings to a file to import"
    , "                   from cabal.project.local (default cabal.tune.config)"
    , "                   and don't print them"
    , ""
    , "Everything from the first argument that isn't one of these options is"
    , "passed to cabal build, so give the targets and the options you build"
    , "with, such as -O0 -j8 --ghc-options=-j8. The default target is all."
    ]

options :: [String] -> Either String Opts
options = go (Opts False Nothing Nothing Nothing Nothing Nothing [])
  where
    go o = \case
      "--search" : rest -> go o{optSearch = True} rest
      "--runs" : n : rest
        | Just k <- readMaybe n, k > 0 -> go o{optRuns = Just k} rest
        | otherwise -> Left $ "--runs wants a count, not " ++ n
      "--sizes" : s : rest
        | Just sizes <- traverse readMaybe (splitOn ',' s)
        , not (null sizes)
        , all (> 0) sizes ->
            go o{optSizes = Just sizes} rest
        | otherwise -> Left $ "--sizes wants megabytes such as 16,32,64, not " ++ s
      "--with-ghc" : g : rest -> go o{optGhc = Just g} rest
      "--work-dir" : d : rest -> go o{optWork = Just d} rest
      "--write" : rest -> go o{optWrite = Just "cabal.tune.config"} rest
      arg : rest
        | Just file <- stripPrefix "--write=" arg ->
            if null file
              then Left "--write= wants a file name"
              else go o{optWrite = Just file} rest
      ["--help"] -> Left usage
      "--" : rest -> Right o{optArgs = rest}
      rest -> Right o{optArgs = rest}

-- | Take cabal's option for the compiler out of its arguments.
withoutCompiler :: [String] -> (Maybe FilePath, [String])
withoutCompiler = \case
  [] -> (Nothing, [])
  flag : ghc : rest
    | flag `elem` ["-w", "--with-compiler", "--with-ghc"] ->
        (Just ghc, snd $ withoutCompiler rest)
  arg : rest
    | Just ghc <- attached arg -> (Just ghc, snd $ withoutCompiler rest)
    | otherwise -> (arg :) <$> withoutCompiler rest
  where
    attached arg =
      listToMaybe . filter (not . null) . mapMaybe (`stripPrefix` arg) $
        ["--with-compiler=", "--with-ghc=", "-w"]

splitOn :: Char -> String -> [String]
splitOn c s = case break (== c) s of
  (a, _ : rest) -> a : splitOn c rest
  (a, []) -> [a]

-- | The nearest directory at or above this one with a @cabal.project@,
-- or this one.
projectRoot :: FilePath -> IO FilePath
projectRoot start = go start
  where
    go dir = do
      found <- doesFileExist $ dir </> "cabal.project"
      let up = takeDirectory dir
      if
        | found -> pure dir
        | up == dir -> pure start
        | otherwise -> go up

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  -- cabal runs an external command as "cabal-tune tune ARGUMENT...".
  opts <- either die pure . options $ case args of
    "tune" : rest -> rest
    rest -> rest
  cabal <- fromMaybe "cabal" <$> lookupEnv "CABAL_EXTERNAL_CABAL_PATH"
  root <- projectRoot =<< getCurrentDirectory
  work <- makeAbsolute . fromMaybe (root </> "dist-newstyle" </> "tune") . optWork $ opts
  -- A compiler among cabal's arguments would take the place of our wrapper.
  let (theirs, rest) = withoutCompiler $ optArgs opts
      passed = if null rest then ["all"] else rest
      given = case optGhc opts of
        Nothing -> theirs
        ours -> ours
  ghc <- either die pure =<< findCompiler cabal work passed given
  let setup =
        Setup
          { setupCabal = cabal
          , setupGhc = ghc
          , setupWork = work
          , setupArgs = passed
          }
      runs = fromMaybe (if optSearch opts then 2 else 1) $ optRuns opts
  either die pure =<< prepare setup
  base <- row setup runs AsConfigured
  let note = notes base
  if optSearch opts
    then do
      rows <- case optSizes opts of
        Just sizes -> traverse (row setup runs . Megabytes) sizes
        Nothing -> climb setup runs base [16, 32, 64, 128, 256]
      -- Only when there is a setting to recommend. The file goes in the
      -- project's directory, so that the import can name it as it is.
      written <- case (optWrite opts, rowArea $ choose base rows) of
        (Just file, area@(Megabytes _)) -> do
          writeFile (root </> file) . (++ "\n") . render $ configFile area
          pure $ Just file
        _ -> pure Nothing
      putStrLn . render . vcat $
        [ text ""
        , table (base : rows)
        , text ""
        , verdict written base rows
        , note
        ]
    else putStrLn . render . vcat $ [text "", diagnosis base, note]

-- | Build with one area and say how it went.
row :: Setup -> Int -> Area -> IO Row
row setup runs area = do
  results <- replicateM runs $ either die pure =<< measure setup area
  putStrLn . unwords $
    (areaLabel area ++ ":") : [show1 (runSeconds r) ++ " s" | r <- results]
  pure $ Row area results
  where
    show1 x = show (fromIntegral (round (10 * x) :: Int) / 10 :: Double)

-- | Try larger areas. Once one has beaten the build as configured, stop
-- when two in a row fail to beat the fastest so far by more than the
-- margin. Before that, go on: small areas can be slower and large ones
-- faster.
climb :: Setup -> Int -> Row -> [Int] -> IO [Row]
climb setup runs base = go (seconds base) False (0 :: Int)
  where
    seconds = mean . map runSeconds . rowRuns
    go _ _ _ [] = pure []
    go best gained misses (size : sizes) = do
      r <- row setup runs $ Megabytes size
      let better = seconds r < best - margin base
          misses' = if better then 0 else misses + 1
      if (gained || better) && misses' >= 2
        then pure [r]
        else (r :) <$> go (best `min` seconds r) (gained || better) misses' sizes
