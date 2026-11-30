-- | A surface fitted to the times of builds, to say where a faster build
-- is likely to be.
module Tune.Fit
  ( Point
  , quadratic
  , design
  , candidates
  , next
  ) where

import Data.List (minimumBy, nub, sort)
import Data.Ord (comparing)

-- | Cabal's jobs and GHC's threads, and the seconds a build with them
-- took.
type Point = ((Int, Int), Double)

-- | The log of the time as a quadratic in the logs of the jobs and the
-- threads, fitted by least squares. Nothing with fewer than seven points,
-- one more than it has terms, or where the points don't pin it down.
--
-- Measured on one project, this predicted the builds it wasn't fitted to
-- within about 3%, both for the project's own packages and from an empty
-- store, though the two surfaces have quite different shapes.
quadratic :: [Point] -> Maybe ((Int, Int) -> Double)
quadratic points
  | length points < 7 = Nothing
  | otherwise = predict <$> solve normal
  where
    terms (j, t) = let (x, y) = (lg j, lg t) in [1, x, y, x * x, y * y, x * y]
    lg = logBase 2 . fromIntegral . max 1 :: Int -> Double
    rows = [(terms p, log s) | (p, s) <- points]
    -- The normal equations, each row with its right-hand side last.
    normal =
      [ [sum [fs !! a * fs !! b | (fs, _) <- rows] | b <- [0 .. 5]]
          ++ [sum [fs !! a * y | (fs, y) <- rows]]
      | a <- [0 .. 5]
      ]
    predict coefficients p = exp . sum $ zipWith (*) coefficients (terms p)

-- | Solve linear equations by elimination, each row with its right-hand
-- side last. Nothing where they have no one answer.
solve :: [[Double]] -> Maybe [Double]
solve = fmap back . eliminate
  where
    eliminate [] = Just []
    eliminate rows
      | abs (lead pivot) < 1e-9 = Nothing
      | otherwise = (pivot :) <$> eliminate (map (drop 1 . reduce) rest)
      where
        pivot = maximumOn (abs . lead) rows
        rest = dropFirst pivot rows
        reduce row = zipWith (\p r -> r - p * lead row / lead pivot) pivot row
    -- From the last equation up, each with the unknowns after its own
    -- already found.
    back = foldr (\row found -> (final row - sum (zipWith (*) (drop 1 row) found)) / lead row : found) []
    -- The first of a row, and its last.
    lead = sum . take 1
    final = lead . reverse
    maximumOn f = foldr1 $ \a b -> if f a >= f b then a else b
    dropFirst x xs = let (before, after) = break (== x) xs in before ++ drop 1 after

-- | Seven builds to fit the surface to at first, for a machine of so many
-- cores: jobs and threads each at a quarter of the cores, a half and all
-- of them, without the two of those nine that tell least. Fewer than
-- seven on a machine too small for three different numbers.
design :: Int -> [(Int, Int)]
design cores =
  nub
    [ (mid, mid)
    , (high, high)
    , (low, high)
    , (high, low)
    , (low, low)
    , (low, mid)
    , (mid, low)
    ]
  where
    low = max 1 $ cores `div` 4
    mid = max 1 $ cores `div` 2
    high = max 1 cores

-- | The numbers of jobs and of threads a search may try: the powers of
-- two and the numbers of the 'design', from half the least of those up to
-- the cores.
--
-- No lower, because the surface is only to be trusted near the builds it
-- was fitted to. Fitted to builds of 6 to 24 jobs that hardly differed
-- by the jobs, it expected one job to be fastest, which was slowest.
candidates :: Int -> [(Int, Int)]
candidates cores = [(j, t) | j <- levels, t <- levels]
  where
    own = concatMap (\(j, t) -> [j, t]) $ design cores
    least = max 1 $ minimum own `div` 2
    levels =
      sort . nub . filter (\n -> n >= least && n <= max 1 cores) $
        takeWhile (<= cores) (iterate (* 2) 1) ++ own

-- | Where to build next: of the candidates not yet built, the one the
-- surface expects to be fastest, if it expects that to beat the fastest
-- built so far by more than a share of its time.
next :: Double -> Int -> [Point] -> Maybe (Int, Int)
next share cores points = do
  predict <- quadratic points
  let untried = filter (`notElem` map fst points) $ candidates cores
      fastest = minimum $ map snd points
  if null untried
    then Nothing
    else
      let best = minimumBy (comparing predict) untried
       in if predict best < (1 - share) * fastest then Just best else Nothing
