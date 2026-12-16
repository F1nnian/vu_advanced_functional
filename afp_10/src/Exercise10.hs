module Main where

import Control.Concurrent
import Control.Concurrent.Async
import Control.DeepSeq (force)
import Control.Monad
import Control.Parallel.Strategies
import qualified Data.ByteString.Char8 as BSC
import Data.List (partition)
import qualified Data.Map.Strict as M
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import System.Environment (getArgs)
import System.IO
import System.Random (getStdGen, randoms)
import Prelude hiding (lookup)
import qualified Prelude

{- main function selects between sort, numbers and cmap functionality -}

main = do
  numCores <- getNumCapabilities
  putStrLn $ "number of cores: " ++ show numCores
  args <- getArgs
  putStrLn $ "args: " ++ show args
  case args of
    ["sort", inputAlg, sortAlg] -> mainSort inputAlg sortAlg
    ["numbers", n] -> generateNumbers n
    ["cmap", n, m, t] -> mainCMapTest n m t
    _ -> error "unknown invocation, choose one of sort iAlg sAlg|numbers n|cmap numElemsPerThread costElem numThreads"

{- Algorithms from the lecture -}

sortFile = "numbers.txt"

generateNumbers :: String -> IO ()
generateNumbers num = do
  let n = (read num :: Int)
  numbers <- randomInts n <$> getStdGen
  writeFile sortFile $ unlines $ map show numbers
  where
    randomInts n g = (take n (randoms g) :: [Int])

seqInput = do
  input <- lines <$> readFile sortFile
  let numbers = force $ map read input
  return numbers

parListInput = do
  input <- lines <$> readFile sortFile
  let numbers = force $ (map read input `using` parList rseq)
  return numbers

inputAlgs :: [(String, IO [Int])]
inputAlgs =
  [ ("seqInput", seqInput),
    ("parListInput", parListInput),
    ("optimizedInput", optimizedInput)
  ]

qsortSeq :: (Ord a) => [a] -> [a]
qsortSeq (x : xs) =
  let (low, high) = partition (< x) xs
      sLow = qsortSeq low
      sHigh = qsortSeq high
   in sLow ++ [x] ++ sHigh
qsortSeq [] = []

spine (_ : xs) = spine xs
spine [] = ()

qsortPar :: (Ord a) => [a] -> [a]
qsortPar = qsortParMain (10 :: Int)

qsortParMain d xs
  | d == 0 = qsortSeq xs
qsortParMain d (x : xs) =
  let (low, high) = partition (< x) xs
   in runEval $ do
        sLow <- rpar $ qsortParMain (d - 1) low
        sHigh <- rpar $ qsortParMain (d - 1) high
        rseq $ spine sLow
        rseq $ spine sHigh
        return $ sLow ++ [x] ++ sHigh
qsortParMain _ [] = []

sortAlgs :: [(String, Int -> [Int] -> [Int])]
sortAlgs =
  [ ("qsortSeq", const qsortSeq),
    ("qsortPar", const qsortPar),
    ("hybridSort", hybridSort)
  ]

{- wrapper to invoke the various input readers and sorting algorithms -}

mainSort :: String -> String -> IO ()
mainSort inputAlgName sortAlgName = case Prelude.lookup inputAlgName inputAlgs of
  Nothing -> error $ "unknown input reader algorithm, choose " ++ show (map fst inputAlgs)
  Just inputAlg -> case Prelude.lookup sortAlgName sortAlgs of
    Nothing -> error $ "unknown sorting algorithm, choose " ++ show (map fst sortAlgs)
    Just sortAlg -> do
      start <- getCurrentTime
      numbers <- inputAlg
      putStrLn $ "We have " ++ show (length numbers) ++ " elements to sort."
      mid <- getCurrentTime
      putStrLn $ show (mid `diffUTCTime` start) ++ " for reading input phase"
      numCores <- getNumCapabilities
      let sorted = sortAlg numCores numbers
      putStrLn $ "Sorted all " ++ show (length sorted) ++ " elements."
      end <- getCurrentTime
      putStrLn $ show (end `diffUTCTime` mid) ++ " for sorting phase"
      putStrLn $ show (end `diffUTCTime` start) ++ " total time"

{- Task 1  -}

hybridSort :: (Ord a) => Int -> [a] -> [a]
hybridSort nc xs =
  let n = length xs `div` nc
      sortedChunks =
        map qsortSeq (splitList n xs)
          `using` parList
            ( \ys -> do
                rseq (spine ys)
                return ys
            )
   in foldr merge [] sortedChunks

splitList :: Int -> [a] -> [[a]]
splitList _ [] = []
splitList n xs
  | n <= 0 = [xs]
splitList n xs =
  let (chunk, rest) = splitAt n xs
   in chunk : splitList n rest

merge :: (Ord a) => [a] -> [a] -> [a]
merge [] ys = ys
merge xs [] = xs
merge (x : xs) (y : ys) =
  if x < y
    then x : merge xs (y : ys)
    else y : merge (x : xs) ys

{-
- qsortSeq 4 cores: 9.84s
- hybridSort 1 core: 9.54s
- qsortPar 4 cores: 6.03s
- hybridSort 4 cores: 4.08s

- dividing into nc equal chunks only spawns nc sparks and splits work evenly among the cores and therefore makes hybridSort faster
- on 1 core as fast as qsortSeq, showing that the sequential overhead of chunking and merging doesnt matter
- list traversal in splitList and merging remain sequential on the main thread, so speedup is not 4x
-}

{- Task 2 -}

optimizedInput :: IO [Int]
optimizedInput = do
  h <- openFile sortFile ReadMode
  (size :: Int) <- fromInteger <$> hFileSize h
  nc <- getNumCapabilities
  bs <- BSC.hGetContents h
  n <- return $ size `div` nc
  return $ linesPar n bs

splitBS :: Int -> BSC.ByteString -> [BSC.ByteString]
splitBS n bs
  | BSC.null bs = []
  | otherwise =
      let n' = computeN n
          (chunk, rest) = BSC.splitAt n' bs
       in chunk : splitBS n rest
  where
    len = BSC.length bs
    computeN idx
      | idx >= len = len
      | BSC.index bs idx == '\n' = idx + 1
      | otherwise = computeN (idx + 1)

linesPar :: Int -> BSC.ByteString -> [Int]
linesPar n bs =
  let chunks = splitBS n bs
      parsedChunks =
        map (map parseInt . BSC.lines) chunks
          `using` parList rdeepseq
   in concat parsedChunks

parseInt :: BSC.ByteString -> Int
parseInt s = case BSC.readInt s of
  Just (x, _) -> x
  Nothing -> error $ "Invalid integer in input: " ++ BSC.unpack s

{-
- seqInput 4 cores: 10.37s
- parListInput 1 core: 14.74s | 4 cores: 10.43s
- optimizedInput 1 core: 0.56s | 2 cores: 0.42s | 4 cores: 0.42s

- parListInput does not improve over seqInput because readFile and lines still run sequentially with heavy String/Char heap allocations, and spawning 5M sparks adds large overhead
- switching to strict ByteString and BSC.readInt removes String allocation, already giving a huge speedup on 1 core
- parallelizing BSC.lines and parseInt over nc chunks speeds up 2 cores, but plateaus at 4 cores because of sequential disk reading (BSC.hGetContents) and concat
-}

{- Task 3 -}

data CMap a b = CMap (MVar (M.Map a b))

empty :: IO (CMap a b)
empty = CMap <$> newMVar M.empty

-- note that the modified map is not returned
-- insert :: (Ord a) => CMap a b -> a -> b -> IO ()
-- insert (CMap m) k v = do
--   mp <- takeMVar m
--   putMVar m (M.insert k v mp)

-- countermeasures
insert :: (Ord a) => CMap a b -> a -> b -> IO ()
insert (CMap m) k v = do
  mp <- takeMVar m
  putMVar m $! M.insert k v mp

lookup :: (Ord a) => CMap a b -> a -> IO (Maybe b)
lookup (CMap m) k = do
  mp <- takeMVar m
  putMVar m mp
  return (M.lookup k mp)

{-     elems per thread, cost per element, number of threads
- cmap 1000 100000 100 (2 cores): 2.54s total / 1.63s elapsed | 29 MiB memory
- cmap 10000 1 500 lazy insert (2 cores): 33.92s total / 40.71s elapsed | 891 MiB memory
- cmap 10000 1 500 strict insert (2 cores): 28.52s total / 35.38s elapsed | 26 MiB memory

- in lookup, reading the immutable map snapshot from the MVar and immediately putting it back releases the lock early before performing the tree lookup (O(log n))
- for high element computation cost, forcing fx with seq before calling insert lets threads compute sums in parallel without holding the MVar -> clear speedup across 2 cores
- for many cheap elements, passing an unforced (M.insert k v mp) to putMVar only stores an unevaluated thunk -> great amount of nested thunks even though there are only 10,500 distinct keys -> inflates memory usage to 891 MiB
- countermeasure: forcing the map update to WHNF evaluates the update (O(log n)) immediately because Data.Map.Strict has a strict spine and WHNF-strict keys/values and inputs are already evaluated beforehand (fx `seq` ...), WHNF leaves the map completely evaluated (same effect as force, without traversing the whole map on every insert (O(n))) -> greatly reduced memory usage
- for cheap computation cost, elapsed time stays higher than total time because threads do almost no parallel work outside the critical section
-}

-- testing program
mainCMapTest n ms th = do
  let numElems = (read n :: Int)
  let numThreads = (read th :: Int)
  let m = (read ms :: Int)
  cmap <- empty
  -- each thread inserts numElems elements into the concurrent map,
  -- and the main thread waits on completion of all these insertions
  forConcurrently_
    [1 .. numThreads]
    ( \i -> do
        forM_
          [i .. i + numElems]
          (\x -> let fx = sum [i + x .. i + x + m] in fx `seq` insert cmap x fx)
    )
  -- afterwards, the main thread reads and prints some results
  firstEntries <- mapM (lookup cmap) [0 .. 10]
  putStrLn $ show firstEntries
