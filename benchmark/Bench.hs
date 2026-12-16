{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}

-- free-alacarte --- performance trade-offs of the free monad representation
--
-- SPDX-License-Identifier: MIT
-- Copyright © Josep Bigorra <jjbigorra@gmail.com>

module Main (main) where

import Control.Exception (evaluate)
import Control.Monad (replicateM, replicateM_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Free.AlaCarte
import GHC.Stats (RTSStats (..), getRTSStats)
import System.CPUTime (getCPUTime)
import System.Environment (getArgs)
import System.IO (hFlush, stdout)
import Text.Printf (printf)
import Text.Read (readMaybe)

-- ---------------------------------------------------------------------------
-- A counter effect, and the same work written directly
-- ---------------------------------------------------------------------------

data Counter a
  = ReadCounter (Int -> a)
  | AddCounter Int a
  deriving (Functor)

-- | Build a program of @n@ increments followed by a read.
counterProgram :: Int -> Free Counter Int
counterProgram n = replicateM_ n (liftF (AddCounter 1 ())) >> liftF (ReadCounter id)

-- | Run the counter purely by threading its state through 'foldFree'.
runCounter :: Free Counter a -> (Int, a)
runCounter program = foldFree (\x s -> (s, x)) step program 0
  where
    step = \case
      ReadCounter next -> \s -> next s s
      AddCounter n next -> \s -> next (s + n)

forceCounter :: (Int, Int) -> Int
forceCounter (state, result) = state + result

-- | The direct pure baseline: the same number of strict increments.
directPure :: Int -> Int
directPure n = go n 0
  where
    go :: Int -> Int -> Int
    go 0 !acc = acc
    go k !acc = go (k - 1) (acc + 1)

-- ---------------------------------------------------------------------------
-- The same counter as an IO effect
-- ---------------------------------------------------------------------------

data IOEffect a
  = Increment (IORef Int) a
  | GetCount (IORef Int) (Int -> a)
  deriving (Functor)

instance Exec IOEffect where
  execAlgebra = \case
    Increment ref next -> modifyIORef' ref (+ 1) >> next
    GetCount ref next -> readIORef ref >>= next

-- | Build a program of @n@ increments and a final read over an 'IORef'.
ioProgram :: IORef Int -> Int -> Free IOEffect Int
ioProgram ref n = replicateM_ n (liftF (Increment ref ())) >> liftF (GetCount ref id)

-- | The direct IO baseline: the same number of 'modifyIORef'' calls.
directIO :: IORef Int -> Int -> IO Int
directIO ref n = do
  replicateM_ n (modifyIORef' ref (+ 1))
  readIORef ref

-- ---------------------------------------------------------------------------
-- Measuring
-- ---------------------------------------------------------------------------

-- | Allocation counter, in mebibytes, from the RTS statistics (run with @-T@).
allocatedMB :: IO Double
allocatedMB = do
  stats <- getRTSStats
  pure (fromIntegral (allocated_bytes stats) / (1024 * 1024))

-- | Run an action REPS times and return (minimum ms, mean allocated MB).
benchCase :: Int -> IO Int -> IO (Double, Double)
benchCase reps action = do
  samples <- replicateM reps $ do
    before <- allocatedMB
    start <- getCPUTime
    _ <- action
    end <- getCPUTime
    after <- allocatedMB
    let milliseconds = fromIntegral (end - start) / (1e9 :: Double)
    pure (milliseconds, after - before)
  let minutes = map fst samples
      allocations = map snd samples
  pure (minimum minutes, sum allocations / fromIntegral reps)

main :: IO ()
main = do
  args <- getArgs
  let n = case args of
        (first : _) -> maybe 500000 id (readMaybe first)
        [] -> 500000
      reps = case args of
        (_ : second : _) -> maybe 5 id (readMaybe second)
        _ -> 5
  printf "free-alacarte benchmark: n = %d, repetitions = %d\n" (n :: Int) (reps :: Int)
  printf "%-16s %12s %12s\n" "case" "min ms" "alloc MB"
  hFlush stdout

  nRef <- newIORef n
  (directPureMs, directPureMB) <- benchCase reps $
    readIORef nRef >>= evaluate . directPure
  report "direct pure" directPureMs directPureMB

  (foldFreeMs, foldFreeMB) <- benchCase reps $
    readIORef nRef >>= evaluate . forceCounter . runCounter . counterProgram
  report "foldFree pure" foldFreeMs foldFreeMB

  refDirect <- newIORef 0
  (directIOMs, directIOMB) <- benchCase reps $
    writeIORef refDirect 0 >> directIO refDirect n >>= evaluate
  report "direct IO" directIOMs directIOMB

  refFree <- newIORef 0
  (execMs, execMB) <- benchCase reps $
    writeIORef refFree 0 >> exec (ioProgram refFree n) >>= evaluate
  report "exec IO" execMs execMB

report :: String -> Double -> Double -> IO ()
report label ms mb = do
  putStrLn (printf "%-16s %12.3f %12.1f" label ms (mb :: Double))
  hFlush stdout
