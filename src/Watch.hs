{-# LANGUAGE DerivingStrategies #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module Watch (Budget (..), Deadline (..), Gauge (..), Overrun (..), Watch, attended, glanced, past, relieved, roomy, swollen, watch, watched) where

import Control.Concurrent (ThreadId, forkIOWithUnmask, killThread, myThreadId, threadDelay, throwTo)
import Control.Concurrent.MVar (MVar, modifyMVar_, newMVar, readMVar, swapMVar)
import Control.Exception (Exception (..), asyncExceptionFromException, asyncExceptionToException, bracket, catch, uninterruptibleMask_)
import Control.Monad (forM_, unless, void, when)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Maybe (listToMaybe)
import Deps (Duration, Judgment)
import GHC.Clock (getMonotonicTime)
import GHC.Stats (GCDetails (..), RTSStats (..), getRTSStats, getRTSStatsEnabled)
import System.Mem (performMajorGC)

data Budget
  = Depth Judgment Int
  | Firings Int
  | Cycles Int
  | Nodes Int
  | Memory Int
  | Seconds Duration
  deriving stock (Eq, Show)

data Deadline = Deadline
  { _seconds :: Duration
  , _until :: Double
  }

data Gauge = Clock | Heap
  deriving stock (Eq, Show)

newtype Overrun = Overrun Budget
  deriving stock (Show)

instance Exception Overrun where
  toException = asyncExceptionToException
  fromException = asyncExceptionFromException

data Watch = Watch (MVar Bool) (IORef Int) (IORef Int)

watch :: IO Watch
watch = Watch <$> newMVar True <*> newIORef 0 <*> newIORef 0

glanced :: Watch -> Gauge -> IO ()
glanced guard gauge = modifyIORef' (glances guard gauge) (+ 1)

glances :: Watch -> Gauge -> IORef Int
glances (Watch _ ticks _) Clock = ticks
glances (Watch _ _ sizes) Heap = sizes

past :: Deadline -> IO Bool
past (Deadline _ due) = (>= due) <$> getMonotonicTime

swollen :: Int -> IO Bool
swollen cap = (> cap) <$> alive

roomy :: Watch -> Int -> IO Int
roomy (Watch gate _ _) cap = do
  stale <- swollen (cap `div` 2)
  when stale performMajorGC
  whole <- readMVar gate
  if whole then pure cap else max cap . (+ cap `div` 4) <$> alive

alive :: IO Int
alive = do
  enabled <- getRTSStatsEnabled
  unless enabled (ioError (userError "--max-memory needs the statistics of the runtime, which this binary was linked without"))
  fromIntegral . gcdetails_live_bytes . gc <$> getRTSStats

relieved :: Watch -> IO ()
relieved guard@(Watch gate _ _) = void (swapMVar gate False) `catch` \(Overrun _) -> relieved guard

attended :: Watch -> IO a -> IO a
attended (Watch gate _ _) = bracket (swapMVar gate True) (void . swapMVar gate) . const

watched :: Watch -> Maybe Deadline -> Maybe Int -> IO a -> IO a
watched guard@(Watch gate _ _) deadline cap action = do
  stale <- maybe (pure False) swollen cap
  when stale performMajorGC
  caller <- myThreadId
  void (swapMVar gate True)
  bracket (forkIOWithUnmask (\unmask -> unmask (seen >>= watching caller))) (uninterruptibleMask_ . killThread) (const action)
  where
    seen :: IO (Int, Int)
    seen = (,) <$> readIORef (glances guard Clock) <*> readIORef (glances guard Heap)
    watching :: ThreadId -> (Int, Int) -> IO ()
    watching caller before = do
      threadDelay 50000
      passed <- (++) <$> maybe (pure []) overdue deadline <*> maybe (pure []) overgrown cap
      unless (null passed) (modifyMVar_ gate (halted caller before passed))
      seen >>= watching caller
    halted :: ThreadId -> (Int, Int) -> [(Gauge, Budget)] -> Bool -> IO Bool
    halted _ _ _ False = pure False
    halted caller before passed True = do
      after <- seen
      forM_ (listToMaybe [budget | (gauge, budget) <- passed, glimpse gauge after == glimpse gauge before]) $ \budget -> do
        sure <- confirmed budget
        when sure (throwTo caller (Overrun budget))
      pure True
    confirmed :: Budget -> IO Bool
    confirmed (Memory limit) = performMajorGC >> swollen limit
    confirmed _ = pure True
    glimpse :: Gauge -> (Int, Int) -> Int
    glimpse Clock = fst
    glimpse Heap = snd
    overdue :: Deadline -> IO [(Gauge, Budget)]
    overdue line@(Deadline limit _) = (\over -> [(Clock, Seconds limit) | over]) <$> past line
    overgrown :: Int -> IO [(Gauge, Budget)]
    overgrown limit = (\over -> [(Heap, Memory limit) | over]) <$> swollen limit
