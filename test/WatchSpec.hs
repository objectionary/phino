-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module WatchSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Exception (evaluate, handle, try, uninterruptibleMask_)
import Control.Monad (replicateM_, unless)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict qualified as Map
import Fixtures (overdue)
import GHC.Clock (getMonotonicTime)
import GHC.Stats (GCDetails (gcdetails_live_bytes), RTSStats (gc), getRTSStats)
import System.Mem (performMajorGC)
import System.Timeout (timeout)
import Test.Hspec
import Watch (Budget (..), Deadline (..), Gauge (..), Overrun (..), attended, glanced, relieved, roomy, watch, watched)

spec :: Spec
spec = do
  describe "watched" $ do
    it "stops an action that never looks at the clock once the deadline has passed" $ do
      deadline <- overdue 41
      sentry <- watch
      outcome <- timeout 10000000 (try (watched sentry (Just deadline) Nothing (threadDelay 20000000)))
      fmap (either (\(Overrun budget) -> Just budget) (const Nothing)) outcome `shouldBe` Just (Just (Seconds (_seconds deadline)))
    it "stops an action that never looks at the heap once the heap has outgrown the limit" $ do
      sentry <- watch
      outcome <- timeout 10000000 (try (watched sentry Nothing (Just 53) (threadDelay 20000000)))
      fmap (either (\(Overrun budget) -> Just budget) (const Nothing)) outcome `shouldBe` Just (Just (Memory 53))
    it "leaves an action that keeps looking at the clock to its own check" $ do
      deadline <- overdue 43
      sentry <- watch
      start <- getMonotonicTime
      let looking :: IO ()
          looking = do
            glanced sentry Clock
            now <- getMonotonicTime
            unless (now - start > 0.3) looking
      watched sentry (Just deadline) Nothing looking `shouldReturn` ()
    it "stops an action that looks at the clock and never at the outgrown heap" $ do
      sentry <- watch
      let looking :: IO ()
          looking = glanced sentry Clock >> threadDelay 1000 >> looking
      timeout 10000000 (watched sentry Nothing (Just 59) looking) `shouldThrow` (\(Overrun budget) -> budget == Memory 59)
    it "stops an action again after a handler has swallowed the stop" $ do
      deadline <- overdue 47
      sentry <- watch
      stops <- newIORef (0 :: Int)
      _ <- timeout 20000000 (watched sentry (Just deadline) (Just 61) (replicateM_ 3 (handle (\(Overrun _) -> modifyIORef' stops (+ 1)) (threadDelay 1000000))))
      readIORef stops `shouldReturn` 3
    it "stops nothing more once a slow handler has relieved it" $ do
      deadline <- overdue 73
      sentry <- watch
      watched sentry (Just deadline) (Just 79) (handle (\(Overrun _) -> uninterruptibleMask_ (threadDelay 300000) >> relieved sentry) (threadDelay 20000000) >> threadDelay 300000) `shouldReturn` ()
    it "stops nothing for the garbage no collection has taken yet" $ do
      performMajorGC
      live <- fromIntegral . gcdetails_live_bytes . gc <$> getRTSStats
      sentry <- watch
      ballast <- newIORef Map.empty
      watched sentry Nothing (Just (live + 16000000)) $ do
        relieved sentry
        writeIORef ballast =<< evaluate (Map.fromList [(key, key) | key <- [1 .. 700000 :: Int]])
        performMajorGC
        writeIORef ballast Map.empty
        attended sentry (threadDelay 200000) `shouldReturn` ()
    it "stops nothing after it was relieved" $ do
      deadline <- overdue 53
      sentry <- watch
      watched sentry (Just deadline) (Just 67) (relieved sentry >> threadDelay 300000) `shouldReturn` ()
    it "stops nothing after the action has ended" $ do
      deadline <- overdue 59
      sentry <- watch
      watched sentry (Just deadline) (Just 71) (pure ())
      threadDelay 300000 `shouldReturn` ()

  describe "attended" $ do
    it "stops an action of a relieved watch" $ do
      deadline <- overdue 61
      sentry <- watch
      timeout 10000000 (watched sentry (Just deadline) Nothing (relieved sentry >> attended sentry (threadDelay 20000000))) `shouldThrow` (\(Overrun _) -> True)
    it "leaves a relieved watch relieved" $ do
      deadline <- overdue 67
      sentry <- watch
      watched sentry (Just deadline) Nothing (relieved sentry >> attended sentry (pure ()) >> threadDelay 300000) `shouldReturn` ()

  describe "roomy" $ do
    it "keeps the limit of a run nothing has cut" $ do
      sentry <- watch
      roomy sentry 73 `shouldReturn` 73
    it "keeps the limit of a cut run the heap fits in" $ do
      sentry <- watch
      relieved sentry
      roomy sentry 9007199254740993 `shouldReturn` 9007199254740993
    it "leaves a quarter of the limit over the heap of a cut run" $ do
      performMajorGC
      live <- fromIntegral . gcdetails_live_bytes . gc <$> getRTSStats
      sentry <- watch
      relieved sentry
      room <- roomy sentry live
      (room, live) `shouldSatisfy` (\(given, held) -> given > held && given < 2 * held)
