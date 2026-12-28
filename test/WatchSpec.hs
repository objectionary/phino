-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module WatchSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Exception (handle, try)
import Control.Monad (replicateM_, unless)
import Data.IORef (modifyIORef', newIORef, readIORef)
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
    it "stops an action once though both limits have passed" $ do
      deadline <- overdue 47
      sentry <- watch
      stops <- newIORef (0 :: Int)
      watched sentry (Just deadline) (Just 61) (replicateM_ 3 (handle (\(Overrun _) -> modifyIORef' stops (+ 1)) (threadDelay 300000)))
      readIORef stops `shouldReturn` 1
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
    it "keeps a limit the heap fits in" $
      roomy 9007199254740993 `shouldReturn` 9007199254740993
    it "leaves room over a limit the heap barely fits in" $ do
      performMajorGC
      live <- fromIntegral . gcdetails_live_bytes . gc <$> getRTSStats
      roomy (live + 79) >>= (`shouldSatisfy` (> live + 79))
    it "leaves room over a limit the heap has outgrown" $
      roomy 73 >>= (`shouldSatisfy` (> 73))
