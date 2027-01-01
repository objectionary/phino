{-# LANGUAGE OverloadedStrings #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module TauSpec where

import AST
import Control.Concurrent (forkFinally, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (throwIO)
import Control.Monad (forM_, join, replicateM)
import Data.List (sort)
import Deps (Term (TeAttribute, TeBindings))
import Engine (builder)
import Fixtures (linked)
import Matcher (substEmpty)
import System.Timeout (timeout)
import Tau (advance, seedTaus, supply)
import Test.Hspec (Spec, describe, it, shouldBe)
import Yaml (ExtraArgument (ArgBinding))

spec :: Spec
spec = describe "Tau" $ do
  it "mints sequential names after seeding from an empty document" $ do
    freshTau <- seedTaus (ExFormation [])
    names <- replicateM 3 freshTau
    names `shouldBe` ["a🌵0", "a🌵1", "a🌵2"]
  it "resets the cursor on every seeding so output is deterministic" $ do
    first <- join (seedTaus (ExFormation []))
    second <- join (seedTaus (ExFormation []))
    (first, second) `shouldBe` ("a🌵0", "a🌵0")
  it "keeps the reservations and cursor of each interleaved document" $ do
    let document = ExFormation [BiVoid (AtLabel "a🌵0")]
        (remaining, first) = advance (supply document)
        (_, other) = advance (supply (ExFormation []))
        (_, next) = advance remaining
    (first, next, other) `shouldBe` ("a🌵1", "a🌵2", "a🌵0")
  it "shares one cursor between random-tau and join within a document only" $ do
    first <- builder linked (ExFormation [BiVoid (AtLabel "a🌵0")])
    TeAttribute one <- first "random-tau" [] substEmpty
    second <- builder linked (ExFormation [])
    let duplicate = ArgBinding (BiTau (AtLabel "x") ExRoot)
    TeBindings [_, BiTau two _] <- first "join" [duplicate, duplicate] substEmpty
    TeAttribute other <- second "random-tau" [] substEmpty
    TeAttribute three <- first "random-tau" [] substEmpty
    [one, two, other, three] `shouldBe` map AtLabel ["a🌵1", "a🌵2", "a🌵0", "a🌵3"]
  it "keeps concurrent allocations atomic and separate for each document" $ do
    left <- seedTaus (ExFormation [BiVoid (AtLabel "a🌵0")])
    right <- seedTaus (ExFormation [])
    let start action = do
          result <- newEmptyMVar
          _ <- forkFinally (replicateM 3 action) (putMVar result)
          pure (takeMVar result >>= either throwIO pure)
    workers <- mapM start [left, right, left]
    names <- timeout 10000000 $ do
      [one, other, two] <- sequence workers
      pure (sort (one ++ two), other)
    names `shouldBe` Just (["a🌵1", "a🌵2", "a🌵3", "a🌵4", "a🌵5", "a🌵6"], ["a🌵0", "a🌵1", "a🌵2"])
  it "skips names already taken in the document" $ do
    freshTau <-
      seedTaus
        ( ExFormation
            [ BiTau (AtLabel "a🌵0") ExRoot
            , BiTau (AtLabel "a🌵2") ExRoot
            ]
        )
    names <- replicateM 2 freshTau
    names `shouldBe` ["a🌵1", "a🌵3"]
  forM_
    [ ("scans labels through an ExPhiMeet wrapper", ExPhiMeet Nothing 1)
    , ("scans labels through an ExPhiAgain wrapper", ExPhiAgain Nothing 1)
    ]
    ( \(desc, wrap) -> it desc $ do
        freshTau <- seedTaus (wrap (ExFormation [BiTau (AtLabel "a🌵0") ExRoot]))
        name <- freshTau
        name `shouldBe` "a🌵1"
    )
