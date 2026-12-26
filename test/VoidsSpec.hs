{-# LANGUAGE OverloadedStrings #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module VoidsSpec where

import AST
import Data.Maybe (isJust, listToMaybe)
import System.Timeout (timeout)
import Test.Hspec (Spec, describe, it, shouldBe)
import Voids (bottomed, holders, kept, revived, vacated, voids)

spec :: Spec
spec = do
  let hollow :: Expression
      hollow = ExFormation [BiVoid (AtLabel "ёж"), BiVoid (AtLabel "уж")]
      taken :: Expression -> Expression
      taken body = ExApplication (ExDispatch ExRoot (AtLabel "щи")) (ArTau (AtLabel "z") body)
  describe "vacated" $ do
    it "tells what was read and with what argument" $ do
      store <- voids
      (_, found) <- vacated store [ExDispatch hollow (AtLabel "ёж")] (taken (ExApplication (ExDispatch hollow (AtLabel "ёж")) (ArTau (AtLabel "x") ExRoot)))
      map snd found `shouldBe` [ExApplication (ExDispatch hollow (AtLabel "ёж")) (ArTau (AtLabel "x") ExRoot)]
    it "gives two voids of one formation two names" $ do
      store <- voids
      (_, found) <- vacated store [ExDispatch hollow (AtLabel "ёж"), ExDispatch hollow (AtLabel "уж")] (ExApplication (taken (ExDispatch hollow (AtLabel "ёж"))) (ArTau (AtLabel "w") (ExDispatch hollow (AtLabel "уж"))))
      length found `shouldBe` 2
    it "tells of no read where the attribute is absent" $ do
      store <- voids
      (_, found) <- vacated store [ExDispatch hollow (AtLabel "хвост")] (taken (ExDispatch hollow (AtLabel "хвост")))
      found `shouldBe` []
    it "drops from the read an argument given after a dispatch" $ do
      store <- voids
      (_, found) <- vacated store [ExDispatch hollow (AtLabel "уж")] (taken (ExApplication (ExDispatch (ExDispatch hollow (AtLabel "уж")) (AtLabel "ü")) (ArTau (AtLabel "x") ExRoot)))
      map snd found `shouldBe` [ExDispatch hollow (AtLabel "уж")]
    it "names a named terminator applied to an argument anew" $ do
      store <- voids
      (made, found) <- vacated store [] (taken (ExApplication (ExMeta "n·⊥8") (ArTau (AtLabel "ф") ExRoot)))
      (made, map snd found) `shouldBe` (maybe made (taken . fst) (listToMaybe found), [ExApplication (ExMeta "n·⊥8") (ArTau (AtLabel "ф") ExRoot)])
    it "leaves bare a terminator with no name applied to an argument" $ do
      store <- voids
      (_, found) <- vacated store [] (taken (ExApplication (ExMeta "n·⊥") (ArTau (AtLabel "ф") ExRoot)))
      found `shouldBe` []
    it "keeps the name of a terminator applied to a rho alone" $ do
      store <- voids
      (made, _) <- vacated store [] (taken (ExApplication (ExMeta "n·⊥6") (ArTau AtRho ExRoot)))
      made `shouldBe` taken (ExMeta "n·⊥6")
  describe "bottomed" $
    it "puts the terminator back where a name stands" $ do
      store <- voids
      (made, _) <- vacated store [ExDispatch hollow (AtLabel "ёж")] (taken (ExDispatch hollow (AtLabel "ёж")))
      bottomed made `shouldBe` taken ExTermination
  describe "holders" $
    it "leaves bare the terminator two equal calls got from two voids" $ do
      store <- voids
      (made, _) <- vacated store [ExDispatch hollow (AtLabel "ёж"), ExDispatch hollow (AtLabel "уж")] (ExFormation [BiTau (AtLabel "l") (taken (ExDispatch hollow (AtLabel "ёж"))), BiTau (AtLabel "r") (taken (ExDispatch hollow (AtLabel "уж")))])
      holders made `shouldBe` [(taken ExTermination, taken ExTermination)]
  describe "revived" $ do
    it "puts the name of a call back into it" $ do
      store <- voids
      (made, _) <- vacated store [ExDispatch hollow (AtLabel "уж")] (taken (ExDispatch hollow (AtLabel "уж")))
      mapM_ (uncurry (kept store)) (holders made)
      revived store id (taken ExTermination) >>= (`shouldBe` Just made)
    it "tells that a formation holds a terminator nobody named" $ do
      store <- voids
      _ <- kept store (taken ExTermination) (taken (ExMeta "n·⊥7"))
      let bare :: Expression
          bare = ExFormation [BiTau (AtLabel "ящ") ExTermination, BiVoid (AtLabel "ль")]
      revived store id bare >>= (`shouldBe` Just [(bare, bare)]) . fmap holders
    it "changes nothing before any void was read" $ do
      store <- voids
      revived store id (taken ExTermination) >>= (`shouldBe` Nothing)
    it "walks every distinct part once in a term handing one value to two arguments" $ do
      store <- voids
      _ <- kept store (taken ExTermination) (taken (ExMeta "n·⊥3"))
      let doubled :: Expression -> Expression
          doubled inner = ExApplication (ExApplication (ExDispatch ExRoot (AtLabel "ы")) (ArTau (AtLabel "l") inner)) (ArTau (AtLabel "r") inner)
          deep :: Expression
          deep = iterate doubled (taken ExTermination) !! 60
      timeout 2000000 (isJust <$> revived store id deep) >>= (`shouldBe` Just True)
