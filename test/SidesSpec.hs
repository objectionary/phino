{-# LANGUAGE OverloadedStrings #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module SidesSpec where

import AST
import Sides (late, minted, postponed, ripe, sides, spelled, spelledBy, wasPostponed)
import System.Timeout (timeout)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = do
  describe "postponed" $ do
    it "keeps the term waiting under the name it gives" $ do
      store <- sides
      name <- postponed store (ExDispatch ExXi (AtLabel "жу"))
      late store name >>= (`shouldBe` Just (ExDispatch ExXi (AtLabel "жу")))
    it "keeps nothing waiting under a name given before" $ do
      store <- sides
      _ <- minted store (ExDispatch ExXi (AtLabel "qw"))
      name <- postponed store (ExDispatch ExXi (AtLabel "qw"))
      late store name >>= (`shouldBe` Nothing)
      wasPostponed store name >>= (`shouldBe` False)
  describe "ripe" $ do
    it "keeps the term waiting no more" $ do
      store <- sides
      name <- postponed store (ExDispatch ExXi (AtLabel "ñb"))
      ripe store name (ExFormation [BiVoid (AtLabel "kz")])
      late store name >>= (`shouldBe` Nothing)
      wasPostponed store name >>= (`shouldBe` True)
    it "spells the name as the term it came to" $ do
      store <- sides
      name <- postponed store (ExDispatch ExXi (AtLabel "vd"))
      ripe store name (ExFormation [BiVoid (AtLabel "üp")])
      spelled store name >>= (`shouldBe` ExFormation [BiVoid (AtLabel "üp")])
  describe "spelledBy" $
    it "spells the name as what is made of the term it stands for" $ do
      store <- sides
      name <- minted store (ExDispatch ExXi (AtLabel "цк"))
      found <- spelledBy (\term -> pure (ExDispatch term (AtLabel "ß"))) store (ExFormation [BiTau (AtLabel "оó") name])
      found `shouldBe` ExFormation [BiTau (AtLabel "оó") (ExDispatch (ExDispatch ExXi (AtLabel "цк")) (AtLabel "ß"))]
  describe "spelled" $
    it "walks every distinct term once in a term holding the level below it twice" $ do
      let doubled :: Expression -> Expression
          doubled inner = ExFormation [BiTau AtRho inner, BiTau (AtLabel "x") inner]
          deep :: Expression -> Expression
          deep leaf = iterate doubled leaf !! 60
          arg :: Expression
          arg = ExApplication (ExDispatch ExRoot (AtLabel "f")) (ArTau (AtLabel "a") (ExDispatch ExRoot (AtLabel "g")))
      store <- sides
      name <- minted store arg
      found <- timeout 10000000 (hashExpression <$> spelled store (deep name))
      found `shouldBe` Just (hashExpression (deep arg))
