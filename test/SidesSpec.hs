{-# LANGUAGE OverloadedStrings #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module SidesSpec where

import AST
import Sides (minted, sides, spelled)
import System.Timeout (timeout)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec =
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
