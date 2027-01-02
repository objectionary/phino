{-# LANGUAGE OverloadedStrings #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module ContextualizeSpec where

import AST
import Contextualize (concluded, contextualize)
import Control.Exception (SomeException, evaluate)
import Control.Monad (forM_)
import Data.Either (fromRight)
import Data.List (isInfixOf)
import System.Timeout (timeout)
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn, shouldSatisfy, shouldThrow)

spec :: Spec
spec = do
  describe "contextualize" $
    let commonContext :: Expression
        commonContext = ExFormation [BiVoid AtRho]
     in forM_
          [ ("replaces a xi expression with the context", ExXi, commonContext, commonContext)
          , ("keeps a root expression untouched", ExRoot, commonContext, ExRoot)
          ,
            ( "keeps an empty formation untouched"
            , ExFormation [BiVoid AtRho]
            , ExFormation [BiVoid AtRho, BiVoid AtRho]
            , ExFormation [BiVoid AtRho]
            )
          ,
            ( "recurses into a dispatch application"
            , ExDispatch ExXi (AtLabel "z")
            , commonContext
            , ExDispatch commonContext (AtLabel "z")
            )
          , ("keeps a termination untouched", ExTermination, commonContext, ExTermination)
          ,
            ( "recurses into both sides of an application with a tau argument"
            , ExApplication ExXi (ArTau (AtLabel "x") ExXi)
            , commonContext
            , ExApplication commonContext (ArTau (AtLabel "x") commonContext)
            )
          ]
          (\(desc, expr, context, expected) -> it desc (contextualize expr context `shouldReturn` expected))
  describe "contextualize a term holding the level below it twice" $
    it "contextualizes every distinct part once, not once per place it stands" $ do
      let doubled :: Expression -> Expression
          doubled inner =
            ExApplication
              (ExApplication (ExDispatch ExRoot (AtLabel "wu")) (ArTau (AtLabel "ka") inner))
              (ArTau (AtLabel "zo") inner)
          around :: Expression
          around = ExFormation [BiVoid AtRho, BiTau (AtLabel "ve") ExRoot]
      timeout
        10000000
        ( contextualize (iterate doubled (ExDispatch ExXi (AtLabel "go")) !! 60) around
            >>= evaluate . hashExpression
        )
        `shouldReturn` Just (hashExpression (iterate doubled (ExDispatch around (AtLabel "go")) !! 60))
  describe "contextualize a term no rule matches" $ do
    it "refuses a meta, since no contextualization rule matches it" $
      contextualize (ExMeta "e7") (ExFormation [BiVoid AtRho])
        `shouldThrow` (\err -> "no contextualization rule matches the term: 𝑒7" `isInfixOf` show (err :: SomeException))
    it "refuses a dispatch off a meta, naming the meta rather than the dispatch" $
      contextualize (ExDispatch (ExMeta "e13") (AtLabel "kvo")) (ExFormation [BiVoid AtRho])
        `shouldThrow` (\err -> "the term: 𝑒13" `isInfixOf` show (err :: SomeException))
  describe "concluded" $ do
    it "comes to the conclusion of the one rule matching" $
      fromRight ExXi (concluded ExRoot [("cg", Right (ExDispatch ExRoot (AtLabel "bn")))])
        `shouldBe` ExDispatch ExRoot (AtLabel "bn")
    it "refuses a term no rule matches" $
      either show (const "") (concluded (ExMeta "e4") [])
        `shouldSatisfy` ("no contextualization rule matches the term: 𝑒4" `isInfixOf`)
    it "refuses a term several rules match, naming them" $
      either show (const "") (concluded ExXi [("cq", Right ExXi), ("cw", Right ExRoot)])
        `shouldSatisfy` ("the contextualization rules cq, cw all match the term" `isInfixOf`)
