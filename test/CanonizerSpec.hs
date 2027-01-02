{-# LANGUAGE OverloadedStrings #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module CanonizerSpec where

import AST
import Canonizer (canonize, canonizeExpr)
import Control.Monad (forM_)
import Deps (Judgment (..))
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = do
  expressionNames
  canonicalNames

expressionNames :: Spec
expressionNames =
  describe "canonizeExpr" $ do
    let nestedInput :: Expression
        nestedInput =
          ExFormation
            [ BiLambda (Function "First")
            , BiTau
                (AtLabel "child")
                (ExFormation [BiLambda (Function "Second")])
            , BiTau
                (AtLabel "app")
                ( ExApplication
                    (ExFormation [BiLambda (Function "Third")])
                    (ArTau (AtLabel "y") ExRoot)
                )
            ]
        nestedExpected :: Expression
        nestedExpected =
          ExFormation
            [ BiLambda (Function "Fn1")
            , BiTau
                (AtLabel "child")
                (ExFormation [BiLambda (Function "Fn2")])
            , BiTau
                (AtLabel "app")
                ( ExApplication
                    (ExFormation [BiLambda (Function "Fn3")])
                    (ArTau (AtLabel "y") ExRoot)
                )
            ]
        unchanged :: Expression
        unchanged = ExFormation [BiTau (AtLabel "x") ExRoot, BiVoid AtRho]
        metaLambda :: Expression
        metaLambda = ExFormation [BiLambda (FnMeta "F")]
    forM_
      [ ("leaves an expression with no lambdas unchanged", unchanged, unchanged)
      ,
        ( "renames a single top level lambda to Fn1"
        , ExFormation [BiLambda (Function "Foo")]
        , ExFormation [BiLambda (Function "Fn1")]
        )
      ,
        ( "preserves the package marker without consuming a function number"
        , ExFormation [BiLambda (Function "Package"), BiLambda (Function "Foo")]
        , ExFormation [BiLambda (Function "Package"), BiLambda (Function "Fn1")]
        )
      , ("leaves a meta lambda binding untouched", metaLambda, metaLambda)
      ,
        ( "numbers several lambdas at different nesting depths in document order"
        , nestedInput
        , nestedExpected
        )
      ,
        ( "gives the same Fn label to two bindings sharing one lambda name"
        , ExFormation
            [ BiTau (AtLabel "a") (ExFormation [BiLambda (Function "L_plus")])
            , BiTau (AtLabel "b") (ExFormation [BiLambda (Function "L_plus")])
            , BiTau (AtLabel "c") (ExFormation [BiLambda (Function "L_minus")])
            ]
        , ExFormation
            [ BiTau (AtLabel "a") (ExFormation [BiLambda (Function "Fn1")])
            , BiTau (AtLabel "b") (ExFormation [BiLambda (Function "Fn1")])
            , BiTau (AtLabel "c") (ExFormation [BiLambda (Function "Fn2")])
            ]
        )
      ,
        ( "recurses through ExDispatch"
        , ExDispatch (ExFormation [BiLambda (Function "Wrapped")]) (AtLabel "attr")
        , ExDispatch (ExFormation [BiLambda (Function "Fn1")]) (AtLabel "attr")
        )
      ,
        ( "recurses through ExPhiMeet"
        , ExPhiMeet (Just "p") 1 (ExFormation [BiLambda (Function "Meet")])
        , ExPhiMeet (Just "p") 1 (ExFormation [BiLambda (Function "Fn1")])
        )
      ,
        ( "recurses through ExPhiAgain"
        , ExPhiAgain Nothing 2 (ExFormation [BiLambda (Function "Again")])
        , ExPhiAgain Nothing 2 (ExFormation [BiLambda (Function "Fn1")])
        )
      ]
      (\(desc, input, expected) -> it desc (canonizeExpr input `shouldBe` expected))

canonicalNames :: Spec
canonicalNames =
  describe "canonize" $ do
    it "returns an empty list for an empty input" $
      canonize [] `shouldBe` []

    it "gives a new function of a later step the next number" $ do
      let first = ExFormation [BiLambda (Function "X")]
          second = ExFormation [BiLambda (Function "Y")]
      canonize [(first, Just (Morphing, "rule-1")), (second, Just (Dataization, "rule-2"))]
        `shouldBe` [ (ExFormation [BiLambda (Function "Fn1")], Just (Morphing, "rule-1"))
                   , (ExFormation [BiLambda (Function "Fn2")], Just (Dataization, "rule-2"))
                   ]

    it "keeps the name of a function across the steps of a sequence" $ do
      let first =
            ExFormation
              [ BiTau (AtLabel "x") (ExFormation [BiLambda (Function "Fa")])
              , BiTau (AtLabel "y") (ExFormation [BiLambda (Function "Fb")])
              ]
          second = ExFormation [BiTau (AtLabel "y") (ExFormation [BiLambda (Function "Fb")])]
      map fst (canonize [(first, Nothing), (second, Nothing)])
        `shouldBe` [ ExFormation
                       [ BiTau (AtLabel "x") (ExFormation [BiLambda (Function "Fn1")])
                       , BiTau (AtLabel "y") (ExFormation [BiLambda (Function "Fn2")])
                       ]
                   , ExFormation [BiTau (AtLabel "y") (ExFormation [BiLambda (Function "Fn2")])]
                   ]

    it "preserves the rule tag alongside the canonized expression" $
      canonize [(ExFormation [BiLambda (Function "Foo")], Nothing)]
        `shouldBe` [(ExFormation [BiLambda (Function "Fn1")], Nothing)]
