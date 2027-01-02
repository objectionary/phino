{-# LANGUAGE OverloadedStrings #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module BuilderSpec where

import AST
import Builder
import Control.Exception (SomeException, evaluate)
import Control.Monad
import Data.Either (isLeft)
import Data.List (isInfixOf)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Matcher
import System.Timeout (timeout)
import Test.Hspec
  ( Example (Arg)
  , Expectation
  , Spec
  , SpecWith
  , anyException
  , describe
  , it
  , shouldBe
  , shouldReturn
  , shouldSatisfy
  , shouldThrow
  )

test ::
  (Show a, Eq a) =>
  (a -> Subst -> Either String a) ->
  [(String, a, [(T.Text, MetaValue)], Either String a)] ->
  SpecWith (Arg Expectation)
test function useCases =
  forM_ useCases $ \(desc, expr, mp, res) ->
    it desc $ function expr (Subst (Map.mapKeys Named (Map.fromList mp))) `shouldBe` res

spec :: Spec
spec = do
  expressionConstruction
  bindingConstruction
  bindingValidation
  namesInTerms

expressionConstruction :: Spec
expressionConstruction =
  describe "buildExpression" $
    test
      buildExpression
      [
        ( "Q.!t => (!t >> x) => Q.x"
        , ExDispatch ExRoot (AtMeta "t")
        , [("t", MvAttribute (AtLabel "x"))]
        , Right (ExDispatch ExRoot (AtLabel "x"))
        )
      ,
        ( "Q.c(!t -> !e) => (!t >> x, !e >> $.y.z) => Q.c(x -> $.y.z)"
        , ExApplication (ExDispatch ExRoot (AtLabel "c")) (ArTau (AtMeta "t") (ExMeta "e"))
        ,
          [ ("t", MvAttribute (AtLabel "x"))
          , ("e", MvExpression (ExDispatch (ExDispatch ExXi (AtLabel "y")) (AtLabel "z")))
          ]
        , Right
            ( ExApplication
                (ExDispatch ExRoot (AtLabel "c"))
                (ArTau (AtLabel "x") (ExDispatch (ExDispatch ExXi (AtLabel "y")) (AtLabel "z")))
            )
        )
      ,
        ( "[[!t -> $.x, !B]] => (!t >> y, !B >> [[b -> ?, L> Func]]) => [[y -> $.x, b -> ?, L> Func]]"
        , ExFormation [BiTau (AtMeta "t") (ExDispatch ExXi (AtLabel "x")), BiMeta "B"]
        ,
          [ ("t", MvAttribute (AtLabel "y"))
          , ("B", MvBindings [BiVoid (AtLabel "b"), BiLambda (Function "Func")])
          ]
        , Right
            ( ExFormation
                [ BiTau (AtLabel "y") (ExDispatch ExXi (AtLabel "x"))
                , BiVoid (AtLabel "b")
                , BiLambda (Function "Func")
                ]
            )
        )
      ,
        ( "Q.!t => () => X"
        , ExDispatch ExRoot (AtMeta "t")
        , []
        , Left "meta 't' is either does not exist or refers to an inappropriate term"
        )
      ,
        ( "!e3(!t1 -> !e1, !t2 => !e2) => (!e3 >> [[]], !t1 >> x, !e1 >> Q, !t2 >> y, !e2 >> $) => [[]](x -> Q, y -> $)"
        , ExApplication
            (ExApplication (ExMeta "e3") (ArTau (AtMeta "t1") (ExMeta "e1")))
            (ArTau (AtMeta "t2") (ExMeta "e2"))
        ,
          [ ("e3", MvExpression (ExFormation []))
          , ("t1", MvAttribute (AtLabel "x"))
          , ("e1", MvExpression ExRoot)
          , ("t2", MvAttribute (AtLabel "y"))
          , ("e2", MvExpression ExXi)
          ]
        , Right
            ( ExApplication
                (ExApplication (ExFormation []) (ArTau (AtLabel "x") ExRoot))
                (ArTau (AtLabel "y") ExXi)
            )
        )
      ,
        ( "⟦!t ↦ ∅, !B⟧.!t => (!t >> t, !B >> ⟦ x ↦ ξ.t ⟧ ) => ⟦ t ↦ ∅, x ↦ ξ.t ⟧.t"
        , ExDispatch (ExFormation [BiVoid (AtMeta "t"), BiMeta "B"]) (AtMeta "t")
        ,
          [ ("t", MvAttribute (AtLabel "t"))
          , ("B", MvBindings [BiTau (AtLabel "x") (ExDispatch ExXi (AtLabel "t"))])
          ]
        , Right
            ( ExDispatch
                ( ExFormation
                    [ BiVoid (AtLabel "t")
                    , BiTau (AtLabel "x") (ExDispatch ExXi (AtLabel "t"))
                    ]
                )
                (AtLabel "t")
            )
        )
      ,
        ( "Q.c(!t -> Q) => () => X"
        , ExApplication (ExDispatch ExRoot (AtLabel "c")) (ArTau (AtMeta "t") ExRoot)
        , []
        , Left "meta 't' is either does not exist or refers to an inappropriate term"
        )
      ]

bindingConstruction :: Spec
bindingConstruction = do
  describe "buildExpressions" $ do
    it "!e => [(!e >> Q.x), (!e >> $.y)] => [Q.x, $.y]" $ do
      built <-
        buildExpressionsThrows
          (ExMeta "e")
          [ substSingle "e" (MvExpression (ExDispatch ExRoot (AtLabel "x")))
          , substSingle "e" (MvExpression (ExDispatch ExXi (AtLabel "y")))
          ]
      built `shouldBe` [ExDispatch ExRoot (AtLabel "x"), ExDispatch ExXi (AtLabel "y")]
    it "!e => [(!e1 >> Q.x)] => X" $
      buildExpressionsThrows
        (ExMeta "e")
        [substSingle "e1" (MvExpression (ExDispatch ExRoot (AtLabel "x")))]
        `shouldThrow` anyException

  describe "buildBinding: lambda and delta bindings from metas" $
    forM_
      [
        ( "builds a lambda binding from a bound function meta"
        , BiLambda (FnMeta "f")
        , substSingle "f" (MvFunction (Function "Func"))
        , Right [BiLambda (Function "Func")]
        )
      ,
        ( "fails to build a lambda binding from an unbound function meta"
        , BiLambda (FnMeta "f")
        , substEmpty
        , Left "meta 'f' is either does not exist or refers to an inappropriate term"
        )
      ,
        ( "builds a delta binding from a bound bytes meta"
        , BiDelta (BtMeta "b")
        , substSingle "b" (MvBytes (BtOne "00"))
        , Right [BiDelta (BtOne "00")]
        )
      ,
        ( "fails to build a delta binding from an unbound bytes meta"
        , BiDelta (BtMeta "b")
        , substEmpty
        , Left "meta 'b' is either does not exist or refers to an inappropriate term"
        )
      ,
        ( "fails to build a meta binding that is unbound"
        , BiMeta "B"
        , substEmpty
        , Left "meta 'B' is either does not exist or refers to an inappropriate term"
        )
      ]
      (\(desc, binding, subst, expected) -> it desc (buildBinding binding subst `shouldBe` expected))

  describe "the throwing builders report a descriptive message" $
    forM_
      [
        ( "buildBytesThrows names the bytes it could not build"
        , void (buildBytesThrows (BtMeta "b") substEmpty)
        , "Couldn't build bytes"
        )
      ,
        ( "buildBindingThrows names the binding it could not build"
        , void (buildBindingThrows (BiMeta "B") substEmpty)
        , "Couldn't build binding"
        )
      ,
        ( "buildAttributeThrows names the attribute it could not build"
        , void (buildAttributeThrows (AtMeta "t") substEmpty)
        , "Couldn't build attribute"
        )
      ,
        ( "buildExpressionThrows names the expression it could not build"
        , void (buildExpressionThrows (ExMeta "e") substEmpty)
        , "Couldn't build expression"
        )
      ]
      ( \(desc, action, message) -> it desc (action `shouldThrow` (\exc -> message `isInfixOf` show (exc :: SomeException)))
      )

bindingValidation :: Spec
bindingValidation = do
  describe "builds an anonymous meta only from the pattern that bound it" $ do
    forM_
      [
        ( "buildExpression rebuilds an anonymous expression from its own slot"
        , buildExpression (ExAny (Slot "e" 7)) (substSlot (Slot "e" 7) (MvExpression ExRoot))
        , Right ExRoot
        )
      ,
        ( "buildExpression refuses an anonymous expression bound by another pattern"
        , buildExpression (ExAny (Slot "e" 7)) (substSlot (Slot "e" 9) (MvExpression ExRoot))
        , Left "anonymous meta '!e' cannot be referenced"
        )
      ]
      (\(desc, built, expected) -> it desc (built `shouldBe` expected))
    forM_
      [
        ( "buildAttribute rebuilds an anonymous attribute from its own slot"
        , buildAttribute (AtAny (Slot "t" 2)) (substSlot (Slot "t" 2) (MvAttribute AtPhi))
        , Right AtPhi
        )
      ,
        ( "buildAttribute refuses an anonymous attribute bound by another pattern"
        , buildAttribute (AtAny (Slot "t" 2)) substEmpty
        , Left "anonymous meta '!t' cannot be referenced"
        )
      ]
      (\(desc, built, expected) -> it desc (built `shouldBe` expected))

  describe "build with duplicate attributes in bindings" $ do
    it "build binding with duplicates" $
      buildBinding (BiMeta "B") (substSingle "B" (MvBindings [BiVoid AtRho, BiVoid AtRho]))
        `shouldSatisfy` isLeft
    it "build formation with duplicates" $
      buildExpression
        (ExMeta "e")
        (substSingle "e" (MvExpression (ExFormation [BiVoid AtRho, BiVoid AtRho])))
        `shouldSatisfy` isLeft

  describe "buildExpression" $
    it "keeps an application of the global object as it is" $
      buildExpression
        (ExApplication ExRoot (ArTau AtRho (ExFormation [BiVoid AtRho])))
        substEmpty
        `shouldBe` Right (ExApplication ExRoot (ArTau AtRho (ExFormation [BiVoid AtRho])))

  describe "pathOf" $
    it "names the world itself as Φ" $
      pathOf
        (ExFormation [BiTau (AtLabel "qwv") (ExFormation [BiVoid AtRho]), BiLambda (Function "Kzr")])
        (ExFormation [BiTau (AtLabel "qwv") (ExFormation [BiVoid AtRho]), BiLambda (Function "Kzr")])
        `shouldBe` ExRoot
  describe "formed" $ do
    it "builds the formation of the bindings" $
      formed [BiVoid (AtLabel "qp"), BiDelta (BtOne "0C")]
        `shouldBe` ExFormation [BiVoid (AtLabel "qp"), BiDelta (BtOne "0C")]
    it "refuses bindings carrying one attribute twice" $
      print (formed [BiVoid (AtLabel "ee"), BiTau (AtLabel "ee") ExXi]) `shouldThrow` anyException
  describe "validated" $
    it "refuses a formation carrying one attribute twice" $
      evaluate (validated (ExFormation [BiVoid (AtLabel "pq"), BiTau (AtLabel "pq") ExRoot]))
        `shouldThrow` anyException

namesInTerms :: Spec
namesInTerms =
  describe "nameIn" $ do
    it "leaves a formation as it is where no world is known" $
      nameIn Nothing (ExFormation [BiVoid (AtLabel "vy")]) `shouldBe` ExFormation [BiVoid (AtLabel "vy")]
    it "names a formation by its path in the world" $
      nameIn
        (Just (ExFormation [BiTau (AtLabel "sd") (ExFormation [BiVoid (AtLabel "vy")])]))
        (ExFormation [BiVoid (AtLabel "vy")])
        `shouldBe` ExDispatch ExRoot (AtLabel "sd")
    it
      "names a copy whose bindings stand in another order than in the world, with its arguments in the order of the world"
      $ nameIn
        ( Just
            ( ExFormation
                [ BiTau
                    (AtLabel "pf")
                    (ExFormation [BiVoid (AtLabel "ka"), BiVoid (AtLabel "wo"), BiVoid (AtLabel "zu")])
                ]
            )
        )
        (ExFormation [BiTau (AtLabel "zu") ExTermination, BiVoid (AtLabel "wo"), BiTau (AtLabel "ka") ExRoot])
        `shouldBe` ExApplication
          (ExApplication (ExDispatch ExRoot (AtLabel "pf")) (ArTau (AtLabel "ka") ExRoot))
          (ArTau (AtLabel "zu") ExTermination)
    it "leaves a copy taking a dispatch off a name as its argument as it is" $
      nameIn
        (Just (ExFormation [BiTau (AtLabel "mo") (ExFormation [BiVoid (AtLabel "ve")])]))
        (ExFormation [BiTau (AtLabel "ve") (ExDispatch (ExMeta "n·7") (AtLabel "zo"))])
        `shouldBe` ExFormation [BiTau (AtLabel "ve") (ExDispatch (ExMeta "n·7") (AtLabel "zo"))]
    it "names a copy whose argument holds the level below it twice without walking it as a tree" $ do
      let doubled :: Expression -> Expression
          doubled inner =
            ExApplication
              (ExApplication (ExDispatch ExRoot (AtLabel "wu")) (ArTau (AtLabel "hy") inner))
              (ArTau (AtLabel "vo") inner)
          deep :: Expression
          deep = iterate doubled (ExDispatch ExRoot (AtLabel "lk")) !! 60
          called :: Expression -> Maybe Expression
          called (ExApplication target _) = Just target
          called _ = Nothing
      timeout
        10000000
        ( evaluate
            ( called
                ( nameIn
                    (Just (ExFormation [BiTau (AtLabel "bz") (ExFormation [BiVoid (AtLabel "qe")])]))
                    (ExFormation [BiTau (AtLabel "qe") deep])
                )
            )
        )
        `shouldReturn` Just (Just (ExDispatch ExRoot (AtLabel "bz")))
