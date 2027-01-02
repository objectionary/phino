{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module ASTSpec where

import AST
import Control.Exception (evaluate)
import Control.Monad (forM_)
import Data.List (nub, sort)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Grown (Grown (..), Shuffled (..))
import System.Timeout (timeout)
import Test.Hspec (Spec, describe, it, shouldBe, shouldNotBe, shouldReturn, shouldSatisfy)
import Test.Hspec.QuickCheck (prop)

spec :: Spec
spec = do
  attributeInstances
  byteAndBindingInstances
  expressionInstances
  structuralEquality
  deepExpressions
  expressionHashes
  shapeAndData
  dataPatterns
  bindingAttributes
  freeXi
  termProperties
  equalityAndRendering
  liftingAndShuffling
  renaming
  placewiseMatching

attributeInstances :: Spec
attributeInstances = do
  describe "Attribute Show instance renders AtLabel" $
    forM_
      [ ("simple label", AtLabel "x", "x")
      , ("unicode label", AtLabel "日本語", "日本語")
      , ("long label", AtLabel "myAttribute", "myAttribute")
      ]
      ( \(desc, attr, expected) ->
          it desc $ show attr `shouldBe` expected
      )

  describe "Attribute Show instance renders special attributes" $
    forM_
      [ ("rho", AtRho, "ρ")
      , ("phi", AtPhi, "φ")
      , ("delta", AtDelta, "Δ")
      , ("lambda", AtLambda, "λ")
      ]
      ( \(desc, attr, expected) ->
          it desc $ show attr `shouldBe` expected
      )

  describe "Attribute Show instance renders AtMeta" $
    forM_
      [ ("simple meta", AtMeta "t", "!t")
      , ("long meta", AtMeta "tttribute", "!tttribute")
      , ("unicode meta", AtMeta "メタ", "!メタ")
      ]
      ( \(desc, attr, expected) ->
          it desc $ show attr `shouldBe` expected
      )

  describe "Attribute Eq instance compares same constructors" $
    forM_
      [ ("labels equal", AtLabel "x", AtLabel "x", True)
      , ("labels differ", AtLabel "x", AtLabel "y", False)
      , ("metas equal", AtMeta "t", AtMeta "t", True)
      , ("metas differ", AtMeta "t", AtMeta "b", False)
      , ("rho equals rho", AtRho, AtRho, True)
      , ("phi equals phi", AtPhi, AtPhi, True)
      , ("delta equals delta", AtDelta, AtDelta, True)
      , ("lambda equals lambda", AtLambda, AtLambda, True)
      ]
      ( \(desc, lhs, rhs, expected) ->
          it desc $ (lhs == rhs) `shouldBe` expected
      )

  describe "Attribute Eq instance compares different constructors" $
    forM_
      [ ("rho vs phi", AtRho, AtPhi, False)
      , ("delta vs lambda", AtDelta, AtLambda, False)
      , ("meta vs label", AtMeta "x", AtLabel "x", False)
      ]
      ( \(desc, lhs, rhs, expected) ->
          it desc $ (lhs == rhs) `shouldBe` expected
      )

  describe "Attribute Ord instance orders correctly" $
    it "sorts attributes by constructor order" $
      let attrs = [AtMeta "z", AtDelta, AtLambda, AtRho, AtPhi, AtLabel "a"]
          first : _ = sort attrs
          isLabel (AtLabel _) = True
          isLabel _ = False
       in first `shouldSatisfy` isLabel

byteAndBindingInstances :: Spec
byteAndBindingInstances = do
  describe "Bytes Eq instance compares same constructors" $
    forM_
      [ ("empty equals empty", BtEmpty, BtEmpty, True)
      , ("one equals one", BtOne "FF", BtOne "FF", True)
      , ("one differs", BtOne "FF", BtOne "00", False)
      , ("many equals many", BtMany ["00", "01"], BtMany ["00", "01"], True)
      , ("many differs", BtMany ["00"], BtMany ["01"], False)
      , ("meta equals meta", BtMeta "b", BtMeta "b", True)
      , ("meta differs", BtMeta "b", BtMeta "c", False)
      ]
      ( \(desc, lhs, rhs, expected) ->
          it desc $ (lhs == rhs) `shouldBe` expected
      )

  describe "Bytes Eq instance compares different constructors" $
    forM_
      [ ("empty vs one", BtEmpty, BtOne "00", False)
      , ("one vs many", BtOne "00", BtMany ["00"], False)
      , ("many vs meta", BtMany ["00"], BtMeta "b", False)
      ]
      ( \(desc, lhs, rhs, expected) ->
          it desc $ (lhs == rhs) `shouldBe` expected
      )

  describe "Bytes Ord instance orders correctly" $
    it "sorts bytes by constructor order" $
      let bytes = [BtMeta "z", BtMany ["00"], BtOne "FF", BtEmpty]
          first : _ = sort bytes
       in first `shouldBe` BtEmpty

  describe "Binding Eq instance compares same constructors" $
    forM_
      [ ("tau equals tau", BiTau AtRho ExRoot, BiTau AtRho ExRoot, True)
      , ("tau differs by attr", BiTau AtRho ExRoot, BiTau AtPhi ExRoot, False)
      , ("tau differs by expr", BiTau AtRho ExRoot, BiTau AtRho ExXi, False)
      , ("meta equals meta", BiMeta "B", BiMeta "B", True)
      , ("meta differs", BiMeta "B", BiMeta "C", False)
      , ("delta equals delta", BiDelta BtEmpty, BiDelta BtEmpty, True)
      , ("delta differs", BiDelta BtEmpty, BiDelta (BtOne "00"), False)
      , ("void equals void", BiVoid AtRho, BiVoid AtRho, True)
      , ("void differs", BiVoid AtRho, BiVoid AtPhi, False)
      , ("lambda equals lambda", BiLambda (Function "Func"), BiLambda (Function "Func"), True)
      , ("lambda differs", BiLambda (Function "Func"), BiLambda (Function "Other"), False)
      , ("metalambda equals", BiLambda (FnMeta "F"), BiLambda (FnMeta "F"), True)
      , ("metalambda differs", BiLambda (FnMeta "F"), BiLambda (FnMeta "G"), False)
      ]
      ( \(desc, lhs, rhs, expected) ->
          it desc $ (lhs == rhs) `shouldBe` expected
      )

  describe "Binding Eq instance compares different constructors" $
    forM_
      [ ("tau vs meta", BiTau AtRho ExRoot, BiMeta "B", False)
      , ("delta vs void", BiDelta BtEmpty, BiVoid AtDelta, False)
      , ("lambda vs metalambda", BiLambda (Function "F"), BiLambda (FnMeta "F"), False)
      ]
      ( \(desc, lhs, rhs, expected) ->
          it desc $ (lhs == rhs) `shouldBe` expected
      )

  describe "Binding Ord instance orders correctly" $
    it "sorts bindings by constructor order" $
      let bindings =
            [ BiLambda (FnMeta "Z")
            , BiLambda (Function "A")
            , BiVoid AtRho
            , BiDelta BtEmpty
            , BiMeta "B"
            , BiTau AtRho ExRoot
            ]
          first : _ = sort bindings
          isTau (BiTau _ _) = True
          isTau _ = False
       in first `shouldSatisfy` isTau

expressionInstances :: Spec
expressionInstances = do
  describe "Expression Eq instance compares same constructors" $
    forM_
      [ ("formation equals", ExFormation [], ExFormation [], True)
      , ("formation differs", ExFormation [], ExFormation [BiVoid AtRho], False)
      , ("this equals this", ExXi, ExXi, True)
      , ("global equals global", ExRoot, ExRoot, True)
      , ("termination equals", ExTermination, ExTermination, True)
      , ("meta equals meta", ExMeta "e", ExMeta "e", True)
      , ("meta differs", ExMeta "e", ExMeta "f", False)
      ,
        ( "application equals"
        , ExApplication ExRoot (ArTau AtRho ExXi)
        , ExApplication ExRoot (ArTau AtRho ExXi)
        , True
        )
      , ("dispatch equals", ExDispatch ExRoot AtRho, ExDispatch ExRoot AtRho, True)
      , ("dispatch differs", ExDispatch ExRoot AtRho, ExDispatch ExRoot AtPhi, False)
      ]
      ( \(desc, lhs, rhs, expected) ->
          it desc $ (lhs == rhs) `shouldBe` expected
      )

  describe "Expression Eq instance compares different constructors" $
    forM_
      [ ("formation vs this", ExFormation [], ExXi, False)
      , ("global vs termination", ExRoot, ExTermination, False)
      , ("meta vs dispatch", ExMeta "e", ExDispatch ExRoot AtRho, False)
      ]
      ( \(desc, lhs, rhs, expected) ->
          it desc $ (lhs == rhs) `shouldBe` expected
      )

  describe "Expression Ord instance orders correctly" $
    it "sorts expressions by constructor order" $
      let exprs =
            [ ExDispatch ExRoot AtRho
            , ExApplication ExRoot (ArTau AtRho ExRoot)
            , ExMeta "e"
            , ExTermination
            , ExRoot
            , ExXi
            , ExFormation []
            ]
          first : _ = sort exprs
       in first `shouldBe` ExFormation []
  describe "Expression Ord instance over a term holding the level below it twice" $
    it "compares the term with itself without walking it as a tree" $ do
      let doubled :: Expression -> Expression
          doubled inner = ExFormation [BiTau AtRho inner, BiTau (AtLabel "qa") inner]
          deep :: Expression
          deep = iterate doubled (ExFormation [BiLambda (FnSymbol 3)]) !! 60
      timeout
        10000000
        ( evaluate
            ( compare
                (ExApplication deep (ArTau (AtLabel "ve") deep))
                (ExApplication deep (ArTau (AtLabel "ve") deep))
            )
        )
        `shouldReturn` Just EQ

  describe "Expression Eq instance over two copies holding the level below them twice" $
    it "tells two copies built apart are equal without walking them as trees" $ do
      let doubled :: Expression -> Expression
          doubled inner = ExFormation [BiTau AtRho inner, BiTau (AtLabel "wu") inner]
          left :: Expression
          left =
            ExApplication
              (iterate doubled (ExFormation [BiLambda (FnSymbol 7)]) !! 60)
              (ArTau (AtLabel "ko") ExRoot)
          right :: Expression
          right =
            ExApplication
              (iterate doubled (ExFormation (reverse [BiLambda (FnSymbol 7)])) !! 60)
              (ArTau (AtLabel "ko") ExRoot)
      timeout 10000000 (evaluate (left == right)) `shouldReturn` Just True

structuralEquality :: Spec
structuralEquality =
  describe "Expression Eq instance against a walk over both terms" $ do
    let walked :: Expression -> Expression -> Bool
        walked one two = case (one, two) of
          (ExFormation bds, ExFormation bds') -> length bds == length bds' && all (\bd -> any (paired bd) bds') bds
          (ExApplication expr (ArTau attr arg), ExApplication expr' (ArTau attr' arg')) -> attr == attr' && walked expr expr' && walked arg arg'
          (ExDispatch expr attr, ExDispatch expr' attr') -> attr == attr' && walked expr expr'
          (ExPhiMeet prefix idx expr, ExPhiMeet prefix' idx' expr') -> prefix == prefix' && idx == idx' && walked expr expr'
          (ExPhiAgain prefix idx expr, ExPhiAgain prefix' idx' expr') -> prefix == prefix' && idx == idx' && walked expr expr'
          (ExXi, ExXi) -> True
          (ExRoot, ExRoot) -> True
          (ExTermination, ExTermination) -> True
          (ExMeta meta, ExMeta meta') -> meta == meta'
          (ExAny slot, ExAny slot') -> slot == slot'
          (ExBytes bts, ExBytes bts') -> bts == bts'
          _ -> False
        paired :: Binding -> Binding -> Bool
        paired (BiTau attr expr) (BiTau attr' expr') = attr == attr' && walked expr expr'
        paired (BiTau _ _) _ = False
        paired _ (BiTau _ _) = False
        paired bd bd' = bd == bd'
        rebuilt :: Expression -> Expression
        rebuilt = \case
          ExFormation bds -> ExFormation (reverse (map (\case BiTau attr expr -> BiTau attr (rebuilt expr); bd -> bd) bds))
          ExApplication expr (ArTau attr arg) -> ExApplication (rebuilt expr) (ArTau attr (rebuilt arg))
          ExDispatch expr attr -> ExDispatch (rebuilt expr) attr
          ExPhiMeet prefix idx expr -> ExPhiMeet prefix idx (rebuilt expr)
          ExPhiAgain prefix idx expr -> ExPhiAgain prefix idx (rebuilt expr)
          term -> term
        altered :: Expression -> Expression
        altered = \case
          ExFormation (BiTau attr expr : rest) -> ExFormation (BiTau attr (altered expr) : rest)
          ExFormation bds -> ExFormation (BiVoid (AtLabel "qx🌵") : bds)
          ExApplication expr (ArTau attr arg) -> ExApplication expr (ArTau attr (altered arg))
          ExDispatch expr attr -> ExDispatch (altered expr) attr
          ExPhiMeet prefix idx expr -> ExPhiMeet prefix idx (altered expr)
          ExPhiAgain prefix idx expr -> ExPhiAgain prefix idx (altered expr)
          ExRoot -> ExXi
          _ -> ExRoot
    prop "tells two random terms equal as the walk does" $ \(Grown one) (Grown two) ->
      (one == two) `shouldBe` walked one two
    prop "tells a term built again equal to it" $ \(Grown one) ->
      (one == rebuilt one) `shouldBe` True
    prop "tells a term changed at one deep leaf equal to it as the walk does" $ \(Grown one) ->
      (one == altered one) `shouldBe` walked one (altered one)
    forM_
      [
        ( "does not mix up two lists of bytes split apart in other places"
        , ExFormation [BiDelta (BtMany ["AB", "C"])]
        , ExFormation [BiDelta (BtMany ["A", "BC"])]
        )
      ,
        ( "does not mix up two formations swapping the terms of their attributes"
        , ExFormation [BiTau (AtLabel "ve") ExRoot, BiTau (AtLabel "ju") ExXi]
        , ExFormation [BiTau (AtLabel "ve") ExXi, BiTau (AtLabel "ju") ExRoot]
        )
      ,
        ( "does not mix up two formations holding one binding moved under another"
        , ExFormation [BiTau (AtLabel "ok") (ExFormation [BiVoid (AtLabel "ny")])]
        , ExFormation [BiTau (AtLabel "ok") (ExFormation []), BiVoid (AtLabel "ny")]
        )
      ]
      (\(desc, one, two) -> it desc ((one == two) `shouldBe` False))

deepExpressions :: Spec
deepExpressions = do
  describe "Expression Eq instance over two long chains built apart" $
    it "tells them equal many times without walking them every time" $ do
      let chain :: [Binding] -> Expression
          chain bds = iterate (`ExDispatch` AtLabel "zo") (ExFormation bds) !! 20000
          left :: Expression
          left = chain [BiTau (AtLabel "ka") ExRoot, BiVoid AtRho]
          right :: Expression
          right = chain (reverse [BiTau (AtLabel "ka") ExRoot, BiVoid AtRho])
      timeout
        5000000
        ( evaluate
            ( and
                [ ExDispatch left (AtLabel (T.pack (show idx))) == ExDispatch right (AtLabel (T.pack (show idx)))
                | idx <- [1 .. 30000 :: Int]
                ]
            )
        )
        `shouldReturn` Just True

  describe "countNodes counts ExFormation with non-tau bindings" $
    forM_
      [ ("Q", ExRoot, 1)
      , ("T", ExTermination, 1)
      , ("$", ExXi, 1)
      , ("dispatch on global", ExDispatch ExRoot (AtLabel "x"), 3)
      , ("application with globals", ExApplication ExRoot (ArTau AtRho ExRoot), 6)
      , ("nested expressions", ExFormation [BiTau AtRho ExRoot, BiTau AtPhi ExRoot], 9)
      , ("empty formation", ExFormation [], 1)
      , ("void binding", ExFormation [BiVoid AtRho], 5)
      , ("delta binding", ExFormation [BiDelta BtEmpty], 5)
      , ("lambda binding", ExFormation [BiLambda (Function "Func")], 5)
      , ("meta binding", ExFormation [BiMeta "B"], 3)
      , ("metalambda binding", ExFormation [BiLambda (FnMeta "F")], 5)
      , ("meta expression", ExMeta "e", 1)
      , ("deeply nested dispatch", ExDispatch (ExDispatch ExRoot (AtLabel "a")) (AtLabel "b"), 5)
      , ("formation with dispatch inside", ExFormation [BiTau AtRho (ExDispatch ExRoot (AtLabel "x"))], 7)
      , ("application with tau argument", ExApplication ExRoot (ArTau AtRho ExRoot), 6)
      , ("application with a named argument", ExApplication ExRoot (ArTau (AtLabel "kx") ExRoot), 6)
      , ("phi-meet wraps its inner count", ExPhiMeet Nothing 1 (ExDispatch ExRoot (AtLabel "x")), 3)
      , ("phi-meet with label wraps its inner count", ExPhiMeet (Just "m") 2 ExRoot, 1)
      , ("phi-again wraps its inner count", ExPhiAgain Nothing 1 (ExDispatch ExRoot (AtLabel "x")), 3)
      , ("phi-again with label wraps its inner count", ExPhiAgain (Just "m") 2 ExRoot, 1)
      , ("bare bytes falls into the catch-all", ExBytes BtEmpty, 1)
      ]
      ( \(desc, expr, expected) ->
          it desc $ unNodeCount (countNodes expr) `shouldBe` expected
      )

expressionHashes :: Spec
expressionHashes = do
  describe "countNodes counts shared terms without overflowing" $ do
    let doubled inner = ExFormation [BiTau AtRho inner, BiTau (AtLabel "qa") inner]
        deep = iterate doubled (ExFormation [BiLambda (FnSymbol 3)]) !! 60
    it "counts every occurrence in the shared structure" $
      countNodes deep `shouldBe` NodeCount (12 * 2 ^ (60 :: Int) - 7)
    it "exceeds a finite node limit" $
      countNodes deep `shouldSatisfy` (> NodeCount 1000000)
    it "counts a dispatch and an application over the large term" $
      countNodes (ExDispatch (ExApplication deep (ArTau AtPhi deep)) AtRho)
        `shouldBe` NodeCount (24 * 2 ^ (60 :: Int) - 8)

  describe "hashExpression" $ do
    it
      "hashes every Expression/Binding/Bytes/Attribute/Argument/Function constructor without collisions"
      $ let exprs =
              [ ExFormation []
              , ExFormation [BiTau AtRho ExRoot]
              , ExFormation [BiVoid AtPhi]
              , ExFormation [BiDelta BtEmpty]
              , ExFormation [BiDelta (BtOne "FF")]
              , ExFormation [BiDelta (BtMany ["00", "01"])]
              , ExFormation [BiDelta (BtMeta "b")]
              , ExFormation [BiLambda (Function "Func")]
              , ExFormation [BiLambda (FnMeta "F")]
              , ExFormation [BiMeta "M"]
              , ExXi
              , ExRoot
              , ExTermination
              , ExApplication ExRoot (ArTau AtRho ExXi)
              , ExApplication ExRoot (ArTau (AtLabel "x") ExXi)
              , ExApplication ExRoot (ArTau (AtMeta "A") ExXi)
              , ExDispatch ExRoot (AtLabel "x")
              , ExDispatch ExRoot AtPhi
              , ExDispatch ExRoot AtRho
              , ExDispatch ExRoot AtLambda
              , ExDispatch ExRoot AtDelta
              , ExDispatch ExRoot (AtMeta "m")
              , ExMeta "e"
              , ExMeta "f"
              , ExPhiMeet (Just "m") 2 ExRoot
              , ExPhiMeet Nothing 2 ExRoot
              , ExPhiMeet Nothing 3 ExRoot
              , ExPhiAgain (Just "m") 2 ExRoot
              , ExPhiAgain Nothing 2 ExRoot
              , ExPhiAgain Nothing 3 ExRoot
              , ExBytes BtEmpty
              , ExBytes (BtOne "FF")
              , ExBytes (BtMany ["00", "FF"])
              , ExBytes (BtMeta "b")
              ]
            hashes = map hashExpression exprs
         in nub hashes `shouldBe` hashes

    it "produces different hashes for a couple of hand-picked distinct expressions" $ do
      hashExpression ExRoot `shouldNotBe` hashExpression ExXi
      hashExpression (ExDispatch ExRoot (AtLabel "x"))
        `shouldNotBe` hashExpression (ExDispatch ExRoot (AtLabel "y"))

  describe "alike" $ do
    let application :: [Int] -> Expression
        application idxs =
          ExApplication
            (ExDispatch ExRoot (AtLabel "f"))
            (ArTau (AtLabel "x") (ExFormation (map (BiLambda . FnSymbol) idxs)))
    it "does not tell apart two terms that differ by a bijective renaming of symbols" $
      alike (application [1, 2]) (application [7, 3]) `shouldBe` True
    it "does not take two terms that differ by a datum for the same" $
      alike
        (ExFormation [BiDelta (BtOne "01"), BiLambda (FnSymbol 4)])
        (ExFormation [BiDelta (BtOne "02"), BiLambda (FnSymbol 9)])
        `shouldBe` False
    it "does not map one symbol to two others" $
      alike (application [1, 1]) (application [1, 2]) `shouldBe` False
    it "does not map two symbols to one other" $
      alike (application [5, 6]) (application [8, 8]) `shouldBe` False
    it "does not take two terms that differ by a λ name for the same" $
      alike (ExFormation [BiLambda (Function "L_one")]) (ExFormation [BiLambda (Function "L_two")])
        `shouldBe` False
    it "does not take two terms that differ by an attribute for the same" $
      alike (ExDispatch (application [3]) (AtLabel "a")) (ExDispatch (application [3]) (AtLabel "b"))
        `shouldBe` False

shapeAndData :: Spec
shapeAndData = do
  describe "hashShape" $ do
    it "does not tell apart two terms that differ by symbols alone" $
      hashShape (ExFormation [BiTau (AtLabel "n") (ExFormation [BiLambda (FnSymbol 3)])])
        `shouldBe` hashShape (ExFormation [BiTau (AtLabel "n") (ExFormation [BiLambda (FnSymbol 5)])])
    it "does not hash two terms differing by a datum alike" $
      hashShape (ExFormation [BiDelta (BtOne "0A")])
        `shouldNotBe` hashShape (ExFormation [BiDelta (BtOne "0B")])
    it "hashes a term holding the level below it twice without walking it as a tree" $ do
      let doubled :: Expression -> Expression
          doubled inner = ExFormation [BiTau AtRho inner, BiTau (AtLabel "x") inner]
          deep = iterate doubled (ExFormation [BiLambda (FnSymbol 1)]) !! 60
      hashShape deep
        `shouldBe` hashShape (doubled (iterate doubled (ExFormation [BiLambda (FnSymbol 2)]) !! 59))

  describe "BaseObject pattern" $ do
    it "constructs a Q-dispatch expression" $
      BaseObject "bytes" `shouldBe` ExDispatch ExRoot (AtLabel "bytes")

    forM_
      [
        ( "matches a Q-dispatch expression, extracting the label"
        , ExDispatch ExRoot (AtLabel "number")
        , Just "number"
        )
      , ("does not match a non-Q-dispatch expression", ExDispatch ExXi (AtLabel "number"), Nothing)
      ]
      ( \(desc, expr, expected) ->
          it desc $
            let matched = case expr of
                  BaseObject label -> Just label
                  _ -> Nothing
             in matched `shouldBe` expected
      )

  describe "dataBytes" $
    it "builds the bytes-object formation carrying the given bytes" $
      dataBytes (BtOne "48")
        `shouldBe` ExApplication
          (ExDispatch ExRoot (AtLabel "bytes"))
          (ArTau AtPhi (ExFormation [BiDelta (BtOne "48")]))

dataPatterns :: Spec
dataPatterns =
  describe "DataObject/DataString/DataNumber pattern" $ do
    it "constructs the phi-named, unwrapped form" $
      DataString (BtOne "48")
        `shouldBe` ExApplication
          (ExDispatch ExRoot (AtLabel "string"))
          (ArTau AtPhi (dataBytes (BtOne "48")))

    forM_
      [
        ( "matches the phi-named, unwrapped form"
        , ExApplication (ExDispatch ExRoot (AtLabel "string")) (ArTau AtPhi (dataBytes (BtOne "48")))
        , Just (BtOne "48")
        )
      ,
        ( "matches the legacy as-bytes name on the outer binding"
        , ExApplication
            (ExDispatch ExRoot (AtLabel "string"))
            (ArTau (AtLabel "as-bytes") (dataBytes (BtOne "48")))
        , Just (BtOne "48")
        )
      ,
        ( "matches the named form with a phi-again-wrapped outer object"
        , ExApplication
            (ExPhiAgain Nothing 1 (ExDispatch ExRoot (AtLabel "string")))
            (ArTau (AtLabel "as-bytes") (dataBytes (BtOne "48")))
        , Just (BtOne "48")
        )
      ,
        ( "matches the named form with a phi-again-wrapped inner bytes formation"
        , ExApplication
            (ExDispatch ExRoot (AtLabel "number"))
            ( ArTau
                (AtLabel "as-bytes")
                ( ExApplication
                    (ExDispatch ExRoot (AtLabel "bytes"))
                    (ArTau (AtLabel "data") (ExPhiAgain Nothing 1 (ExFormation [BiDelta (BtOne "05")])))
                )
            )
        , Just (BtOne "05")
        )
      ]
      ( \(desc, expr, expected) ->
          it desc $
            let matched = case expr of
                  DataString bts -> Just bts
                  DataNumber bts -> Just bts
                  _ -> Nothing
             in matched `shouldBe` expected
      )

    forM_
      [
        ( "does not match when the outer object is not a base object (matchOuter fails)"
        , ExApplication ExRoot (ArTau (AtLabel "as-bytes") (dataBytes (BtOne "48")))
        )
      ,
        ( "does not match when the inner object is not an application (matchInner fails)"
        , ExApplication (ExDispatch ExRoot (AtLabel "string")) (ArTau (AtLabel "as-bytes") ExRoot)
        )
      ,
        ( "does not match when the inner base object is not 'bytes' (matchesBytes fails)"
        , ExApplication
            (ExDispatch ExRoot (AtLabel "string"))
            ( ArTau
                (AtLabel "as-bytes")
                ( ExApplication
                    (ExDispatch ExRoot (AtLabel "other"))
                    (ArTau AtPhi (ExFormation [BiDelta (BtOne "48")]))
                )
            )
        )
      ,
        ( "does not match when the bytes formation has the wrong shape (matchFormation fails)"
        , ExApplication
            (ExDispatch ExRoot (AtLabel "string"))
            ( ArTau
                (AtLabel "as-bytes")
                ( ExApplication
                    (ExDispatch ExRoot (AtLabel "bytes"))
                    (ArTau (AtLabel "data") (ExFormation [BiDelta (BtOne "48"), BiVoid AtRho]))
                )
            )
        )
      ]
      ( \(desc, expr) ->
          it desc $
            let matched = case expr of
                  DataObject label bts -> Just (label, bts)
                  _ -> Nothing
             in matched `shouldBe` Nothing
      )

bindingAttributes :: Spec
bindingAttributes = do
  describe "attributeFromBinding" $
    forM_
      [ ("BiTau yields its attribute", BiTau AtRho ExRoot, Just AtRho)
      , ("BiVoid yields its attribute", BiVoid AtPhi, Just AtPhi)
      , ("BiDelta yields AtDelta", BiDelta BtEmpty, Just AtDelta)
      , ("BiLambda yields AtLambda", BiLambda (Function "F"), Just AtLambda)
      , ("BiMeta yields Nothing", BiMeta "B", Nothing)
      ]
      (\(desc, binding, expected) -> it desc (attributeFromBinding binding `shouldBe` expected))

  describe "inert" $ do
    it "takes a formation of dispatches off ξ and Φ for inert" $
      inert
        ( ExFormation
            [ BiTau (AtLabel "kv") (ExDispatch ExXi (AtLabel "ob"))
            , BiTau (AtLabel "zu") (ExApplication (ExDispatch ExRoot (AtLabel "ny")) (ArTau (AtLabel "q") ExXi))
            , BiLambda (Function "L_wy")
            ]
        )
        `shouldBe` True
    it "takes a formation binding a name and an application of a name for inert" $
      inert
        ( ExFormation
            [ BiTau (AtLabel "le🌵") (ExMeta "n·4")
            , BiTau
                (AtLabel "ow")
                (ExApplication (ExDispatch (ExMeta "n·2·7") (AtLabel "ka")) (ArTau (AtLabel "is") (ExMeta "n·9")))
            ]
        )
        `shouldBe` True
    it "does not take a meta other than a name for inert" $
      inert (ExFormation [BiTau (AtLabel "mu") (ExMeta "e4")]) `shouldBe` False
    it "does not take a dispatch on a formation for inert" $
      inert (ExDispatch (ExFormation [BiTau (AtLabel "hm") ExRoot]) (AtLabel "hm")) `shouldBe` False
    it "does not take an application of ⊥ for inert" $
      inert (ExApplication ExTermination (ArTau (AtLabel "zwei") ExXi)) `shouldBe` False
    it "does not take a formation holding both λ and Δ for inert" $
      inert (ExFormation [BiDelta (BtOne "3F"), BiVoid AtRho, BiLambda (Function "L_ep")])
        `shouldBe` False
    it "does not take a formation holding a redex deep inside for inert" $
      inert
        ( ExFormation
            [ BiTau (AtLabel "ix") (ExFormation [BiTau (AtLabel "gu") (ExDispatch ExTermination (AtLabel "sa"))])
            ]
        )
        `shouldBe` False
    it "does not take a formation holding a binding meta for inert" $
      inert (ExFormation [BiVoid (AtLabel "ro"), BiMeta "B4"]) `shouldBe` False

freeXi :: Spec
freeXi =
  describe "xiFree" $ do
    let walked :: Expression -> Bool
        walked = \case
          ExFormation _ -> True
          ExRoot -> True
          ExTermination -> True
          ExMeta meta -> isName meta
          ExApplication expr (ArTau _ arg) -> walked expr && walked arg
          ExDispatch expr _ -> walked expr
          _ -> False
    prop "tells a term holds no ξ as a walk over the whole term does" $ \(Grown term) ->
      xiFree term `shouldBe` walked term
    forM_
      [ ("takes a dispatch off a name for free of ξ", ExDispatch (ExMeta "n·7") (AtLabel "zo"), True)
      ,
        ( "takes a dispatch off a formation holding ξ for free of ξ"
        , ExDispatch (ExFormation [BiTau (AtLabel "wy") ExXi]) (AtLabel "wy")
        , True
        )
      ,
        ( "does not take an argument of a meta other than a name for free of ξ"
        , ExApplication ExRoot (ArTau (AtLabel "ku") (ExMeta "e3"))
        , False
        )
      ,
        ( "does not take an argument of bytes for free of ξ"
        , ExApplication (ExDispatch ExRoot (AtLabel "qo")) (ArTau (AtLabel "ma") (ExBytes (BtOne "1F")))
        , False
        )
      ,
        ( "does not take a dispatch off a φ meet for free of ξ"
        , ExDispatch (ExPhiMeet Nothing 2 ExRoot) (AtLabel "ib")
        , False
        )
      ]
      (\(desc, term, expected) -> it desc (xiFree term `shouldBe` expected))
    it "tells a term holding the level below it twice holds no ξ without walking it as a tree" $ do
      let doubled :: Expression -> Expression
          doubled inner =
            ExApplication
              (ExApplication (ExDispatch ExRoot (AtLabel "pw")) (ArTau (AtLabel "ty") inner))
              (ArTau (AtLabel "ga") inner)
          deep :: Expression
          deep = iterate doubled (ExDispatch (ExMeta "n·4") (AtLabel "ri")) !! 60
      timeout 10000000 (evaluate (xiFree deep)) `shouldReturn` Just True

termProperties :: Spec
termProperties = do
  describe "ground" $ do
    let walked :: Expression -> Bool
        walked = \case
          ExFormation _ -> True
          ExRoot -> True
          ExTermination -> True
          ExApplication expr (ArTau _ arg) -> walked expr && walked arg
          ExDispatch expr _ -> walked expr
          _ -> False
    prop "tells a term holds no ξ and no meta as a walk over the whole term does" $ \(Grown term) ->
      ground term `shouldBe` walked term
    forM_
      [
        ( "takes a call of a path with a formation for ground"
        , ExApplication
            (ExDispatch ExRoot (AtLabel "vu"))
            (ArTau (AtLabel "ef") (ExFormation [BiTau (AtLabel "ix") ExXi]))
        , True
        )
      , ("does not take a name for ground", ExMeta "n·3", False)
      , ("does not take a dispatch off a name for ground", ExDispatch (ExMeta "n·5") (AtLabel "go"), False)
      ,
        ( "does not take an argument holding ξ for ground"
        , ExApplication ExRoot (ArTau (AtLabel "yo") (ExDispatch ExXi (AtLabel "pa")))
        , False
        )
      ,
        ( "does not take a dispatch off bytes for ground"
        , ExDispatch (ExBytes (BtOne "2C")) (AtLabel "du")
        , False
        )
      ]
      (\(desc, term, expected) -> it desc (ground term `shouldBe` expected))
    it "tells a term holding the level below it twice is ground without walking it as a tree" $ do
      let doubled :: Expression -> Expression
          doubled inner =
            ExApplication
              (ExApplication (ExDispatch ExRoot (AtLabel "xe")) (ArTau (AtLabel "um") inner))
              (ArTau (AtLabel "sy") inner)
          deep :: Expression
          deep = iterate doubled (ExDispatch ExTermination (AtLabel "oj")) !! 60
      timeout 10000000 (evaluate (ground deep)) `shouldReturn` Just True

  describe "distinct" $ do
    it "takes a formation of different attributes for distinct" $
      distinct
        (ExFormation [BiVoid (AtLabel "ka"), BiTau (AtLabel "ak") ExXi, BiLambda (Function "L_ok")])
        `shouldBe` True
    it "does not take a formation carrying one attribute twice for distinct" $
      distinct (ExFormation [BiVoid (AtLabel "ka"), BiTau AtPhi ExXi, BiTau (AtLabel "ka") ExRoot])
        `shouldBe` False

  describe "relocated" $ do
    it "puts the chosen binding after all the others" $
      spelled
        ( relocated
            (ExFormation [BiVoid (AtLabel "ka"), BiTau AtRho ExRoot, BiDelta (BtOne "0C")])
            (BiTau AtRho ExRoot)
        )
        `shouldBe` [BiVoid (AtLabel "ka"), BiDelta (BtOne "0C"), BiTau AtRho ExRoot]
    it "leaves a formation ending with the chosen binding in its order" $
      spelled (relocated (ExFormation [BiVoid (AtLabel "uf"), BiTau AtPhi ExXi]) (BiTau AtPhi ExXi))
        `shouldBe` [BiVoid (AtLabel "uf"), BiTau AtPhi ExXi]
    it "adds no binding the formation does not hold" $
      spelled (relocated (ExFormation [BiVoid (AtLabel "uf"), BiVoid AtRho]) (BiTau (AtLabel "uf") ExXi))
        `shouldBe` [BiVoid (AtLabel "uf"), BiVoid AtRho]
    prop "is equal to a formation built anew of the same bindings" $
      \(Grown term) ->
        let bds = spelled term
         in [relocated term bd | bd <- bds] `shouldBe` [ExFormation (spelled (relocated term bd)) | bd <- bds]
    prop "carries the facts a formation built anew of the same bindings would" $
      \(Grown term) ->
        let bds = spelled term
         in [facts (relocated term bd) | bd <- bds]
              `shouldBe` [facts (ExFormation (spelled (relocated term bd))) | bd <- bds]

equalityAndRendering :: Spec
equalityAndRendering = do
  describe "repeated" $ do
    it "finds the attribute the bindings carry for the second time" $
      repeated [BiVoid (AtLabel "wz"), BiDelta (BtOne "0C"), BiTau (AtLabel "zw") ExXi, BiDelta BtEmpty]
        `shouldBe` Just AtDelta
    it "does not find a repeat among hundreds of distinct labels" $
      repeated [BiVoid (AtLabel (T.pack ('q' : show idx))) | idx <- [3 :: Int, 10 .. 2900]]
        `shouldBe` Nothing

  describe "Expression equality" $ do
    it "does not tell apart two formations built apart of the same parts" $
      ExFormation [BiTau (AtLabel "lu") (ExDispatch ExXi (AtLabel "op")), BiVoid AtRho]
        `shouldBe` ExFormation [BiTau (AtLabel "lu") (ExDispatch ExXi (AtLabel "op")), BiVoid AtRho]
    it "tells apart two formations that differ deep inside" $
      ExFormation [BiTau (AtLabel "lu") (ExDispatch ExXi (AtLabel "op"))]
        `shouldNotBe` ExFormation [BiTau (AtLabel "lu") (ExDispatch ExXi (AtLabel "po"))]

  describe "symbols" $ do
    it "names every symbol once, in the order it first stands" $
      symbols
        ( ExFormation
            [ BiTau (AtLabel "mo") (ExFormation [BiLambda (FnSymbol 8)])
            , BiTau (AtLabel "ar") (ExFormation [BiLambda (FnSymbol 2)])
            , BiTau (AtLabel "si") (ExFormation [BiLambda (FnSymbol 8)])
            ]
        )
        `shouldBe` [8, 2]
    it "walks every distinct term once in a term holding the level below it twice" $ do
      let doubled :: Expression -> Expression
          doubled inner =
            ExFormation
              [ BiTau AtRho inner
              , BiTau (AtLabel "ku") (ExApplication (ExDispatch inner (AtLabel "te")) (ArTau (AtLabel "of") inner))
              ]
          deep :: Expression
          deep =
            iterate
              doubled
              (ExFormation [BiLambda (FnSymbol 5), BiTau (AtLabel "ny") (ExFormation [BiLambda (FnSymbol 4)])])
              !! 60
      timeout 10000000 (let found = symbols deep in found <$ evaluate (length found))
        `shouldReturn` Just [5, 4]
    it "looks behind the names a term holds" $ do
      let look :: T.Text -> Maybe Expression
          look "n·6" = Just (ExDispatch (ExMeta "n·7") (AtLabel "жэ"))
          look "n·7" = Just (ExFormation [BiLambda (FnSymbol 31)])
          look _ = Nothing
      symbols'
        look
        ( ExFormation
            [ BiTau (AtLabel "øm") (ExMeta "n·6")
            , BiTau (AtLabel "wé") (ExFormation [BiLambda (FnSymbol 17)])
            , BiTau (AtLabel "çu") (ExMeta "n·8")
            ]
        )
        `shouldBe` [31, 17]

  describe "Expression Show instance" $
    it "does not show what a node carries besides its parts" $
      show
        (ExApplication (ExDispatch ExXi (AtLabel "yb")) (ArTau (AtLabel "kl") (ExFormation [BiVoid AtRho])))
        `shouldBe` "ExApplication (ExDispatch ExXi yb) (ArTau kl (ExFormation [BiVoid ρ]))"

liftingAndShuffling :: Spec
liftingAndShuffling = do
  describe "lifted" $ do
    it "raises every symbol above the floor by the offset" $
      symbols
        ( lifted
            4
            7
            ( ExApplication
                (ExFormation [BiLambda (FnSymbol 5)])
                (ArTau (AtLabel "wo") (ExFormation [BiTau AtPhi (ExFormation [BiLambda (FnSymbol 9)])]))
            )
        )
        `shouldBe` [12, 16]
    it "does not raise a symbol at the floor or under it" $
      symbols
        ( lifted
            4
            7
            ( ExDispatch
                (ExFormation [BiLambda (FnSymbol 4), BiTau (AtLabel "qe") (ExFormation [BiLambda (FnSymbol 2)])])
                (AtLabel "ke")
            )
        )
        `shouldBe` [4, 2]
    it "does not touch a term carrying no symbol" $
      lifted
        0
        3
        ( ExFormation
            [ BiTau (AtLabel "ul") (ExDispatch ExXi (AtLabel "ha"))
            , BiLambda (Function "L_up")
            , BiDelta (BtOne "1F")
            ]
        )
        `shouldBe` ExFormation
          [ BiTau (AtLabel "ul") (ExDispatch ExXi (AtLabel "ha"))
          , BiLambda (Function "L_up")
          , BiDelta (BtOne "1F")
          ]

  describe "intact" $ do
    it "hands back the whole where the part is the one it had" $
      intact [BiVoid (AtLabel "zu")] (ExDispatch ExXi (AtLabel "old")) ExFormation [BiVoid (AtLabel "zu")]
        `shouldBe` ExDispatch ExXi (AtLabel "old")
    it "makes the whole anew where the part differs" $
      intact [BiVoid (AtLabel "zu")] (ExDispatch ExXi (AtLabel "old")) ExFormation [BiVoid (AtLabel "ri")]
        `shouldBe` ExFormation [BiVoid (AtLabel "ri")]

  describe "suffixed" $ do
    it "changes the items the walk changes and keeps the others" $
      suffixed
        (\item -> Just (if item == BiVoid (AtLabel "ko") then BiVoid (AtLabel "mu") else item))
        [BiVoid (AtLabel "ax"), BiVoid (AtLabel "ko"), BiVoid (AtLabel "ep")]
        `shouldBe` Just [BiVoid (AtLabel "ax"), BiVoid (AtLabel "mu"), BiVoid (AtLabel "ep")]
    it "answers the list it was given where the walk changes nothing" $
      suffixed Just [BiVoid (AtLabel "yi"), BiDelta (BtOne "2D")]
        `shouldBe` Just [BiVoid (AtLabel "yi"), BiDelta (BtOne "2D")]
    it "fails where the walk fails" $
      suffixed
        (\item -> if item == BiVoid (AtLabel "os") then Nothing else Just item)
        [BiVoid (AtLabel "ig"), BiVoid (AtLabel "os")]
        `shouldBe` Nothing
  describe "a term with the bindings of every formation shuffled" $ do
    prop "is equal to the term" $ \(Shuffled (one, two)) ->
      one `shouldBe` two
    prop "is ordered as equal to the term" $ \(Shuffled (one, two)) ->
      compare one two `shouldBe` EQ
    prop "hashes as the term does" $ \(Shuffled (one, two)) ->
      hashExpression one `shouldBe` hashExpression two
    prop "hashes its shape as the term does" $ \(Shuffled (one, two)) ->
      hashShape one `shouldBe` hashShape two
    prop "is alike the term" $ \(Shuffled (one, two)) ->
      alike one two `shouldBe` True
    prop "pairs its symbols with those of the term as the term pairs them with itself" $ \(Shuffled (one, two)) ->
      bijection one two `shouldBe` bijection one one

renaming :: Spec
renaming = do
  describe "mute" $
    forM_
      [ ("a path", ExDispatch ExRoot (AtLabel "oz"), True)
      ,
        ( "a formation holding data and a function"
        , ExFormation
            [ BiDelta (BtOne "5C")
            , BiTau (AtLabel "uk") (ExFormation [BiLambda (Function "L_hum")])
            , BiVoid AtRho
            ]
        , True
        )
      ,
        ( "a symbol in a binding"
        , ExFormation [BiTau (AtLabel "ha") (ExFormation [BiLambda (FnSymbol 31)])]
        , False
        )
      ,
        ( "a symbol in an argument"
        , ExApplication ExRoot (ArTau (AtLabel "yo") (ExFormation [BiLambda (FnSymbol 14)]))
        , False
        )
      , ("a name", ExDispatch (ExMeta "n·12") (AtLabel "ag"), False)
      ]
      ( \(desc, term, expected) ->
          it ("tells whether symbols may stand in " ++ desc) $ mute term `shouldBe` expected
      )
  describe "bijection" $ do
    it "pairs the symbols of two terms holding a part twice per level at once" $ do
      let doubled :: Expression -> Expression
          doubled inner =
            ExFormation
              [ BiTau AtRho inner
              , BiTau (AtLabel "zu") (ExApplication (ExDispatch inner (AtLabel "ob")) (ArTau (AtLabel "if") inner))
              ]
          left :: Expression
          left = iterate doubled (ExFormation [BiLambda (FnSymbol 17)]) !! 60
          right :: Expression
          right = iterate doubled (ExFormation [BiLambda (FnSymbol 23)]) !! 60
      timeout 10000000 (evaluate (bijection left right)) `shouldReturn` Just (Just (Map.singleton 17 23))
    it "never walks a part without symbols that both terms hold" $ do
      let chain :: Expression
          chain = iterate (`ExDispatch` AtLabel "gu") ExRoot !! 100000
          form :: Int -> Expression
          form idx = ExFormation [BiLambda (FnSymbol idx), BiTau (AtLabel "eb") chain]
      timeout
        10000000
        ( evaluate
            (length (filter (== Just (Map.singleton 2 3)) [bijection (form 2) (form idx) | idx <- [1 .. 10000]]))
        )
        `shouldReturn` Just 1
    it "refuses a part held twice that faces two parts of other symbols" $ do
      let shared :: Expression
          shared = ExDispatch (ExFormation [BiLambda (FnSymbol 6)]) (AtLabel "ny")
      bijection
        (ExFormation [BiTau (AtLabel "ep") shared, BiTau (AtLabel "ol") shared])
        ( ExFormation
            [ BiTau (AtLabel "ep") shared
            , BiTau (AtLabel "ol") (ExDispatch (ExFormation [BiLambda (FnSymbol 9)]) (AtLabel "ny"))
            ]
        )
        `shouldBe` Nothing

placewiseMatching :: Spec
placewiseMatching =
  describe "placewise" $ do
    it "pairs the places of two terms holding a part twice per level at once" $ do
      let doubled :: Expression -> Expression
          doubled inner = ExFormation [BiTau AtRho inner, BiTau (AtLabel "wy") inner]
          left :: Expression
          left = iterate doubled (ExDispatch ExRoot (AtLabel "ra")) !! 60
          right :: Expression
          right = iterate doubled (ExDispatch ExRoot (AtLabel "ku")) !! 60
      timeout
        10000000
        ( evaluate
            ( fmap
                Map.size
                (placewise (const Nothing) (\one _ -> one == ExDispatch ExRoot (AtLabel "ra")) left right)
            )
        )
        `shouldReturn` Just (Just 1)
    it "pairs a bare symbol with a name standing for a bare symbol" $
      placewise
        (\name -> if name == "n·7" then Just (ExFormation [BiLambda (FnSymbol 41)]) else Nothing)
        (\_ _ -> True)
        (ExFormation [BiLambda (FnSymbol 13)])
        (ExMeta "n·7")
        `shouldSatisfy` (/= Nothing)
    it "refuses a term facing a name standing for a bare symbol" $
      placewise
        (\name -> if name == "n·3" then Just (ExFormation [BiLambda (FnSymbol 29)]) else Nothing)
        (\_ _ -> True)
        ( ExApplication
            (ExDispatch ExRoot (AtLabel "bits"))
            (ArTau AtPhi (ExFormation [BiLambda (FnSymbol 8)]))
        )
        (ExMeta "n·3")
        `shouldBe` Nothing

spelled :: Expression -> [Binding]
spelled (ExFormation bds) = bds
spelled _ = []

facts :: Expression -> ((Int, Int, NodeCount), (Bool, Bool, Bool, Bool))
facts term =
  ( (hashExpression term, hashShape term, countNodes term)
  , (inert term, distinct term, xiFree term, ground term)
  )
