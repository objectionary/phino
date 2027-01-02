{-# LANGUAGE OverloadedStrings #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module MatcherSpec where

import AST
import Control.Exception (evaluate)
import Control.Monad (forM_)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Text qualified as T
import Grown (Grown (..))
import Matcher
import System.Timeout (timeout)
import Test.Hspec
  ( Example (Arg)
  , Expectation
  , Spec
  , SpecWith
  , describe
  , it
  , shouldBe
  , shouldReturn
  , shouldSatisfy
  )
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck (NonNegative (..))

substs :: [[(T.Text, MetaValue)]] -> [Subst]
substs = map (Subst . Map.mapKeys Named . Map.fromList)

test ::
  (a -> a -> [Subst]) ->
  [(String, a, a, [Subst])] ->
  SpecWith (Arg Expectation)
test function useCases =
  forM_ useCases $ \(desc, ptn, tgt, expected) ->
    it desc $ function ptn tgt `shouldBe` expected

spec :: Spec
spec = do
  patternMatches
  crowdedBindings
  unorderedBindings
  orderedBindings
  anonymousMetas
  reachableTerms
  substitutionsAndHits
  pinnedSites
  sharedTerms
  ruleChoices
  where
    dot :: Expression
    dot = ExDispatch (ExFormation [BiMeta "B1", BiTau (AtMeta "t1") (ExMeta "n1")]) (AtMeta "t1")
    crowd :: Int -> Expression
    crowd size =
      ExFormation
        [ BiTau (AtLabel (T.pack ("d" <> show idx))) (ExFormation [BiDelta (BtOne "00")]) | idx <- [1 .. size]
        ]
    substitutionsAndHits = do
      describe "combine" $
        forM_
          [ ("combines two empty substitutions", substEmpty, substEmpty, Just substEmpty)
          ,
            ( "combines two empty substs built directly from an empty map"
            , Subst Map.empty
            , Subst Map.empty
            , Just substEmpty
            )
          ,
            ( "combines an empty subst with a single-entry one"
            , substEmpty
            , Subst (Map.singleton (Named "at") (MvAttribute AtPhi))
            , Just (Subst (Map.singleton (Named "at") (MvAttribute AtPhi)))
            )
          ,
            ( "combines two substs with disjoint keys"
            , Subst (Map.singleton (Named "first") (MvAttribute AtPhi))
            , Subst (Map.singleton (Named "second") (MvBytes (BtOne "00")))
            , Just
                (Subst (Map.fromList [(Named "first", MvAttribute AtPhi), (Named "second", MvBytes (BtOne "00"))]))
            )
          ,
            ( "keeps a shared key when both substs agree on its value"
            , Subst (Map.fromList [(Named "first", MvAttribute AtRho), (Named "second", MvAttribute AtPhi)])
            , Subst (Map.singleton (Named "first") (MvAttribute AtRho))
            , Just
                (Subst (Map.fromList [(Named "first", MvAttribute AtRho), (Named "second", MvAttribute AtPhi)]))
            )
          ,
            ( "returns Nothing when a shared key disagrees"
            , Subst (Map.singleton (Named "x") (MvAttribute AtPhi))
            , Subst (Map.singleton (Named "x") (MvAttribute AtRho))
            , Nothing
            )
          ,
            ( "returns Nothing for the whole merge when any key conflicts"
            , Subst (Map.fromList [(Named "x", MvAttribute AtRho), (Named "y", MvBytes (BtOne "1F"))])
            , Subst (Map.singleton (Named "x") (MvAttribute AtPhi))
            , Nothing
            )
          ]
          (\(desc, first, second, expected) -> it desc (combine first second `shouldBe` expected))

      describe "matchBindings: a meta binding over a crowded formation" $
        it "dont cut the target anew at every index a meta binding may end at" $ do
          matched <-
            timeout 5000000 (evaluate (length (matchExpression dot (ExDispatch (crowd 3000) (AtLabel "d1")))))
          matched `shouldBe` Just 1

      describe "matchExpressionDeep'" $ do
        it "does not look inside an inert term for a redex" $
          matchExpressionDeep'
            True
            (ExMeta "e1")
            (ExFormation [BiTau (AtLabel "oq") (ExDispatch ExXi (AtLabel "ze"))])
            `shouldBe` []
        it "looks inside an inert term for what is no redex" $
          length
            ( matchExpressionDeep'
                False
                (ExMeta "e1")
                (ExFormation [BiTau (AtLabel "oq") (ExDispatch ExXi (AtLabel "ze"))])
            )
            `shouldBe` 3
        it "finds a redex standing beside an inert term" $
          matchExpressionDeep'
            True
            (ExDispatch ExTermination (AtMeta "t1"))
            ( ExFormation
                [ BiTau (AtLabel "ux") (ExFormation [BiVoid AtRho])
                , BiTau (AtLabel "xu") (ExDispatch ExTermination (AtLabel "vo"))
                ]
            )
            `shouldBe` substs [[("t1", MvAttribute (AtLabel "vo"))]]
    pinnedSites = do
      describe "reachable'" $
        it "does not reach into an inert term for a redex" $
          reachable' True (ExMeta "e1") (ExDispatch (ExDispatch ExRoot (AtLabel "gh")) (AtLabel "hg"))
            `shouldBe` False

      describe "pinned" $
        it "writes the attribute in place of its meta wherever the meta stands" $
          pinned
            (AtMeta "t1")
            (AtLabel "wk")
            (ExFormation [BiMeta "B1", BiTau (AtMeta "t1") (ExDispatch ExXi (AtMeta "t1")), BiVoid (AtMeta "t2")])
            `shouldBe` ExFormation
              [BiMeta "B1", BiTau (AtLabel "wk") (ExDispatch ExXi (AtLabel "wk")), BiVoid (AtMeta "t2")]

      describe "matchExpression' of a dispatch naming a meta attribute" $
        it "binds the attribute the dispatch names and nothing else" $
          matchExpression'
            dot
            ( ExDispatch
                (ExFormation [BiTau (AtLabel "pa") ExRoot, BiTau (AtLabel "ap") ExXi, BiVoid AtRho])
                (AtLabel "ap")
            )
            `shouldBe` substs
              [
                [ ("B1", MvBindings [BiTau (AtLabel "pa") ExRoot, BiVoid AtRho])
                , ("t1", MvAttribute (AtLabel "ap"))
                , ("n1", MvExpression ExXi)
                ]
              ]
      describe "sites" $ do
        it "finds the places a rule matches at in the order the deep matcher finds them" $
          map
            fst
            ( sites
                False
                (\expr -> [() | ExDispatch _ _ <- [expr]])
                (ExDispatch (ExFormation [BiTau (AtLabel "wq") (ExDispatch ExXi (AtLabel "h"))]) (AtLabel "r"))
            )
            `shouldBe` [ ExDispatch (ExFormation [BiTau (AtLabel "wq") (ExDispatch ExXi (AtLabel "h"))]) (AtLabel "r")
                       , ExDispatch ExXi (AtLabel "h")
                       ]
        it "finds a place the term holds twice once" $
          sites False (\expr -> [() | ExXi <- [expr]]) (ExApplication ExXi (ArTau (AtLabel "ag") ExXi))
            `shouldBe` [(ExXi, ())]
        it "keeps what the rule makes of a place beside it, once for every way it matches" $
          sites
            False
            (\expr -> [idx | ExXi <- [expr], idx <- [7, 3 :: Int]])
            (ExApplication ExRoot (ArTau (AtLabel "u") ExXi))
            `shouldBe` [(ExXi, 7), (ExXi, 3)]
        it "never looks inside an inert term when the rule is a redex" $
          sites
            True
            (\expr -> [() | ExXi <- [expr]])
            (ExFormation [BiTau (AtLabel "zk") (ExFormation [BiDelta (BtOne "1F")])])
            `shouldBe` []

patternMatches :: Spec
patternMatches = do
  describe "matchExpressionDeep: expression => expression => [substitution]" $
    test
      matchExpressionDeep
      (deepMatches ++ bindingMatches)

  describe "matchAttribute: attribute => attribute => substitution" $
    forM_
      [ ("!t => ^ => [(!t >> ^)]", AtMeta "t", AtRho, substs [[("t", MvAttribute AtRho)]])
      , ("!t => @ => [(!t >> @)]", AtMeta "t", AtPhi, substs [[("t", MvAttribute AtPhi)]])
      ]
      ( \(desc, ptn, tgt, expected) ->
          it desc $ matchAttribute ptn tgt `shouldBe` expected
      )

  describe "matchFunction: function => function => substitution" $
    forM_
      [
        ( "!f => Func => [(!f >> Func)]"
        , FnMeta "f"
        , Function "Func"
        , substs [[("f", MvFunction (Function "Func"))]]
        )
      , ("Func => Func => [()]", Function "Func", Function "Func", substs [[]])
      , ("Func => Other => []", Function "Func", Function "Other", substs [])
      ]
      ( \(desc, ptn, tgt, expected) ->
          it desc $ matchFunction ptn tgt `shouldBe` expected
      )

  describe "matchExpression': phi-meet/phi-again nodes" $
    forM_
      [
        ( "PhiMeet(same prefix/idx) matches its inner expression"
        , ExPhiMeet (Just "p") 1 ExRoot
        , ExPhiMeet (Just "p") 1 ExRoot
        , substs [[]]
        )
      ,
        ( "PhiMeet with different idx does not match"
        , ExPhiMeet (Just "p") 1 ExRoot
        , ExPhiMeet (Just "p") 2 ExRoot
        , substs []
        )
      ,
        ( "PhiMeet with different prefix does not match"
        , ExPhiMeet (Just "p") 1 ExRoot
        , ExPhiMeet (Just "q") 1 ExRoot
        , substs []
        )
      ,
        ( "PhiAgain(same prefix/idx) matches its inner expression"
        , ExPhiAgain Nothing 0 ExXi
        , ExPhiAgain Nothing 0 ExXi
        , substs [[]]
        )
      ,
        ( "PhiAgain with different idx does not match"
        , ExPhiAgain Nothing 0 ExXi
        , ExPhiAgain Nothing 1 ExXi
        , substs []
        )
      ]
      ( \(desc, ptn, tgt, expected) ->
          it desc $ matchExpression' ptn tgt `shouldBe` expected
      )

  describe "MetaValue Eq instance" $
    it "takes two lists of the same bindings in another order for the same bindings" $
      MvBindings [BiVoid (AtLabel "gu"), BiTau (AtLabel "ni") ExXi]
        `shouldBe` MvBindings [BiTau (AtLabel "ni") ExXi, BiVoid (AtLabel "gu")]
  where
    deepMatches =
      [
        ( "Q => [[ @ -> Q, ^ -> Q ]] => [(), ()]"
        , ExRoot
        , ExFormation [BiTau AtPhi ExRoot, BiTau AtRho ExRoot]
        , substs [[], []]
        )
      ,
        ( "Q.!t => [[ @ -> Q.y, ^ -> [[ a -> Q.w ]], @ -> Q.y ]] => [(t >> y), (t >> w), (t >> y)]"
        , ExDispatch ExRoot (AtMeta "t")
        , ExFormation
            [ BiTau AtPhi (ExDispatch ExRoot (AtLabel "y"))
            , BiTau AtRho (ExFormation [BiTau (AtLabel "a") (ExDispatch ExRoot (AtLabel "w"))])
            , BiTau AtPhi (ExDispatch ExRoot (AtLabel "y"))
            ]
        , substs
            [ [("t", MvAttribute (AtLabel "y"))]
            , [("t", MvAttribute (AtLabel "w"))]
            , [("t", MvAttribute (AtLabel "y"))]
            ]
        )
      ,
        ( "[[!t -> Q.org.!t]] => [[f -> [[x -> Q.org.x]], t -> [[y -> Q.org.y]] => [(!t >> x), (!t >> y)]"
        , ExFormation [BiTau (AtMeta "t") (ExDispatch (ExDispatch ExRoot (AtLabel "org")) (AtMeta "t"))]
        , ExFormation
            [ BiTau
                (AtLabel "f")
                (ExFormation [BiTau (AtLabel "x") (ExDispatch (ExDispatch ExRoot (AtLabel "org")) (AtLabel "x"))])
            , BiTau
                (AtLabel "t")
                (ExFormation [BiTau (AtLabel "y") (ExDispatch (ExDispatch ExRoot (AtLabel "org")) (AtLabel "y"))])
            ]
        , substs [[("t", MvAttribute (AtLabel "x"))], [("t", MvAttribute (AtLabel "y"))]]
        )
      ,
        ( "!e => [[x -> Q]] => [(!e >> [[x -> Q]] ), (!e >> Q)]"
        , ExMeta "e"
        , ExFormation [BiTau (AtLabel "x") ExRoot]
        , substs
            [ [("e", MvExpression (ExFormation [BiTau (AtLabel "x") ExRoot]))]
            , [("e", MvExpression ExRoot)]
            ]
        )
      ,
        ( "!e.!t => Q.org.eolang => [(!e >> Q.org, !t >> eolang), (!e >> Q, !t >> org)]"
        , ExDispatch (ExMeta "e") (AtMeta "t")
        , ExDispatch (ExDispatch ExRoot (AtLabel "org")) (AtLabel "eolang")
        , substs
            [ [("e", MvExpression (ExDispatch ExRoot (AtLabel "org"))), ("t", MvAttribute (AtLabel "eolang"))]
            , [("e", MvExpression ExRoot), ("t", MvAttribute (AtLabel "org"))]
            ]
        )
      ]
    bindingMatches =
      [
        ( "⟦!B1, !t ↦ ∅⟧.!t => ⟦ x ↦ ξ.t, t ↦ ∅ ⟧.t(ρ ↦ ⟦ x ↦ ξ.t, t ↦ ∅ ⟧) => [(!B1 >> ⟦x ↦ ξ.t⟧, !t >> t)]"
        , ExDispatch (ExFormation [BiMeta "B1", BiVoid (AtMeta "t")]) (AtMeta "t")
        , ExApplication
            ( ExDispatch
                ( ExFormation
                    [ BiTau (AtLabel "x") (ExDispatch ExXi (AtLabel "t"))
                    , BiVoid (AtLabel "t")
                    ]
                )
                (AtLabel "t")
            )
            ( ArTau
                AtRho
                ( ExFormation
                    [ BiTau (AtLabel "x") (ExDispatch ExXi (AtLabel "t"))
                    , BiVoid (AtLabel "t")
                    ]
                )
            )
        , substs
            [
              [ ("B1", MvBindings [BiTau (AtLabel "x") (ExDispatch ExXi (AtLabel "t"))])
              , ("t", MvAttribute (AtLabel "t"))
              ]
            ]
        )
      ,
        ( "somebody"
        , ExFormation
            [ BiTau
                (AtLabel "i1")
                ( ExFormation
                    [ BiTau (AtLabel "a") (ExMeta "e0")
                    , BiTau (AtLabel "b") (ExMeta "e-first")
                    ]
                )
            , BiTau
                (AtLabel "i2")
                ( ExFormation
                    [ BiTau (AtLabel "a") (ExMeta "e0")
                    , BiTau (AtLabel "b") (ExMeta "e-second")
                    ]
                )
            ]
        , ExFormation
            [ BiTau
                (AtLabel "i1")
                ( ExFormation
                    [ BiTau (AtLabel "a") ExRoot
                    , BiTau (AtLabel "b") ExXi
                    ]
                )
            , BiTau
                (AtLabel "i2")
                ( ExFormation
                    [ BiTau (AtLabel "a") ExRoot
                    , BiTau (AtLabel "b") (ExFormation [BiVoid AtPhi])
                    ]
                )
            ]
        , substs
            [
              [ ("e0", MvExpression ExRoot)
              , ("e-first", MvExpression ExXi)
              , ("e-second", MvExpression (ExFormation [BiVoid AtPhi]))
              ]
            ]
        )
      ]

crowdedBindings :: Spec
crowdedBindings =
  describe "crowded" $ do
    it "finds a formation holding two binding metas deep in a term" $
      crowded
        ( ExDispatch
            ( ExFormation
                [BiTau (AtLabel "pe") (ExFormation [BiMeta "B1", BiVoid (AtLabel "lo"), BiAny (Slot "B" 3)])]
            )
            (AtLabel "pe")
        )
        `shouldBe` True
    it "does not find one where every formation holds one binding meta" $
      crowded
        ( ExApplication
            (ExFormation [BiMeta "B1", BiVoid (AtLabel "lo")])
            (ArTau (AtLabel "lo") (ExFormation [BiMeta "B2"]))
        )
        `shouldBe` False

unorderedBindings :: Spec
unorderedBindings =
  describe "matchBindings in any order: [binding] => [binding] => substitution" $
    test
      (matchBindings Unordered)
      [
        ( "[[]] => [[]] => ()"
        , []
        , []
        , substs [[]]
        )
      ,
        ( "[[!B]] => T:[[x -> ?, D> 01-, L> Func]] => (!B >> T)"
        , [BiMeta "B"]
        , [BiVoid (AtLabel "x"), BiDelta (BtOne "01"), BiLambda (Function "Func")]
        , substs
            [[("B", MvBindings [BiVoid (AtLabel "x"), BiDelta (BtOne "01"), BiLambda (Function "Func")])]]
        )
      ,
        ( "[[D> 4E-]] => [[D> 4E-, L> Gq]] => []"
        , [BiDelta (BtOne "4E")]
        , [BiDelta (BtOne "4E"), BiLambda (Function "Gq")]
        , substs []
        )
      ,
        ( "[[L> Wd, D> 7A-]] => [[D> 7A-, L> Wd]] => ()"
        , [BiLambda (Function "Wd"), BiDelta (BtOne "7A")]
        , [BiDelta (BtOne "7A"), BiLambda (Function "Wd")]
        , substs [[]]
        )
      ,
        ( "[[ok -> ?, !B]] => [[ve -> ?, ok -> ?]] => (!B >> [[ve -> ?]])"
        , [BiVoid (AtLabel "ok"), BiMeta "B"]
        , [BiVoid (AtLabel "ve"), BiVoid (AtLabel "ok")]
        , substs [[("B", MvBindings [BiVoid (AtLabel "ve")])]]
        )
      ,
        ( "[[!B1, jo -> ?]] => [[jo -> ?, wy -> Q]] => (!B1 >> [[wy -> Q]])"
        , [BiMeta "B1", BiVoid (AtLabel "jo")]
        , [BiVoid (AtLabel "jo"), BiTau (AtLabel "wy") ExRoot]
        , substs [[("B1", MvBindings [BiTau (AtLabel "wy") ExRoot])]]
        )
      ,
        ( "[[!B, !t -> ?]] => [[ar -> ?, fi -> ?, mu -> ?]] => [(!t >> ar, !B >> [[fi, mu]]), (!t >> fi, !B >> [[ar, mu]]), (!t >> mu, !B >> [[ar, fi]])]"
        , [BiMeta "B", BiVoid (AtMeta "t")]
        , [BiVoid (AtLabel "ar"), BiVoid (AtLabel "fi"), BiVoid (AtLabel "mu")]
        , substs
            [
              [ ("t", MvAttribute (AtLabel "ar"))
              , ("B", MvBindings [BiVoid (AtLabel "fi"), BiVoid (AtLabel "mu")])
              ]
            ,
              [ ("t", MvAttribute (AtLabel "fi"))
              , ("B", MvBindings [BiVoid (AtLabel "ar"), BiVoid (AtLabel "mu")])
              ]
            ,
              [ ("t", MvAttribute (AtLabel "mu"))
              , ("B", MvBindings [BiVoid (AtLabel "ar"), BiVoid (AtLabel "fi")])
              ]
            ]
        )
      ,
        ( "[[!x -> ?, !y -> ?]] => [[ce -> ?, ub -> ?]] => [(!x >> ce, !y >> ub), (!x >> ub, !y >> ce)]"
        , [BiVoid (AtMeta "x"), BiVoid (AtMeta "y")]
        , [BiVoid (AtLabel "ce"), BiVoid (AtLabel "ub")]
        , substs
            [ [("x", MvAttribute (AtLabel "ce")), ("y", MvAttribute (AtLabel "ub"))]
            , [("x", MvAttribute (AtLabel "ub")), ("y", MvAttribute (AtLabel "ce"))]
            ]
        )
      ,
        ( "[[ha -> ?]] => [[ha -> ?, ri -> ?]] => []"
        , [BiVoid (AtLabel "ha")]
        , [BiVoid (AtLabel "ha"), BiVoid (AtLabel "ri")]
        , substs []
        )
      ,
        ( "[[!B1, sa -> ?, !B2]] => [[sa -> ?, ku -> ?]] => []"
        , [BiMeta "B1", BiVoid (AtLabel "sa"), BiMeta "B2"]
        , [BiVoid (AtLabel "sa"), BiVoid (AtLabel "ku")]
        , substs []
        )
      ]

orderedBindings :: Spec
orderedBindings = do
  describe "matchBindings in order: [binding] => [binding] => substitution" $
    test
      (matchBindings Ordered)
      (bindingPatterns ++ oneAttributeSplits ++ twoAttributeSplits)

  describe "matchExpression: expression => pattern => substitution" $
    test
      matchExpression'
      [ ("$ => $ => [()]", ExXi, ExXi, substs [[]])
      , ("Q => Q => [()]", ExRoot, ExRoot, substs [[]])
      ,
        ( "!e => Q => [(!e >> Q)]"
        , ExMeta "e"
        , ExRoot
        , substs [[("e", MvExpression ExRoot)]]
        )
      ,
        ( "!e => Q.org(x -> $) => [(!e >> Q.org(x -> $))]"
        , ExMeta "e"
        , ExApplication (ExDispatch ExRoot (AtLabel "org")) (ArTau (AtLabel "x") ExXi)
        , substs
            [ [("e", MvExpression (ExApplication (ExDispatch ExRoot (AtLabel "org")) (ArTau (AtLabel "x") ExXi)))]
            ]
        )
      ,
        ( "!e1.x => Q.org.x => [(!e1 >> Q.org)]"
        , ExDispatch (ExMeta "e1") (AtLabel "x")
        , ExDispatch (ExDispatch ExRoot (AtLabel "org")) (AtLabel "x")
        , substs [[("e1", MvExpression (ExDispatch ExRoot (AtLabel "org")))]]
        )
      ,
        ( "!e.org.!t => $.org.x => [(!e >> $, !t >> x)]"
        , ExDispatch (ExDispatch (ExMeta "e") (AtLabel "org")) (AtMeta "t")
        , ExDispatch (ExDispatch ExXi (AtLabel "org")) (AtLabel "x")
        , substs [[("e", MvExpression ExXi), ("t", MvAttribute (AtLabel "x"))]]
        )
      ,
        ( "[[!t -> !e, !B]].!t => [[x -> Q, y -> $]].x => [(!t >> x, !e >> Q, !B >> [y -> $])]"
        , ExDispatch (ExFormation [BiTau (AtMeta "t") (ExMeta "e"), BiMeta "B"]) (AtMeta "t")
        , ExDispatch
            ( ExFormation
                [ BiTau (AtLabel "x") ExRoot
                , BiTau (AtLabel "y") ExXi
                ]
            )
            (AtLabel "x")
        , substs
            [
              [ ("t", MvAttribute (AtLabel "x"))
              , ("e", MvExpression ExRoot)
              , ("B", MvBindings [BiTau (AtLabel "y") ExXi])
              ]
            ]
        )
      ,
        ( "[[!B1, !t ↦ !e1]](!t ↦ !e2) => ⟦ t ↦ ξ.k, x ↦ ξ.t, k ↦ ∅ ⟧(x ↦ ξ) => [(!B1 >> [[ t -> $.k, k -> ? ]], !t >> x, !e1 >> $.t, !e2 >> $)]"
        , ExApplication
            (ExFormation [BiMeta "B1", BiTau (AtMeta "t") (ExMeta "e1")])
            (ArTau (AtMeta "t") (ExMeta "e2"))
        , ExApplication
            ( ExFormation
                [ BiTau (AtLabel "t") (ExDispatch ExXi (AtLabel "k"))
                , BiTau (AtLabel "x") (ExDispatch ExXi (AtLabel "t"))
                , BiVoid (AtLabel "k")
                ]
            )
            (ArTau (AtLabel "x") ExXi)
        , substs
            [
              [ ("B1", MvBindings [BiTau (AtLabel "t") (ExDispatch ExXi (AtLabel "k")), BiVoid (AtLabel "k")])
              , ("t", MvAttribute (AtLabel "x"))
              , ("e1", MvExpression (ExDispatch ExXi (AtLabel "t")))
              , ("e2", MvExpression ExXi)
              ]
            ]
        )
      ]
  where
    bindingPatterns =
      [
        ( "[[]] => [[]] => ()"
        , []
        , []
        , substs [[]]
        )
      ,
        ( "[[!B]] => T:[[x -> ?, D> 01-, L> Func]] => (!B >> T)"
        , [BiMeta "B"]
        , [BiVoid (AtLabel "x"), BiDelta (BtOne "01"), BiLambda (Function "Func")]
        , substs
            [[("B", MvBindings [BiVoid (AtLabel "x"), BiDelta (BtOne "01"), BiLambda (Function "Func")])]]
        )
      ,
        ( "[[D> 00-]] => [[D> 00-, L> Func]] => []"
        , [BiDelta (BtOne "00")]
        , [BiDelta (BtOne "00"), BiLambda (Function "Func")]
        , substs []
        )
      ,
        ( "[[y -> ?, !t -> ?]] => [[y -> ?, x -> ?]] => (!t >> x)"
        , [BiVoid (AtLabel "y"), BiVoid (AtMeta "t")]
        , [BiVoid (AtLabel "y"), BiVoid (AtLabel "x")]
        , substs [[("t", MvAttribute (AtLabel "x"))]]
        )
      ,
        ( "[[!B, x -> ?]] => [[x -> ?]] => (!B >> [[]])"
        , [BiMeta "B", BiVoid (AtLabel "x")]
        , [BiVoid (AtLabel "x")]
        , substs [[("B", MvBindings [])]]
        )
      ,
        ( "[[!B1, x -> ?, !B2]] => [[x -> ?, y -> ?]] => (!B1 >> [[]], !B2 >> [[y -> ?]])"
        , [BiMeta "B1", BiVoid (AtLabel "x"), BiMeta "B2"]
        , [BiVoid (AtLabel "x"), BiVoid (AtLabel "y")]
        , substs [[("B1", MvBindings []), ("B2", MvBindings [BiVoid (AtLabel "y")])]]
        )
      ,
        ( "[[!B1, !x -> ?, !B2]] => [[y -> ?, D> -> 00-, L> Func]] => (!x >> y, !B1 >> [[]], !B2 >> [[D> -> 00-, L> Func]])"
        , [BiMeta "B1", BiVoid (AtMeta "x"), BiMeta "B2"]
        , [BiVoid (AtLabel "y"), BiDelta (BtOne "00"), BiLambda (Function "Func")]
        , substs
            [
              [ ("B1", MvBindings [])
              , ("B2", MvBindings [BiDelta (BtOne "00"), BiLambda (Function "Func")])
              , ("x", MvAttribute (AtLabel "y"))
              ]
            ]
        )
      ,
        ( "[[!x -> ?, !y -> ?]] => [[a -> ?, b -> ?]] => (!x >> a, !y >> b)"
        , [BiVoid (AtMeta "x"), BiVoid (AtMeta "y")]
        , [BiVoid (AtLabel "a"), BiVoid (AtLabel "b")]
        , substs [[("x", MvAttribute (AtLabel "a")), ("y", MvAttribute (AtLabel "b"))]]
        )
      ,
        ( "[[t -> ?, !B]] => [[t -> ?, x -> Q, y -> $]] => (!B >> [[x -> Q, y -> $]])"
        , [BiVoid (AtLabel "t"), BiMeta "B"]
        , [BiVoid (AtLabel "t"), BiTau (AtLabel "x") ExRoot, BiTau (AtLabel "y") ExXi]
        , substs [[("B", MvBindings [BiTau (AtLabel "x") ExRoot, BiTau (AtLabel "y") ExXi])]]
        )
      ,
        ( "[[!B, z -> Q]] => [[x -> Q, y -> $, z -> Q]] => (!B >> [[x -> Q, y -> $]])"
        , [BiMeta "B", BiTau (AtLabel "z") ExRoot]
        , [BiTau (AtLabel "x") ExRoot, BiTau (AtLabel "y") ExXi, BiTau (AtLabel "z") ExRoot]
        , substs [[("B", MvBindings [BiTau (AtLabel "x") ExRoot, BiTau (AtLabel "y") ExXi])]]
        )
      ,
        ( "[[L> Func, D> 00-]] => [[D> 00-, L> Func]] => []"
        , [BiLambda (Function "Func"), BiDelta (BtOne "00")]
        , [BiDelta (BtOne "00"), BiLambda (Function "Func")]
        , substs []
        )
      ,
        ( "[[t -> ?, !B]] => [[x -> ?, t -> ?]] => []"
        , [BiVoid (AtLabel "t"), BiMeta "B"]
        , [BiVoid (AtLabel "x"), BiVoid (AtLabel "t")]
        , substs []
        )
      ,
        ( "[[!B, !t -> ?]] => [[x -> ?, y -> ?]] => (!t >> y, !B >> [[ x -> ? ]] )"
        , [BiMeta "B", BiVoid (AtMeta "t")]
        , [BiVoid (AtLabel "x"), BiVoid (AtLabel "y")]
        , substs [[("t", MvAttribute (AtLabel "y")), ("B", MvBindings [BiVoid (AtLabel "x")])]]
        )
      ]
    oneAttributeSplits =
      [
        ( "[[!B1, !t -> ?, !B2]] => [[ x -> ?, y -> ?, z -> ? ]] => [(!B1 >> [[]], !t >> x, !B2 >> [[ y -> ?, z -> ? ]]), (...), (...)]"
        , [BiMeta "B1", BiVoid (AtMeta "t"), BiMeta "B2"]
        , [BiVoid (AtLabel "x"), BiVoid (AtLabel "y"), BiVoid (AtLabel "z")]
        , substs
            [
              [ ("B1", MvBindings [])
              , ("t", MvAttribute (AtLabel "x"))
              , ("B2", MvBindings [BiVoid (AtLabel "y"), BiVoid (AtLabel "z")])
              ]
            ,
              [ ("B1", MvBindings [BiVoid (AtLabel "x")])
              , ("t", MvAttribute (AtLabel "y"))
              , ("B2", MvBindings [BiVoid (AtLabel "z")])
              ]
            ,
              [ ("B1", MvBindings [BiVoid (AtLabel "x"), BiVoid (AtLabel "y")])
              , ("t", MvAttribute (AtLabel "z"))
              , ("B2", MvBindings [])
              ]
            ]
        )
      ]
    twoAttributeSplits =
      [
        ( "[[!B1, !t1 -> ?, !B2, !t2 -> ?, !B3]] => [[ a -> ?, b -> ?, x -> ?, y -> ?, z -> ? ]] => [10 substs]"
        , [BiMeta "B1", BiVoid (AtMeta "t1"), BiMeta "B2", BiVoid (AtMeta "t2"), BiMeta "B3"]
        ,
          [ BiVoid (AtLabel "a")
          , BiVoid (AtLabel "b")
          , BiVoid (AtLabel "x")
          , BiVoid (AtLabel "y")
          , BiVoid (AtLabel "z")
          ]
        , substs
            [
              [ ("B1", MvBindings [])
              , ("t1", MvAttribute (AtLabel "a"))
              , ("B2", MvBindings [])
              , ("t2", MvAttribute (AtLabel "b"))
              , ("B3", MvBindings [BiVoid (AtLabel "x"), BiVoid (AtLabel "y"), BiVoid (AtLabel "z")])
              ]
            ,
              [ ("B1", MvBindings [])
              , ("t1", MvAttribute (AtLabel "a"))
              , ("B2", MvBindings [BiVoid (AtLabel "b")])
              , ("t2", MvAttribute (AtLabel "x"))
              , ("B3", MvBindings [BiVoid (AtLabel "y"), BiVoid (AtLabel "z")])
              ]
            ,
              [ ("B1", MvBindings [])
              , ("t1", MvAttribute (AtLabel "a"))
              , ("B2", MvBindings [BiVoid (AtLabel "b"), BiVoid (AtLabel "x")])
              , ("t2", MvAttribute (AtLabel "y"))
              , ("B3", MvBindings [BiVoid (AtLabel "z")])
              ]
            ,
              [ ("B1", MvBindings [])
              , ("t1", MvAttribute (AtLabel "a"))
              , ("B2", MvBindings [BiVoid (AtLabel "b"), BiVoid (AtLabel "x"), BiVoid (AtLabel "y")])
              , ("t2", MvAttribute (AtLabel "z"))
              , ("B3", MvBindings [])
              ]
            ,
              [ ("B1", MvBindings [BiVoid (AtLabel "a")])
              , ("t1", MvAttribute (AtLabel "b"))
              , ("B2", MvBindings [])
              , ("t2", MvAttribute (AtLabel "x"))
              , ("B3", MvBindings [BiVoid (AtLabel "y"), BiVoid (AtLabel "z")])
              ]
            ,
              [ ("B1", MvBindings [BiVoid (AtLabel "a")])
              , ("t1", MvAttribute (AtLabel "b"))
              , ("B2", MvBindings [BiVoid (AtLabel "x")])
              , ("t2", MvAttribute (AtLabel "y"))
              , ("B3", MvBindings [BiVoid (AtLabel "z")])
              ]
            ,
              [ ("B1", MvBindings [BiVoid (AtLabel "a")])
              , ("t1", MvAttribute (AtLabel "b"))
              , ("B2", MvBindings [BiVoid (AtLabel "x"), BiVoid (AtLabel "y")])
              , ("t2", MvAttribute (AtLabel "z"))
              , ("B3", MvBindings [])
              ]
            ,
              [ ("B1", MvBindings [BiVoid (AtLabel "a"), BiVoid (AtLabel "b")])
              , ("t1", MvAttribute (AtLabel "x"))
              , ("B2", MvBindings [])
              , ("t2", MvAttribute (AtLabel "y"))
              , ("B3", MvBindings [BiVoid (AtLabel "z")])
              ]
            ,
              [ ("B1", MvBindings [BiVoid (AtLabel "a"), BiVoid (AtLabel "b")])
              , ("t1", MvAttribute (AtLabel "x"))
              , ("B2", MvBindings [BiVoid (AtLabel "y")])
              , ("t2", MvAttribute (AtLabel "z"))
              , ("B3", MvBindings [])
              ]
            ,
              [ ("B1", MvBindings [BiVoid (AtLabel "a"), BiVoid (AtLabel "b"), BiVoid (AtLabel "x")])
              , ("t1", MvAttribute (AtLabel "y"))
              , ("B2", MvBindings [])
              , ("t2", MvAttribute (AtLabel "z"))
              , ("B3", MvBindings [])
              ]
            ]
        )
      ]

anonymousMetas :: Spec
anonymousMetas =
  describe "matches an anonymous meta independently at every occurrence" $
    forM_
      [
        ( "[[ !t -> !e, !t -> !e ]] => [[ a -> Q, b -> $ ]] => both bindings bind their own slots, in either order"
        , ExFormation
            [ BiTau (AtAny (Slot "t" 1)) (ExAny (Slot "e" 2))
            , BiTau (AtAny (Slot "t" 3)) (ExAny (Slot "e" 4))
            ]
        , ExFormation
            [ BiTau (AtLabel "a") ExRoot
            , BiTau (AtLabel "b") ExXi
            ]
        ,
          [ Subst
              ( Map.fromList
                  [ (Anon (Slot "t" 1), MvAttribute (AtLabel "a"))
                  , (Anon (Slot "e" 2), MvExpression ExRoot)
                  , (Anon (Slot "t" 3), MvAttribute (AtLabel "b"))
                  , (Anon (Slot "e" 4), MvExpression ExXi)
                  ]
              )
          , Subst
              ( Map.fromList
                  [ (Anon (Slot "t" 1), MvAttribute (AtLabel "b"))
                  , (Anon (Slot "e" 2), MvExpression ExXi)
                  , (Anon (Slot "t" 3), MvAttribute (AtLabel "a"))
                  , (Anon (Slot "e" 4), MvExpression ExRoot)
                  ]
              )
          ]
        )
      ,
        ( "[[ !t -> Q, !t -> Q ]] => [[ a -> Q ]] => no match, since one binding cannot fill two slots"
        , ExFormation
            [ BiTau (AtAny (Slot "t" 1)) ExRoot
            , BiTau (AtAny (Slot "t" 3)) ExRoot
            ]
        , ExFormation [BiTau (AtLabel "a") ExRoot]
        , []
        )
      ]
      (\(desc, ptn, tgt, expected) -> it desc (matchExpression ptn tgt `shouldBe` expected))

reachableTerms :: Spec
reachableTerms = do
  describe "reachable" $ do
    it "reaches a redex standing deep inside a formation" $
      reachable
        (ExDispatch (ExFormation [BiMeta "B1"]) (AtMeta "t1"))
        ( ExFormation
            [ BiTau
                (AtLabel "kw")
                (ExFormation [BiTau (AtLabel "zu") (ExDispatch (ExFormation []) (AtLabel "qo"))])
            ]
        )
        `shouldBe` True
    it "does not reach a dispatch whose head is no formation" $
      reachable
        (ExDispatch (ExFormation [BiMeta "B1"]) (AtMeta "t1"))
        (ExFormation [BiTau (AtLabel "kw") (ExDispatch (ExDispatch ExRoot (AtLabel "zu")) (AtLabel "qo"))])
        `shouldBe` False
    it "does not reach a formation lacking the λ the pattern asks for" $
      reachable
        (ExFormation [BiMeta "B1", BiLambda (FnMeta "f"), BiMeta "B2"])
        (ExFormation [BiTau (AtLabel "kw") (ExFormation [BiDelta (BtOne "9E")])])
        `shouldBe` False
    it "does not reach an application handing an attribute other than the one the pattern names" $
      reachable
        (ExApplication (ExFormation [BiMeta "B1"]) (ArTau AtRho (ExMeta "e1")))
        (ExApplication (ExFormation []) (ArTau (AtLabel "vy") ExRoot))
        `shouldBe` False
    it "reaches a redex in the argument of an application" $
      reachable
        (ExDispatch ExTermination (AtMeta "t"))
        ( ExApplication
            (ExDispatch ExRoot (AtLabel "hp"))
            (ArTau (AtLabel "yd") (ExDispatch ExTermination (AtLabel "ob")))
        )
        `shouldBe` True
    it "does not reach into a term the deep matcher never enters" $
      reachable
        (ExDispatch ExTermination (AtMeta "t"))
        (ExPhiMeet Nothing 3 (ExDispatch ExTermination (AtLabel "ob")))
        `shouldBe` False
    it "reaches any term with a bare meta" $
      reachable (ExMeta "e1") ExXi `shouldBe` True

  describe "fitting" $ do
    it "fits a dispatch of a formation holding the attribute the pattern names" $
      fitting
        (ExDispatch (ExFormation [BiMeta "B1", BiTau (AtMeta "t1") (ExMeta "e1"), BiMeta "B2"]) (AtMeta "t1"))
        (ExDispatch (ExFormation [BiVoid (AtLabel "wu"), BiTau (AtLabel "kx") ExRoot]) (AtLabel "kx"))
        `shouldBe` True
    it "does not fit a redex standing below the root" $
      fitting
        (ExDispatch (ExFormation [BiMeta "B1"]) (AtMeta "t1"))
        (ExFormation [BiTau (AtLabel "kw") (ExDispatch (ExFormation []) (AtLabel "qo"))])
        `shouldBe` False
    it "does not fit a dispatch of another attribute" $
      fitting
        (ExDispatch (ExMeta "e1") AtRho)
        (ExDispatch ExXi (AtLabel "zo"))
        `shouldBe` False
    it "does not fit a formation lacking the Δ the pattern asks for" $
      fitting
        (ExFormation [BiDelta (BtMeta "d1"), BiMeta "B1"])
        (ExFormation [BiLambda (Function "Lq"), BiVoid AtRho])
        `shouldBe` False

sharedTerms :: Spec
sharedTerms = do
  describe "matchExpressionOnce" $ do
    it "matches a part the term holds at every place of a doubling chain once" $ do
      let doubled :: Expression -> Expression
          doubled inner = ExFormation [BiTau (AtLabel "fe") inner, BiTau (AtLabel "nu") inner]
      matched <-
        timeout
          10000000
          ( evaluate
              ( length
                  ( matchExpressionOnce
                      False
                      (ExDispatch (ExMeta "e1") (AtLabel "zo"))
                      (iterate doubled (ExDispatch ExXi (AtLabel "zo")) !! 60)
                  )
              )
          )
      matched `shouldBe` Just 1
    it "matches every distinct part in the order the deep matcher meets them" $
      matchExpressionOnce
        False
        (ExDispatch (ExMeta "e1") (AtLabel "ky"))
        ( ExApplication
            (ExDispatch ExRoot (AtLabel "ky"))
            (ArTau (AtLabel "wa") (ExDispatch ExXi (AtLabel "ky")))
        )
        `shouldBe` [substSingle "e1" (MvExpression ExRoot), substSingle "e1" (MvExpression ExXi)]

  describe "reachable' over a doubling chain" $
    it "tells no pattern stands there, walking every distinct part once" $ do
      let doubled :: Expression -> Expression
          doubled inner = ExFormation [BiTau (AtLabel "sa") inner, BiTau (AtLabel "ve") inner]
      reached <-
        timeout
          10000000
          (evaluate (reachable' False (ExDispatch (ExMeta "e1") (AtLabel "ib")) (iterate doubled ExXi !! 60)))
      reached `shouldBe` Just False

  describe "spot" $ do
    prop "finds the first place equal to a part of the term, as sites does" $ \(Grown whole) (NonNegative idx) ->
      let parts = map fst (sites False (const [()]) whole)
          wanted = parts !! (idx `mod` length parts)
       in spot False wanted whole
            `shouldBe` fmap fst (listToMaybe (sites False (\expr -> [() | expr == wanted]) whole))
    prop "never finds a term inside an inert term when it looks for a redex, as sites does" $ \(Grown whole) (NonNegative idx) ->
      let parts = map fst (sites False (const [()]) whole)
          wanted = parts !! (idx `mod` length parts)
       in spot True wanted whole
            `shouldBe` fmap fst (listToMaybe (sites True (\expr -> [() | expr == wanted]) whole))
    it "spells the place as the term does, not as the term it looks for" $
      spot
        False
        (ExFormation [BiVoid (AtLabel "yo"), BiTau (AtLabel "eb") ExRoot])
        (ExDispatch (ExFormation [BiTau (AtLabel "eb") ExRoot, BiVoid (AtLabel "yo")]) (AtLabel "gu"))
        `shouldSatisfy` ( \found ->
                            fmap show found == Just (show (ExFormation [BiTau (AtLabel "eb") ExRoot, BiVoid (AtLabel "yo")]))
                        )
    it "finds a place after a part held twice at every level without walking it as a tree" $ do
      let doubled :: Expression -> Expression
          doubled half =
            ExApplication
              (ExDispatch ExXi (AtLabel "ri"))
              (ArTau (AtLabel "ow") (ExFormation [BiTau (AtLabel "fa") half, BiTau (AtLabel "ke") half]))
      timeout
        10000000
        ( evaluate
            ( spot
                False
                (ExDispatch ExRoot (AtLabel "lu"))
                ( ExFormation
                    [ BiTau (AtLabel "na") (iterate doubled ExXi !! 60)
                    , BiTau (AtLabel "pi") (ExDispatch ExRoot (AtLabel "lu"))
                    ]
                )
            )
        )
        `shouldReturn` Just (Just (ExDispatch ExRoot (AtLabel "lu")))

ruleChoices :: Spec
ruleChoices = do
  describe "hits" $ do
    it "finds every rule matching deep inside the term in the order one walk meets them" $
      hits
        [ (7, False, \_ expr -> [() | ExTermination <- [expr]])
        , (3, False, \_ expr -> [() | ExRoot <- [expr]])
        , (5, False, \_ expr -> [() | ExXi <- [expr]])
        ]
        Nothing
        (ExDispatch (ExApplication ExXi (ArTau (AtLabel "zw") ExTermination)) (AtLabel "y"))
        `shouldBe` [5, 7]
    it "walks every distinct part of a doubling chain once" $ do
      let doubled :: Expression -> Expression
          doubled inner = ExFormation [BiTau (AtLabel "co") inner, BiTau (AtLabel "di") inner]
      found <-
        timeout
          10000000
          ( evaluate
              ( length
                  (hits [(2, False, \_ expr -> [() | ExTermination <- [expr]])] Nothing (iterate doubled ExXi !! 60))
              )
          )
      found `shouldBe` Just 0
    it "never asks a rule that is a redex inside an inert term" $
      hits
        [(4, True, \_ expr -> [() | ExXi <- [expr]]), (9, False, \_ expr -> [() | ExXi <- [expr]])]
        Nothing
        (ExFormation [BiTau (AtLabel "zk") ExXi])
        `shouldBe` [9]
    it "hands the world to every rule it asks" $
      hits
        [(2, False, \universe _ -> [() | Just ExRoot <- [universe]])]
        (Just ExRoot)
        (ExDispatch ExXi (AtLabel "qo"))
        `shouldBe` [2]
    it "stops the walk at the first rule it finds" $
      take
        1
        ( hits
            [ (6, False, \_ expr -> [() | ExRoot <- [expr]])
            , (1, False, error "the walk went on past the first rule it found")
            ]
            Nothing
            ExRoot
        )
        `shouldBe` [6]
  describe "picks" $
    it "pairs every binding with all the others in their order" $
      picks [BiVoid (AtLabel "ow"), BiVoid AtRho, BiTau (AtLabel "wo") ExXi]
        `shouldBe` [ (BiVoid (AtLabel "ow"), [BiVoid AtRho, BiTau (AtLabel "wo") ExXi])
                   , (BiVoid AtRho, [BiVoid (AtLabel "ow"), BiTau (AtLabel "wo") ExXi])
                   , (BiTau (AtLabel "wo") ExXi, [BiVoid (AtLabel "ow"), BiVoid AtRho])
                   ]
