{-# LANGUAGE OverloadedStrings #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module ReplacerSpec where

import AST
import Control.Exception (evaluate)
import Control.Monad (forM_)
import Data.Text qualified as T
import Replacer
import System.Timeout (timeout)
import Test.Hspec (Example (Arg), Expectation, Spec, SpecWith, describe, it, shouldBe)

test ::
  ReplaceExpressionFunc ->
  [(String, Expression, [Expression], [Expression], Expression)] ->
  SpecWith (Arg Expectation)
test function useCases =
  forM_ useCases $ \(desc, expr, ptns, repls, res) ->
    it desc $ function (expr, ptns, map const repls) `shouldBe` res

spec :: Spec
spec = do
  replacementCases
  sharedSites
  nestedPatterns
  allOccurrences

replacementCases :: Spec
replacementCases = do
  describe "replace expression: ([Expression], [Expression]) => Expression" $
    test
      replaceExpression
      (subtreeReplacements ++ primitiveReplacements ++ nestedReplacements ++ partialReplacements)

  describe "replace expression fast: ([Expression], [Expression]) => Expression" $
    test
      replaceExpressionFast
      (nestedFastReplacements ++ bindingReplacements ++ argumentReplacements)

  describe "replace expression fast on edge cases" $
    test
      replaceExpressionFast
      [
        ( "Q -> [[ ^ -> ? ]] => [[ ^ -> ? ]] => [[ ^ -> [[ ^ -> ? ]] ]] => Q -> [[ ^ -> [[ ^ -> ? ]] ]]"
        , ExFormation [BiVoid AtRho]
        , [ExFormation [BiVoid AtRho]]
        , [ExFormation [BiTau AtRho (ExFormation [BiVoid AtRho])]]
        , ExFormation [BiTau AtRho (ExFormation [BiVoid AtRho])]
        )
      ,
        ( "Q -> [[a -> ?]] => ([[ ]], [[z -> Q]]) => Q -> [[z -> Q]] (empty pattern formation wholesale-replaces bindings)"
        , ExFormation [BiVoid (AtLabel "a")]
        , [ExFormation []]
        , [ExFormation [BiTau (AtLabel "z") ExRoot]]
        , ExFormation [BiTau (AtLabel "z") ExRoot]
        )
      ]

  describe "replace expression inside an inert term" $
    test
      replaceExpression
      [
        ( "Q -> [[ vt -> ξ.ek ]] => ([ξ.ek], [Φ]) => Q -> [[ vt -> Φ ]] (an inert pattern is still looked for inside an inert term)"
        , ExFormation [BiTau (AtLabel "vt") (ExDispatch ExXi (AtLabel "ek"))]
        , [ExDispatch ExXi (AtLabel "ek")]
        , [ExRoot]
        , ExFormation [BiTau (AtLabel "vt") ExRoot]
        )
      ,
        ( "Q -> [[ vt -> ξ.ek, te -> ⊥.ke ]] => ([⊥.ke], [Φ]) => Q -> [[ vt -> ξ.ek, te -> Φ ]] (a redex beside an inert term is replaced)"
        , ExFormation
            [ BiTau (AtLabel "vt") (ExDispatch ExXi (AtLabel "ek"))
            , BiTau (AtLabel "te") (ExDispatch ExTermination (AtLabel "ke"))
            ]
        , [ExDispatch ExTermination (AtLabel "ke")]
        , [ExRoot]
        , ExFormation [BiTau (AtLabel "vt") (ExDispatch ExXi (AtLabel "ek")), BiTau (AtLabel "te") ExRoot]
        )
      ]

  describe "replace expression around a shared inert term" $
    it "does not walk an inert term for the sites a replaced site may hold" $ do
      let shared =
            iterate (\inner -> ExFormation [BiTau (AtLabel "l") inner, BiTau (AtLabel "r") inner]) ExRoot !! 20
          nested = ExDispatch (ExFormation []) (AtLabel "go")
          site =
            ExDispatch
              ( ExFormation
                  ( BiTau (AtLabel "h") shared
                      : [BiTau (AtLabel (T.pack ("n" ++ show idx))) nested | idx <- [1 .. 1000 :: Int]]
                  )
              )
              (AtLabel "go")
          expr = ExFormation [BiTau (AtLabel "a") site, BiTau (AtLabel "b") nested]
      replaced <-
        timeout
          5000000
          ( evaluate
              ( replaceExpression (expr, site : replicate 1001 nested, map const (ExRoot : replicate 1001 ExXi))
                  == ExFormation [BiTau (AtLabel "a") ExRoot, BiTau (AtLabel "b") ExXi]
              )
          )
      replaced `shouldBe` Just True
  where
    subtreeReplacements =
      [
        ( "Q -> Q.y.x => ([Q.y], [$]) => Q -> $.x"
        , ExDispatch (ExDispatch ExRoot (AtLabel "y")) (AtLabel "x")
        , [ExDispatch ExRoot (AtLabel "y")]
        , [ExXi]
        , ExDispatch ExXi (AtLabel "x")
        )
      ,
        ( "Q -> [[x -> [[y -> $]], z -> [[w -> $]] ]] => ([[y -> $], [w -> $]], [Q.y, Q.w]) => Q -> [[x -> Q.y, z -> Q.w]]"
        , ExFormation
            [ BiTau (AtLabel "x") (ExFormation [BiTau (AtLabel "y") ExXi])
            , BiTau (AtLabel "z") (ExFormation [BiTau (AtLabel "w") ExXi])
            ]
        , [ExFormation [BiTau (AtLabel "y") ExXi], ExFormation [BiTau (AtLabel "w") ExXi]]
        , [ExDispatch ExRoot (AtLabel "y"), ExDispatch ExRoot (AtLabel "w")]
        , ExFormation
            [ BiTau (AtLabel "x") (ExDispatch ExRoot (AtLabel "y"))
            , BiTau (AtLabel "z") (ExDispatch ExRoot (AtLabel "w"))
            ]
        )
      , ("Q -> [[]] => ([], [$]) => X", ExFormation [], [], [ExXi], ExFormation [])
      ,
        ( "Q -> [[L> Func, D> 00-]] => ([ [[L> Func, D> 00-]] ], [Q]) => Q -> Q"
        , ExFormation [BiLambda (Function "Func"), BiDelta (BtOne "00")]
        , [ExFormation [BiLambda (Function "Func"), BiDelta (BtOne "00")]]
        , [ExRoot]
        , ExRoot
        )
      ,
        ( "Q -> Q.org.eolang => ([Q.org.eolang, Q.org], [$, $]) => $"
        , ExDispatch (ExDispatch ExRoot (AtLabel "org")) (AtLabel "eolang")
        ,
          [ ExDispatch (ExDispatch ExRoot (AtLabel "org")) (AtLabel "eolang")
          , ExDispatch ExRoot (AtLabel "org")
          ]
        , [ExXi, ExXi]
        , ExXi
        )
      ,
        ( "Q -> [[ x -> $.t, t -> ? ]].t(^ -> [[ x -> $.t, t -> ? ]]) => ([ [[ x -> $.t, t -> ? ]].t ], [T]) => T(^ -> [[ x -> $.t, t -> ? ]])"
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
        ,
          [ ExDispatch
              ( ExFormation
                  [ BiTau (AtLabel "x") (ExDispatch ExXi (AtLabel "t"))
                  , BiVoid (AtLabel "t")
                  ]
              )
              (AtLabel "t")
          ]
        , [ExTermination]
        , ExApplication
            ExTermination
            ( ArTau
                AtRho
                ( ExFormation
                    [ BiTau (AtLabel "x") (ExDispatch ExXi (AtLabel "t"))
                    , BiVoid (AtLabel "t")
                    ]
                )
            )
        )
      ]
    primitiveReplacements =
      [
        ( "Q -> T => ([], []) => Q -> T"
        , ExTermination
        , []
        , []
        , ExTermination
        )
      ,
        ( "Q -> $ => ([$], [Q]) => Q -> Q"
        , ExXi
        , [ExXi]
        , [ExRoot]
        , ExRoot
        )
      ,
        ( "Q -> [[D> --]] => ([[D> --]], [[[L> Функція]]]) => Q -> [[L> Функція]]"
        , ExFormation [BiDelta BtEmpty]
        , [ExFormation [BiDelta BtEmpty]]
        , [ExFormation [BiLambda (Function "Функція")]]
        , ExFormation [BiLambda (Function "Функція")]
        )
      ,
        ( "Q -> Q.プログラム => ([Q.プログラム], [$.コード]) => Q -> $.コード"
        , ExDispatch ExRoot (AtLabel "プログラム")
        , [ExDispatch ExRoot (AtLabel "プログラム")]
        , [ExDispatch ExXi (AtLabel "コード")]
        , ExDispatch ExXi (AtLabel "コード")
        )
      ,
        ( "Q -> [[^ -> T, @ -> T]] => ([T, T], [Q, $]) => Q -> [[^ -> Q, @ -> $]]"
        , ExFormation [BiTau AtRho ExTermination, BiTau AtPhi ExTermination]
        , [ExTermination, ExTermination]
        , [ExRoot, ExXi]
        , ExFormation [BiTau AtRho ExRoot, BiTau AtPhi ExXi]
        )
      ]
    nestedReplacements =
      [
        ( "Q -> [[x -> [[y -> Q]]]].x => ([[y -> Q]], [[[z -> $]]]) => Q -> [[x -> [[z -> $]]]].x"
        , ExDispatch
            (ExFormation [BiTau (AtLabel "x") (ExFormation [BiTau (AtLabel "y") ExRoot])])
            (AtLabel "x")
        , [ExFormation [BiTau (AtLabel "y") ExRoot]]
        , [ExFormation [BiTau (AtLabel "z") ExXi]]
        , ExDispatch
            (ExFormation [BiTau (AtLabel "x") (ExFormation [BiTau (AtLabel "z") ExXi])])
            (AtLabel "x")
        )
      ,
        ( "Q -> Q.a(b -> Q.c) => ([Q.a, Q.c], [$, T]) => Q -> $(b -> T)"
        , ExApplication
            (ExDispatch ExRoot (AtLabel "a"))
            (ArTau (AtLabel "b") (ExDispatch ExRoot (AtLabel "c")))
        , [ExDispatch ExRoot (AtLabel "a"), ExDispatch ExRoot (AtLabel "c")]
        , [ExXi, ExTermination]
        , ExApplication ExXi (ArTau (AtLabel "b") ExTermination)
        )
      ,
        ( "Q -> [[D> 00-01-02-]] => ([[D> 00-01-02-]], [[[D> FF-]]]) => Q -> [[D> FF-]]"
        , ExFormation [BiDelta (BtMany ["00", "01", "02"])]
        , [ExFormation [BiDelta (BtMany ["00", "01", "02"])]]
        , [ExFormation [BiDelta (BtOne "FF")]]
        , ExFormation [BiDelta (BtOne "FF")]
        )
      ,
        ( "Q -> [[@ -> $.x, ^ -> $.y]] => ([$.x, $.y], [T, Q]) => Q -> [[@ -> T, ^ -> Q]]"
        , ExFormation
            [BiTau AtPhi (ExDispatch ExXi (AtLabel "x")), BiTau AtRho (ExDispatch ExXi (AtLabel "y"))]
        , [ExDispatch ExXi (AtLabel "x"), ExDispatch ExXi (AtLabel "y")]
        , [ExTermination, ExRoot]
        , ExFormation [BiTau AtPhi ExTermination, BiTau AtRho ExRoot]
        )
      ,
        ( "Q -> Q.a.b.c => ([Q.a.b.c, Q.a.b, Q.a], [$, T, Q]) => Q -> $"
        , ExDispatch (ExDispatch (ExDispatch ExRoot (AtLabel "a")) (AtLabel "b")) (AtLabel "c")
        ,
          [ ExDispatch (ExDispatch (ExDispatch ExRoot (AtLabel "a")) (AtLabel "b")) (AtLabel "c")
          , ExDispatch (ExDispatch ExRoot (AtLabel "a")) (AtLabel "b")
          , ExDispatch ExRoot (AtLabel "a")
          ]
        , [ExXi, ExTermination, ExRoot]
        , ExXi
        )
      ,
        ( "Q -> Q.a(k -> Q.c) => ([Q.a, Q.c], [$, T]) => Q -> $(k -> T)"
        , ExApplication
            (ExDispatch ExRoot (AtLabel "a"))
            (ArTau (AtLabel "k") (ExDispatch ExRoot (AtLabel "c")))
        , [ExDispatch ExRoot (AtLabel "a"), ExDispatch ExRoot (AtLabel "c")]
        , [ExXi, ExTermination]
        , ExApplication ExXi (ArTau (AtLabel "k") ExTermination)
        )
      ]
    partialReplacements =
      [
        ( "Q -> Q.x => ([Q.x], []) => Q -> Q.x (replacements exhausted before patterns)"
        , ExDispatch ExRoot (AtLabel "x")
        , [ExDispatch ExRoot (AtLabel "x")]
        , []
        , ExDispatch ExRoot (AtLabel "x")
        )
      ,
        ( "Q -> [[a -> Q, b -> $]] => ([Q, $], [T]) => Q -> [[a -> T, b -> $]] (repls run out mid-bindings)"
        , ExFormation [BiTau (AtLabel "a") ExRoot, BiTau (AtLabel "b") ExXi]
        , [ExRoot, ExXi]
        , [ExTermination]
        , ExFormation [BiTau (AtLabel "a") ExTermination, BiTau (AtLabel "b") ExXi]
        )
      ,
        ( "Q -> [[D> --, b -> Q]] => ([Q], [$]) => Q -> [[D> --, b -> $]] (non-tau binding passed through)"
        , ExFormation [BiDelta BtEmpty, BiTau (AtLabel "b") ExRoot]
        , [ExRoot]
        , [ExXi]
        , ExFormation [BiDelta BtEmpty, BiTau (AtLabel "b") ExXi]
        )
      ]
    nestedFastReplacements =
      [
        ( "Q -> [[^ -> ?, @ -> ?, D> -> ?]] => [[ !B1, !t -> ?, !B2 ]] => [[ !B1, !t -> $, !B2 ]] => Q -> [[ ^ -> $, @ -> $, D> -> $ ]]"
        , ExFormation [BiVoid AtRho, BiVoid AtPhi, BiVoid AtDelta]
        , [ExFormation [BiVoid AtRho], ExFormation [BiVoid AtPhi], ExFormation [BiVoid AtDelta]]
        , [ExFormation [BiTau AtRho ExXi], ExFormation [BiTau AtPhi ExXi], ExFormation [BiTau AtDelta ExXi]]
        , ExFormation [BiTau AtRho ExXi, BiTau AtPhi ExXi, BiTau AtDelta ExXi]
        )
      ,
        ( "Q -> [[ ^ -> ? ]] => [[ !B1, !t -> ?, !B2 ]] => [[ !B1, !t -> [[ !t -> ? ]], !B2 ]] => Q -> [[ ^ -> [[ ^ -> ? ]] ]] (a replacement is not searched again with the pair it came from)"
        , ExFormation [BiVoid AtRho]
        , [ExFormation [BiVoid AtRho]]
        , [ExFormation [BiTau AtRho (ExFormation [BiVoid AtRho])]]
        , ExFormation [BiTau AtRho (ExFormation [BiVoid AtRho])]
        )
      ,
        ( "Q -> [[a -> [[b -> [[c -> [[d -> ?]]]]]]]] => ([[d -> ?]], [[d -> Q]]) => Q -> [[a -> [[b -> [[c -> [[d -> Q]]]]]]]] (a match deep inside is replaced)"
        , ExFormation
            [ BiTau
                (AtLabel "a")
                ( ExFormation
                    [BiTau (AtLabel "b") (ExFormation [BiTau (AtLabel "c") (ExFormation [BiVoid (AtLabel "d")])])]
                )
            ]
        , [ExFormation [BiVoid (AtLabel "d")]]
        , [ExFormation [BiTau (AtLabel "d") ExRoot]]
        , ExFormation
            [ BiTau
                (AtLabel "a")
                ( ExFormation
                    [BiTau (AtLabel "b") (ExFormation [BiTau (AtLabel "c") (ExFormation [BiTau (AtLabel "d") ExRoot])])]
                )
            ]
        )
      ,
        ( "Q -> [[x -> [[a -> ?]], y -> [[a -> ?]]]] => ([[a -> ?]], [[a -> $]]) => Q -> [[x -> [[a -> $]], y -> [[a -> ?]]]] (one pair replaces in one formation)"
        , ExFormation
            [ BiTau (AtLabel "x") (ExFormation [BiVoid (AtLabel "a")])
            , BiTau (AtLabel "y") (ExFormation [BiVoid (AtLabel "a")])
            ]
        , [ExFormation [BiVoid (AtLabel "a")]]
        , [ExFormation [BiTau (AtLabel "a") ExXi]]
        , ExFormation
            [ BiTau (AtLabel "x") (ExFormation [BiTau (AtLabel "a") ExXi])
            , BiTau (AtLabel "y") (ExFormation [BiVoid (AtLabel "a")])
            ]
        )
      ,
        ( "Q -> [[ ^ -> T ]](^ -> [[ ^ -> $]]).@ => [[ !B1, !t -> ?, !B2 ]] => [[ !B1, !t -> $, !B2 ]] => Q -> [[ ^ -> $ ]].@"
        , ExDispatch
            ( ExApplication
                (ExFormation [BiTau AtRho ExTermination])
                (ArTau AtRho (ExFormation [BiTau AtRho ExXi]))
            )
            AtPhi
        , [ExFormation [BiTau AtRho ExTermination], ExFormation [BiTau AtRho ExXi]]
        , [ExFormation [BiTau AtRho ExRoot], ExFormation [BiVoid AtPhi]]
        , ExDispatch
            (ExApplication (ExFormation [BiTau AtRho ExRoot]) (ArTau AtRho (ExFormation [BiVoid AtPhi])))
            AtPhi
        )
      ]
    bindingReplacements =
      [
        ( "Q -> [[ ]] => ([], []) => Q -> [[ ]]"
        , ExFormation []
        , []
        , []
        , ExFormation []
        )
      ,
        ( "Q -> $ => ([$], [T]) => Q -> $"
        , ExXi
        , [ExXi]
        , [ExTermination]
        , ExXi
        )
      ,
        ( "Q -> [[ a -> ?, b -> ?, c -> ? ]] => ([[a -> ?]], [[a -> Q]]) => Q -> [[a -> Q, b -> ?, c -> ?]]"
        , ExFormation [BiVoid (AtLabel "a"), BiVoid (AtLabel "b"), BiVoid (AtLabel "c")]
        , [ExFormation [BiVoid (AtLabel "a")]]
        , [ExFormation [BiTau (AtLabel "a") ExRoot]]
        , ExFormation [BiTau (AtLabel "a") ExRoot, BiVoid (AtLabel "b"), BiVoid (AtLabel "c")]
        )
      ,
        ( "Q -> [[ λ -> ?, D> 00- ]] => ([[λ -> ?]], [[λ -> $]]) => Q -> [[λ -> $, D> 00-]]"
        , ExFormation [BiVoid AtLambda, BiDelta (BtOne "00")]
        , [ExFormation [BiVoid AtLambda]]
        , [ExFormation [BiTau AtLambda ExXi]]
        , ExFormation [BiTau AtLambda ExXi, BiDelta (BtOne "00")]
        )
      ,
        ( "Q -> [[x -> [[y -> ?]]]].x => ([[y -> ?]], [[y -> Q]]) => Q -> [[x -> [[y -> Q]]]].x"
        , ExDispatch (ExFormation [BiTau (AtLabel "x") (ExFormation [BiVoid (AtLabel "y")])]) (AtLabel "x")
        , [ExFormation [BiVoid (AtLabel "y")]]
        , [ExFormation [BiTau (AtLabel "y") ExRoot]]
        , ExDispatch
            (ExFormation [BiTau (AtLabel "x") (ExFormation [BiTau (AtLabel "y") ExRoot])])
            (AtLabel "x")
        )
      ,
        ( "Q -> [[アイテム -> ?]] => ([[アイテム -> ?]], [[アイテム -> $]]) => Q -> [[アイテム -> $]]"
        , ExFormation [BiVoid (AtLabel "アイテム")]
        , [ExFormation [BiVoid (AtLabel "アイテム")]]
        , [ExFormation [BiTau (AtLabel "アイテム") ExXi]]
        , ExFormation [BiTau (AtLabel "アイテム") ExXi]
        )
      ,
        ( "Q -> [[a -> ?, a -> ?]] => ([[a -> ?]], [[a -> Q]]) => Q -> [[a -> Q, a -> Q]]"
        , ExFormation [BiVoid (AtLabel "a"), BiVoid (AtLabel "a")]
        , [ExFormation [BiVoid (AtLabel "a")]]
        , [ExFormation [BiTau (AtLabel "a") ExRoot]]
        , ExFormation [BiTau (AtLabel "a") ExRoot, BiTau (AtLabel "a") ExRoot]
        )
      ]
    argumentReplacements =
      [
        ( "Q -> Q.a(b -> [[c -> ?]]) => ([[c -> ?]], [[c -> T]]) => Q -> Q.a(b -> [[c -> T]])"
        , ExApplication
            (ExDispatch ExRoot (AtLabel "a"))
            (ArTau (AtLabel "b") (ExFormation [BiVoid (AtLabel "c")]))
        , [ExFormation [BiVoid (AtLabel "c")]]
        , [ExFormation [BiTau (AtLabel "c") ExTermination]]
        , ExApplication
            (ExDispatch ExRoot (AtLabel "a"))
            (ArTau (AtLabel "b") (ExFormation [BiTau (AtLabel "c") ExTermination]))
        )
      ,
        ( "Q -> [[ L> Функція ]] => ([[ L> Функція ]], [[ L> Код ]]) => Q -> [[ L> Код ]]"
        , ExFormation [BiLambda (Function "Функція")]
        , [ExFormation [BiLambda (Function "Функція")]]
        , [ExFormation [BiLambda (Function "Код")]]
        , ExFormation [BiLambda (Function "Код")]
        )
      ,
        ( "Q -> Q.a(k -> [[c -> ?]]) => ([[c -> ?]], [[c -> T]]) => Q -> Q.a(k -> [[c -> T]])"
        , ExApplication
            (ExDispatch ExRoot (AtLabel "a"))
            (ArTau (AtLabel "k") (ExFormation [BiVoid (AtLabel "c")]))
        , [ExFormation [BiVoid (AtLabel "c")]]
        , [ExFormation [BiTau (AtLabel "c") ExTermination]]
        , ExApplication
            (ExDispatch ExRoot (AtLabel "a"))
            (ArTau (AtLabel "k") (ExFormation [BiTau (AtLabel "c") ExTermination]))
        )
      ,
        ( "Q -> [[a -> ?]] => ([[a -> ?]], []) => Q -> [[a -> ?]] (replacements exhausted before patterns)"
        , ExFormation [BiVoid (AtLabel "a")]
        , [ExFormation [BiVoid (AtLabel "a")]]
        , []
        , ExFormation [BiVoid (AtLabel "a")]
        )
      ]

sharedSites :: Spec
sharedSites = do
  describe "replace expression past a part a term holds twice" $
    it "walks every distinct part once, not once per place it stands" $ do
      let doubled :: Expression -> Expression
          doubled inner = ExFormation [BiTau (AtLabel "qu") inner, BiTau (AtLabel "vi") inner]
          leaf :: Expression
          leaf = ExDispatch (ExFormation [BiVoid (AtLabel "ob")]) (AtLabel "ze")
          site :: Expression
          site = ExDispatch ExTermination (AtLabel "wy")
          expr :: Expression
          expr = ExFormation [BiTau (AtLabel "ha") (iterate doubled leaf !! 60), BiTau (AtLabel "ko") site]
      replaced <-
        timeout
          10000000
          ( evaluate
              ( replaceExpression (expr, [site], [const ExRoot])
                  == ExFormation [BiTau (AtLabel "ha") (iterate doubled leaf !! 60), BiTau (AtLabel "ko") ExRoot]
              )
          )
      replaced `shouldBe` Just True

  describe "replace expression at a site holding a part twice" $
    it "counts the sites a replaced site holds over every distinct part once" $ do
      let doubled :: Expression -> Expression
          doubled inner = ExFormation [BiTau (AtLabel "ny") inner, BiTau (AtLabel "pe") inner]
          leaf :: Expression
          leaf = ExDispatch (ExFormation [BiVoid (AtLabel "ug")]) (AtLabel "si")
          site :: Expression
          site = ExDispatch (iterate doubled leaf !! 60) (AtLabel "ro")
          other :: Expression
          other = ExDispatch ExTermination (AtLabel "fa")
          expr :: Expression
          expr = ExFormation [BiTau (AtLabel "bu") site, BiTau (AtLabel "le") other]
      replaced <-
        timeout
          10000000
          ( evaluate
              ( replaceExpression (expr, [site, other], [const ExRoot, const ExXi])
                  == ExFormation [BiTau (AtLabel "bu") ExRoot, BiTau (AtLabel "le") ExXi]
              )
          )
      replaced `shouldBe` Just True

nestedPatterns :: Spec
nestedPatterns =
  describe "nested matches" $ do
    let wrap inner = ExFormation [BiTau (AtLabel "k") inner]
        pair left right = ExApplication left (ArTau (AtLabel "a") right)
        site = wrap ExRoot
    it "visits a shared unchanged match everywhere" $
      replaceEverywhere (pair site site, [site, ExRoot], [id, const ExXi])
        `shouldBe` pair (wrap ExXi) (wrap ExXi)
    it "consumes an unchanged ordered match before its child and an equal sibling" $
      replaceExpression (pair site site, [site, ExRoot, site], [id, const ExXi, const ExTermination])
        `shouldBe` pair (wrap ExXi) ExTermination
    let labeled name = BiTau (AtLabel name)
        formation = ExFormation [labeled "a" ExRoot, labeled "b" ExXi]
        reordered = ExFormation [labeled "b" ExXi, labeled "a" ExRoot]
    forM_ [("ordered", replaceExpression), ("everywhere", replaceEverywhere)] $ \(mode, replace) ->
      it ("keeps the result's binding order while visiting its children " ++ mode) $
        show
          (replace (formation, [formation, ExRoot, ExXi], [const reordered, const ExTermination, const ExRoot]))
          `shouldBe` show (ExFormation [labeled "b" ExRoot, labeled "a" ExTermination])
    it "preserves both binding orders when equal siblings match everywhere" $ do
      let left = ExFormation [labeled "a" ExTermination, labeled "b" ExTermination]
          right = ExFormation [labeled "b" ExTermination, labeled "a" ExTermination]
          outer = pair left right
      show (replaceEverywhere (pair outer ExXi, [outer, left, ExXi], [id, id, const ExRoot]))
        `shouldBe` show (pair outer ExRoot)
    it "keeps a reordered child's bindings across an ordered identity match" $
      show
        ( replaceExpression
            ( wrap formation
            , [wrap formation, formation, ExRoot]
            , [const (wrap reordered), id, const ExTermination]
            )
        )
        `shouldBe` show (wrap (ExFormation [labeled "b" ExXi, labeled "a" ExTermination]))
    forM_ [("ordered", replaceExpression), ("everywhere", replaceEverywhere)] $ \(mode, replace) ->
      it ("defers a retained child of a changed match when replacing " ++ mode) $
        replace (site, [site, ExRoot], [const (wrap site), const ExXi])
          `shouldBe` wrap site

allOccurrences :: Spec
allOccurrences =
  describe "replace everywhere" $ do
    it "puts the result at every place the pattern stands" $
      replaceEverywhere
        ( ExApplication
            (ExDispatch ExTermination (AtLabel "wy"))
            (ArTau (AtLabel "ka") (ExDispatch ExTermination (AtLabel "wy")))
        , [ExDispatch ExTermination (AtLabel "wy")]
        , [const ExRoot]
        )
        `shouldBe` ExApplication ExRoot (ArTau (AtLabel "ka") ExRoot)
    it "leaves alone a site that a replaced site holds, but not where it stands alone" $
      replaceEverywhere
        ( ExFormation
            [ BiTau (AtLabel "jo") (ExDispatch (ExDispatch ExXi (AtLabel "pu")) (AtLabel "ec"))
            , BiTau (AtLabel "ti") (ExDispatch ExXi (AtLabel "pu"))
            ]
        , [ExDispatch (ExDispatch ExXi (AtLabel "pu")) (AtLabel "ec"), ExDispatch ExXi (AtLabel "pu")]
        , [const ExRoot, const ExTermination]
        )
        `shouldBe` ExFormation [BiTau (AtLabel "jo") ExRoot, BiTau (AtLabel "ti") ExTermination]
    it "replaces children of separately allocated equal siblings in bounded time" $ do
      let entries build =
            ExFormation
              [BiTau (AtLabel name) (build name) | i <- [1 .. 100000 :: Int], let name = T.pack (show i)]
          site name = ExDispatch ExXi (AtLabel (T.dropWhile (/= 'k') (name <> "k")))
          expected = entries (const (ExDispatch ExRoot (AtLabel "k")))
      replaced <-
        timeout 5000000 (evaluate (replaceEverywhere (entries site, [ExXi], [const ExRoot]) == expected))
      replaced `shouldBe` Just True
    it
      "replaces a site that a term holds at every place of a doubling chain, walking every distinct part once"
      $ do
        let doubled :: Expression -> Expression
            doubled inner = ExFormation [BiTau (AtLabel "gu") inner, BiTau (AtLabel "ri") inner]
            site :: Expression
            site = ExDispatch ExTermination (AtLabel "ow")
        replaced <-
          timeout
            10000000
            ( evaluate
                (replaceEverywhere (iterate doubled site !! 60, [site], [const ExXi]) == iterate doubled ExXi !! 60)
            )
        replaced `shouldBe` Just True
