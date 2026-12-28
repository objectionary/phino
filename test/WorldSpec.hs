{-# LANGUAGE OverloadedStrings #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module WorldSpec (spec) where

import AST
import Control.Exception (evaluate)
import Control.Monad (forM_)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Parser (parseExpressionThrows)
import System.Timeout (timeout)
import Test.Hspec
import World (barren, holds, spells, world)

spec :: Spec
spec = do
  describe "tells whether the world spells a symbol in an object a term leads to" $
    forM_
      [ ("finds the symbol of the object a path names", "⟦ klön ↦ 𝜎7:λ ⟧", "Φ.klön", True)
      , ("finds no symbol of an object no path names", "⟦ klön ↦ 𝜎7:λ, dúb ↦ ⟦⟧ ⟧", "Φ.dúb", False)
      , ("finds no symbol the term spells beside a path to another object", "⟦ main ↦ 𝜎7:λ, klön ↦ 𝜎3:λ ⟧", "⟦ x ↦ 𝜎7:λ, y ↦ Φ.klön ⟧", False)
      , ("finds a symbol behind a path of another object", "⟦ klön ↦ ⟦ φ ↦ Φ.dúb ⟧, dúb ↦ ⟦ φ ↦ 𝜎7:λ ⟧ ⟧", "⟦ x ↦ Φ.klön ⟧", True)
      , ("finds a symbol in an argument of a call the world makes", "⟦ klön ↦ Φ.dúb( φ ↦ 𝜎7:λ ), dúb ↦ ⟦ φ ↦ ∅ ⟧ ⟧", "Φ.klön.φ", True)
      , ("finds no symbol of a sibling of the object a path names", "⟦ háj ↦ ⟦ klön ↦ 𝜎7:λ, dúb ↦ ⟦⟧ ⟧ ⟧", "Φ.háj.dúb", False)
      , ("finds the symbol of a sibling the object reads", "⟦ háj ↦ ⟦ klön ↦ 𝜎7:λ, dúb ↦ ξ.klön ⟧ ⟧", "Φ.háj.dúb", True)
      , ("finds the symbol of a sibling the object reads through its parent", "⟦ háj ↦ ⟦ klön ↦ 𝜎7:λ, dúb ↦ ⟦ φ ↦ ξ.ρ.klön ⟧ ⟧ ⟧", "Φ.háj.dúb", True)
      , ("finds the symbol of a sibling the object hands over with its parent", "⟦ háj ↦ ⟦ klön ↦ 𝜎7:λ, dúb ↦ ⟦ φ ↦ Φ.jél( x ↦ ξ.ρ ) ⟧ ⟧, jél ↦ ⟦ x ↦ ∅ ⟧ ⟧", "Φ.háj.dúb", True)
      , ("finds the symbol of an object of the world a nested one reads through its parents", "⟦ klön ↦ 𝜎7:λ, háj ↦ ⟦ dúb ↦ ⟦ φ ↦ ξ.ρ.ρ.klön ⟧ ⟧ ⟧", "Φ.háj.dúb", True)
      , ("finds the symbol an argument reads through the parent of the object it goes to", "⟦ háj ↦ ⟦ klön ↦ 𝜎7:λ, dúb ↦ ⟦ x ↦ ∅ ⟧ ⟧, jél ↦ Φ.háj.dúb( x ↦ ⟦ φ ↦ ξ.ρ.ρ.klön ⟧ ) ⟧", "Φ.jél", True)
      , ("finds the symbol read through the parent of a copy", "⟦ háj ↦ ⟦ klön ↦ 𝜎7:λ, dúb ↦ ⟦ x ↦ ∅ ⟧ ⟧ ⟧", "Φ.háj.dúb( x ↦ ⟦⟧ ).ρ.klön", True)
      , ("finds the symbol the term reads through the root it binds to ρ", "⟦ klön ↦ 𝜎7:λ ⟧", "⟦ φ ↦ ξ.ρ.klön, ρ ↦ Φ ⟧", True)
      , ("finds the symbol the term reads through the parent of its parent", "⟦ klön ↦ 𝜎7:λ ⟧", "⟦ φ ↦ ξ.ρ.ρ.klön, ρ ↦ ⟦ ρ ↦ Φ ⟧ ⟧", True)
      , ("finds the symbol the term reads through a parent nobody knows", "⟦ klön ↦ 𝜎7:λ ⟧", "⟦ x ↦ ∅, φ ↦ ξ.x.ρ.klön ⟧", True)
      , ("finds every symbol once the term hands the root over", "⟦ klön ↦ 𝜎7:λ ⟧", "⟦ x ↦ Φ, φ ↦ ξ.x.klön ⟧", True)
      , ("finds no symbol in the root the term only binds to ρ", "⟦ klön ↦ 𝜎7:λ ⟧", "⟦ ρ ↦ Φ ⟧", False)
      , ("finds the symbol of an attribute a decorated object may hold", "⟦ klön ↦ ⟦ φ ↦ 𝜎7:λ ⟧ ⟧", "Φ.klön.lúč", True)
      , ("finds no symbol of an attribute no object holds", "⟦ klön ↦ ⟦ větka ↦ 𝜎7:λ ⟧ ⟧", "Φ.klön.lúč", False)
      , ("finds no symbol of a void", "⟦ klön ↦ ⟦ lúč ↦ ∅, větka ↦ 𝜎7:λ ⟧ ⟧", "Φ.klön.lúč", False)
      , ("finds a symbol behind two objects that name each other", "⟦ klön ↦ ⟦ x ↦ Φ.dúb ⟧, dúb ↦ ⟦ y ↦ Φ.klön, z ↦ 𝜎7:λ ⟧ ⟧", "Φ.klön", True)
      ]
      ( \(desc, whole, term, expected) -> it desc $ do
          univ <- parseExpressionThrows whole
          expr <- parseExpressionThrows term
          spells (const Nothing) (world (const []) univ) [expr] [5, 7] `shouldBe` expected
      )

  it "finds the symbol of an object the template of an entry names" $ do
    univ <- parseExpressionThrows "⟦ vŕba ↦ 𝜎9:λ ⟧"
    template <- parseExpressionThrows "Φ.jél( φ ↦ Φ.vŕba )"
    call <- parseExpressionThrows "⟦ λ ⤍ L_jel ⟧"
    spells (const Nothing) (world (\name -> [template | name == "L_jel"]) univ) [call] [9] `shouldBe` True

  it "finds the symbol of a sibling an entry reads through the parent of the object it fires" $ do
    univ <- parseExpressionThrows "⟦ háj ↦ ⟦ klön ↦ 𝜎6:λ, dúb ↦ ⟦ λ ⤍ L_dub ⟧ ⟧ ⟧"
    operand <- parseExpressionThrows "$.ρ.klön"
    call <- parseExpressionThrows "⟦ x ↦ Φ.háj.dúb ⟧"
    spells (const Nothing) (world (const [operand]) univ) [call] [6] `shouldBe` True

  it "opens an entry that fires itself again once" $ do
    univ <- parseExpressionThrows "⟦ klön ↦ 𝜎6:λ ⟧"
    template <- parseExpressionThrows "$.x( y ↦ ⟦ λ ⤍ L_dub ⟧ )"
    call <- parseExpressionThrows "⟦ λ ⤍ L_dub, x ↦ ∅ ⟧"
    found <- timeout 10000000 (evaluate (spells (const Nothing) (world (const [template]) univ) [call] [6]))
    found `shouldBe` Just False

  it "finds the symbol of an object the side behind a name leads to" $ do
    univ <- parseExpressionThrows "⟦ jelša ↦ 𝜎4:λ ⟧"
    side <- parseExpressionThrows "⟦ x ↦ Φ.jelša ⟧"
    spells (`Map.lookup` Map.fromList [("𝑛·6" :: Text, side)]) (world (const []) univ) [ExMeta "𝑛·6"] [4] `shouldBe` True

  forM_
    [ ("finds a symbol two terms lead to by different paths", "⟦ x ↦ Φ.klön, y ↦ Φ.dúb ⟧", True)
    , ("finds no symbol only one of two terms leads to", "Φ.dúb", False)
    ]
    ( \(desc, other, expected) -> it desc $ do
        univ <- parseExpressionThrows "⟦ klön ↦ 𝜎7:λ, dúb ↦ 𝜎2:λ, háj ↦ Φ.klön ⟧"
        one <- parseExpressionThrows "Φ.háj"
        two <- parseExpressionThrows other
        spells (const Nothing) (world (const []) univ) [one, two] [2, 7] `shouldBe` expected
    )

  it "tells a symbol the world spells from one it does not" $ do
    univ <- parseExpressionThrows "⟦ lípa ↦ ⟦ x ↦ 𝜎12:λ ⟧ ⟧"
    map (holds (world (const []) univ)) [12, 21] `shouldBe` [True, False]

  it "finds no symbol before the world is known" $
    spells (const Nothing) barren [ExDispatch ExRoot (AtLabel "lípa")] [2] `shouldBe` False

  forM_ [("term", id, const (ExDispatch ExRoot (AtLabel "pichta"))), ("world", const (ExDispatch ExRoot (AtLabel "pichta")), id)] $ \(desc, asked, kept) ->
    it ("walks every distinct part once in a " ++ desc ++ " holding the level below it twice") $ do
      let doubled :: Expression -> Expression
          doubled inner = ExFormation [BiTau (AtLabel "one") inner, BiTau (AtLabel "two") inner]
          deep :: Expression
          deep = iterate doubled (ExFormation []) !! 60
          univ :: Expression
          univ = ExFormation [BiTau (AtLabel "sosna") (ExFormation [BiLambda (FnSymbol 8)]), BiTau (AtLabel "pichta") (kept deep)]
      found <- timeout 10000000 (evaluate (spells (const Nothing) (world (const []) univ) [asked deep] [8]))
      found `shouldBe` Just False
