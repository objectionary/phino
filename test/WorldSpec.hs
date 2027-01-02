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
      (objectPaths ++ parentPaths ++ rootAndDecorationPaths)
      ( \(desc, whole, term, expected) -> it desc $ do
          univ <- parseExpressionThrows whole
          expr <- parseExpressionThrows term
          spells (const Nothing) (world (const []) univ) [expr] [5, 7] `shouldBe` expected
      )

  it "finds the symbol of an object the template of an entry names" $ do
    univ <- parseExpressionThrows "⟦ vrba ↦ 𝜎9:λ ⟧"
    template <- parseExpressionThrows "Φ.jel( φ ↦ Φ.vrba )"
    call <- parseExpressionThrows "⟦ λ ⤍ L_jel ⟧"
    spells (const Nothing) (world (\name -> [template | name == "L_jel"]) univ) [call] [9]
      `shouldBe` True

  it "finds the symbol of a sibling an entry reads through the parent of the object it fires" $ do
    univ <- parseExpressionThrows "⟦ haj ↦ ⟦ klon ↦ 𝜎6:λ, dub ↦ ⟦ λ ⤍ L_dub ⟧ ⟧ ⟧"
    operand <- parseExpressionThrows "$.ρ.klon"
    call <- parseExpressionThrows "⟦ x ↦ Φ.haj.dub ⟧"
    spells (const Nothing) (world (const [operand]) univ) [call] [6] `shouldBe` True

  it "opens an entry that fires itself again once" $ do
    univ <- parseExpressionThrows "⟦ klon ↦ 𝜎6:λ ⟧"
    template <- parseExpressionThrows "$.x( y ↦ ⟦ λ ⤍ L_dub ⟧ )"
    call <- parseExpressionThrows "⟦ λ ⤍ L_dub, x ↦ ∅ ⟧"
    found <-
      timeout 10000000 (evaluate (spells (const Nothing) (world (const [template]) univ) [call] [6]))
    found `shouldBe` Just False

  it "finds the symbol of an object the side behind a name leads to" $ do
    univ <- parseExpressionThrows "⟦ jelsa ↦ 𝜎4:λ ⟧"
    side <- parseExpressionThrows "⟦ x ↦ Φ.jelsa ⟧"
    spells
      (`Map.lookup` Map.fromList [("𝑛·6" :: Text, side)])
      (world (const []) univ)
      [ExMeta "𝑛·6"]
      [4]
      `shouldBe` True

  forM_
    [ ("finds a symbol two terms lead to by different paths", "⟦ x ↦ Φ.klon, y ↦ Φ.dub ⟧", True)
    , ("finds no symbol only one of two terms leads to", "Φ.dub", False)
    ]
    ( \(desc, other, expected) -> it desc $ do
        univ <- parseExpressionThrows "⟦ klon ↦ 𝜎7:λ, dub ↦ 𝜎2:λ, haj ↦ Φ.klon ⟧"
        one <- parseExpressionThrows "Φ.haj"
        two <- parseExpressionThrows other
        spells (const Nothing) (world (const []) univ) [one, two] [2, 7] `shouldBe` expected
    )

  it "tells a symbol the world spells from one it does not" $ do
    univ <- parseExpressionThrows "⟦ lipa ↦ ⟦ x ↦ 𝜎12:λ ⟧ ⟧"
    map (holds (world (const []) univ)) [12, 21] `shouldBe` [True, False]

  it "finds no symbol before the world is known" $
    spells (const Nothing) barren [ExDispatch ExRoot (AtLabel "lipa")] [2] `shouldBe` False

  forM_
    [ ("term", id, const (ExDispatch ExRoot (AtLabel "pichta")))
    , ("world", const (ExDispatch ExRoot (AtLabel "pichta")), id)
    ]
    $ \(desc, asked, kept) ->
      it ("walks every distinct part once in a " ++ desc ++ " holding the level below it twice") $ do
        let doubled :: Expression -> Expression
            doubled inner = ExFormation [BiTau (AtLabel "one") inner, BiTau (AtLabel "two") inner]
            deep :: Expression
            deep = iterate doubled (ExFormation []) !! 60
            univ :: Expression
            univ =
              ExFormation
                [ BiTau (AtLabel "sosna") (ExFormation [BiLambda (FnSymbol 8)])
                , BiTau (AtLabel "pichta") (kept deep)
                ]
        found <-
          timeout 10000000 (evaluate (spells (const Nothing) (world (const []) univ) [asked deep] [8]))
        found `shouldBe` Just False
  where
    objectPaths =
      [ ("finds the symbol of the object a path names", "⟦ klon ↦ 𝜎7:λ ⟧", "Φ.klon", True)
      , ("finds no symbol of an object no path names", "⟦ klon ↦ 𝜎7:λ, dub ↦ ⟦⟧ ⟧", "Φ.dub", False)
      ,
        ( "finds no symbol the term spells beside a path to another object"
        , "⟦ main ↦ 𝜎7:λ, klon ↦ 𝜎3:λ ⟧"
        , "⟦ x ↦ 𝜎7:λ, y ↦ Φ.klon ⟧"
        , False
        )
      ,
        ( "finds a symbol behind a path of another object"
        , "⟦ klon ↦ ⟦ φ ↦ Φ.dub ⟧, dub ↦ ⟦ φ ↦ 𝜎7:λ ⟧ ⟧"
        , "⟦ x ↦ Φ.klon ⟧"
        , True
        )
      ,
        ( "finds a symbol in an argument of a call the world makes"
        , "⟦ klon ↦ Φ.dub( φ ↦ 𝜎7:λ ), dub ↦ ⟦ φ ↦ ∅ ⟧ ⟧"
        , "Φ.klon.φ"
        , True
        )
      ,
        ( "finds no symbol of a sibling of the object a path names"
        , "⟦ haj ↦ ⟦ klon ↦ 𝜎7:λ, dub ↦ ⟦⟧ ⟧ ⟧"
        , "Φ.haj.dub"
        , False
        )
      ,
        ( "finds the symbol of a sibling the object reads"
        , "⟦ haj ↦ ⟦ klon ↦ 𝜎7:λ, dub ↦ ξ.klon ⟧ ⟧"
        , "Φ.haj.dub"
        , True
        )
      ]
    parentPaths =
      [
        ( "finds the symbol of a sibling the object reads through its parent"
        , "⟦ haj ↦ ⟦ klon ↦ 𝜎7:λ, dub ↦ ⟦ φ ↦ ξ.ρ.klon ⟧ ⟧ ⟧"
        , "Φ.haj.dub"
        , True
        )
      ,
        ( "finds the symbol of a sibling the object hands over with its parent"
        , "⟦ haj ↦ ⟦ klon ↦ 𝜎7:λ, dub ↦ ⟦ φ ↦ Φ.jel( x ↦ ξ.ρ ) ⟧ ⟧, jel ↦ ⟦ x ↦ ∅ ⟧ ⟧"
        , "Φ.haj.dub"
        , True
        )
      ,
        ( "finds the symbol of an object of the world a nested one reads through its parents"
        , "⟦ klon ↦ 𝜎7:λ, haj ↦ ⟦ dub ↦ ⟦ φ ↦ ξ.ρ.ρ.klon ⟧ ⟧ ⟧"
        , "Φ.haj.dub"
        , True
        )
      ,
        ( "finds the symbol an argument reads through the parent of the object it goes to"
        , "⟦ haj ↦ ⟦ klon ↦ 𝜎7:λ, dub ↦ ⟦ x ↦ ∅ ⟧ ⟧, jel ↦ Φ.haj.dub( x ↦ ⟦ φ ↦ ξ.ρ.ρ.klon ⟧ ) ⟧"
        , "Φ.jel"
        , True
        )
      ,
        ( "finds the symbol read through the parent of a copy"
        , "⟦ haj ↦ ⟦ klon ↦ 𝜎7:λ, dub ↦ ⟦ x ↦ ∅ ⟧ ⟧ ⟧"
        , "Φ.haj.dub( x ↦ ⟦⟧ ).ρ.klon"
        , True
        )
      ,
        ( "finds the symbol the term reads through the root it binds to ρ"
        , "⟦ klon ↦ 𝜎7:λ ⟧"
        , "⟦ φ ↦ ξ.ρ.klon, ρ ↦ Φ ⟧"
        , True
        )
      ,
        ( "finds the symbol the term reads through the parent of its parent"
        , "⟦ klon ↦ 𝜎7:λ ⟧"
        , "⟦ φ ↦ ξ.ρ.ρ.klon, ρ ↦ ⟦ ρ ↦ Φ ⟧ ⟧"
        , True
        )
      ,
        ( "finds the symbol the term reads through a parent nobody knows"
        , "⟦ klon ↦ 𝜎7:λ ⟧"
        , "⟦ x ↦ ∅, φ ↦ ξ.x.ρ.klon ⟧"
        , True
        )
      ]
    rootAndDecorationPaths =
      [
        ( "finds every symbol once the term hands the root over"
        , "⟦ klon ↦ 𝜎7:λ ⟧"
        , "⟦ x ↦ Φ, φ ↦ ξ.x.klon ⟧"
        , True
        )
      , ("finds no symbol in the root the term only binds to ρ", "⟦ klon ↦ 𝜎7:λ ⟧", "⟦ ρ ↦ Φ ⟧", False)
      ,
        ( "finds the symbol of an attribute a decorated object may hold"
        , "⟦ klon ↦ ⟦ φ ↦ 𝜎7:λ ⟧ ⟧"
        , "Φ.klon.luc"
        , True
        )
      ,
        ( "finds no symbol of an attribute no object holds"
        , "⟦ klon ↦ ⟦ vetka ↦ 𝜎7:λ ⟧ ⟧"
        , "Φ.klon.luc"
        , False
        )
      , ("finds no symbol of a void", "⟦ klon ↦ ⟦ luc ↦ ∅, vetka ↦ 𝜎7:λ ⟧ ⟧", "Φ.klon.luc", False)
      ,
        ( "finds a symbol behind two objects that name each other"
        , "⟦ klon ↦ ⟦ x ↦ Φ.dub ⟧, dub ↦ ⟦ y ↦ Φ.klon, z ↦ 𝜎7:λ ⟧ ⟧"
        , "Φ.klon"
        , True
        )
      ]
