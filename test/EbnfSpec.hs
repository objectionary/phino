-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module EbnfSpec where

import Data.List (isInfixOf, nub, sort)
import Ebnf (Format (Plain), ebnf, formatted)
import Parser (expression)
import Test.Hspec

spec :: Spec
spec = do
  it "starts with the production passed to the interpreter" $
    take 2 (lines (ebnf expression))
      `shouldBe` [ "\\begin{ebnf}"
                 , "<Expression> := <Formation> | <Application> | <Dispatch> | <Locator> | \"\\(\\bot\\)\" \\\\"
                 ]
  it "defines every referenced production exactly once" $ do
    let names = filter (\word -> take 1 word == "<") . words
        rows = lines (ebnf expression)
    sort (concatMap (names . takeWhile (/= ' ')) rows) `shouldBe` sort (nub (concatMap names rows))
  it "only publishes one named argument per application" $
    lines (ebnf expression) `shouldContain` ["<Application> := <Expression> \"(\" <TauPair> \")\" \\\\"]
  it "includes the receiver of a dispatch" $
    lines (formatted Plain expression) `shouldContain` ["<Dispatch> := <Expression> \".\" <Attribute>"]
  it "omits the parser's intermediate head" $
    formatted Plain expression `shouldNotContain` "<Head>"
  it "lists the four kinds of pairs in a formation" $
    lines (formatted Plain expression)
      `shouldContain` ["<Pair> := <VoidPair> | <TauPair> | <DeltaPair> | <LambdaPair>"]
  it "defines the named pair shared by formations and applications" $
    lines (formatted Plain expression) `shouldContain` ["<TauPair> := <Attribute> \"↦\" <Expression>"]
  it "allows an empty binding or a comma-separated list of pairs" $
    lines (formatted Plain expression) `shouldContain` ["<Binding> := [ <Pair> { \",\" <Pair> } ]"]
  it "requires a lowercase first letter and allows other label characters in the tail" $
    lines (formatted Plain expression) `shouldContain` ["<Label> := /[a-z][a-zA-Z0-9_$@%🌵-]*/"]
  it "escapes underscores, dollar signs and percent signs in the LaTeX label rule" $
    ebnf expression `shouldContain` "/[a-z][a-zA-Z0-9\\_\\$@\\%"
  it "omits aliases, sugar and pattern variables" $
    filter
      (`isInfixOf` ebnf expression)
      [ "[["
      , "->"
      , "D>"
      , "L>"
      , "\"Q\""
      , "\"$\""
      , "𝜏"
      , "!e"
      , "𝐵"
      , "𝜎"
      , "𝛿"
      , "<Number>"
      , "<String>"
      , "\":\""
      ]
      `shouldBe` []
