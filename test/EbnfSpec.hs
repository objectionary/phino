-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module EbnfSpec where

import Data.List (isInfixOf, nub, sort)
import Ebnf (ebnf)
import Parser (expression)
import Test.Hspec

spec :: Spec
spec = do
  it "starts with the production passed to the interpreter" $
    take 2 (lines (ebnf expression)) `shouldBe` ["\\begin{ebnf}", "<Expression> := <Head> { <Dispatch> | <Application> } \\\\"]
  it "defines every referenced production exactly once" $ do
    let names = filter (\word -> take 1 word == "<") . words
        rows = lines (ebnf expression)
    sort (concatMap (names . takeWhile (/= ' ')) rows) `shouldBe` sort (nub (concatMap names rows))
  it "only publishes one named argument per application" $
    lines (ebnf expression) `shouldContain` ["<Application> := \"(\" <Argument> \")\" \\\\"]
  it "omits aliases, sugar and pattern variables" $
    filter (`isInfixOf` ebnf expression) ["[[", "->", "D>", "L>", "\"Q\"", "\"$\"", "𝜏", "!e", "𝐵", "𝜎", "𝛿", "<Number>", "<String>", "\":\""] `shouldBe` []
