-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module GrammarSpec where

import Control.Applicative (optional)
import Data.Maybe (isJust)
import Data.Text qualified as T
import Ebnf (Format (Plain), ebnf, formatted)
import Grammar
import Test.Hspec
import Text.Megaparsec (parseMaybe)

spec :: Spec
spec = do
  it "applies successive operations to the result on their left" $
    parseMaybe (free count) (T.pack "one++*") `shouldBe` Just 6
  it "defines each operation with the recursive rule as its receiver" $
    lines (formatted Plain count)
      `shouldBe` [ "<Count> := \"one\" | <Increment> | <Double>"
                 , "<Increment> := <Count> \"+\""
                 , "<Double> := <Count> \"*\""
                 ]
  it "changes both nested syntax and its single recursive production with the binding operator" $
    map interpret ["=", ":"]
      `shouldBe` [(True, False, [production "="]), (False, True, [production ":"])]
  where
    interpret op =
      let accepts = isJust . parseMaybe (free (formation op)) . T.pack
       in ( accepts "[x=[]]"
          , accepts "[x:[]]"
          , filter (\line -> take 1 line == "<") (lines (ebnf (formation op)))
          )
    production op = "<Formation> := \"[\" [ \"x\" \"" ++ op ++ "\" <Formation> ] \"]\" \\\\"

count :: Grammar g => g Int
count =
  recursive
    "Count"
    [ Base (1 <$ symbol "one")
    , Postfix (rule "Increment") ((+ 1) <$ symbol "+")
    , Postfix (rule "Double") ((* 2) <$ symbol "*")
    ]

formation :: Grammar g => String -> g String
formation op = rule "Formation" (symbol "[" *> optional (symbol "x" *> symbol op *> formation op) *> symbol "]")
