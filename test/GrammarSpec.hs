-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module GrammarSpec where

import Control.Applicative (optional)
import Data.Maybe (isJust)
import Data.Text qualified as T
import Ebnf (ebnf)
import Grammar
import Test.Hspec
import Text.Megaparsec (parseMaybe)

spec :: Spec
spec =
  it "changes both nested syntax and its single recursive production with the binding operator" $
    map interpret ["=", ":"] `shouldBe` [(True, False, [production "="]), (False, True, [production ":"])]
  where
    interpret op =
      let accepts = isJust . parseMaybe (free (formation op)) . T.pack
       in (accepts "[x=[]]", accepts "[x:[]]", filter (\line -> take 1 line == "<") (lines (ebnf (formation op))))
    production op = "<Formation> := \"[\" [ \"x\" \"" ++ op ++ "\" <Formation> ] \"]\" \\\\"

formation :: Grammar g => String -> g String
formation op = rule "Formation" (symbol "[" *> optional (symbol "x" *> symbol op *> formation op) *> symbol "]")
