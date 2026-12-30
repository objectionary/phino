-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module Ebnf (ebnf, Ebnf) where

import Control.Applicative (Alternative (..))
import Control.Monad (unless)
import Control.Monad.Trans.State.Strict (State, execState, gets, modify')
import Data.List (intercalate, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Grammar
import Lexical (Token (..))

newtype Ebnf a = Ebnf (State (Map String (Int, String)) Rhs)

data Rhs = Absent | Epsilon | Choice String | Sequence String

instance Functor Ebnf where
  fmap _ (Ebnf rhs) = Ebnf rhs

instance Applicative Ebnf where
  pure _ = Ebnf (pure Epsilon)
  Ebnf left <*> Ebnf right = Ebnf (follow <$> left <*> right)
    where
      follow Absent _ = Absent
      follow _ Absent = Absent
      follow Epsilon rhs = rhs
      follow rhs Epsilon = rhs
      follow lhs rhs = Sequence (grouped lhs ++ " " ++ grouped rhs)
      grouped (Choice text) = "( " ++ text ++ " )"
      grouped rhs = render rhs

instance Alternative Ebnf where
  empty = Ebnf (pure Absent)
  Ebnf left <|> Ebnf right = Ebnf (choose <$> left <*> right)
    where
      choose Absent rhs = rhs
      choose rhs Absent = rhs
      choose Epsilon Epsilon = Epsilon
      choose Epsilon rhs = optional rhs
      choose rhs Epsilon = optional rhs
      choose lhs rhs = Choice (render lhs ++ " | " ++ render rhs)
      optional rhs = Sequence ("[ " ++ render rhs ++ " ]")
  many = repeated ""
  some = repeated "+"

repeated :: String -> Ebnf a -> Ebnf [a]
repeated suffix (Ebnf rhs) = Ebnf (wrap <$> rhs)
  where
    wrap Absent = if null suffix then Epsilon else Absent
    wrap Epsilon = Epsilon
    wrap body = Sequence ("{ " ++ render body ++ " }" ++ suffix)

instance Grammar Ebnf where
  rule name (Ebnf body) = Ebnf $ do
    known <- gets (Map.member name)
    unless known $ do
      index <- gets Map.size
      modify' (Map.insert name (index, ""))
      rhs <- body
      modify' (Map.insert name (index, render rhs))
    pure (Sequence ("<" ++ name ++ ">"))
  terminal word = Ebnf (pure (Sequence ("\"" ++ concatMap latex word ++ "\"")))
  lexical (Token name regex _) = rule name (Ebnf (pure (Sequence ("/" ++ concatMap latex regex ++ "/"))))
  lexeme = id
  twofold _ = id
  exclude _ _ = empty
  attempt = id
  expect _ = id
  action _ = Ebnf (pure Epsilon)
  check (Ebnf rhs) _ = Ebnf rhs

render :: Rhs -> String
render (Choice text) = text
render (Sequence text) = text
render Epsilon = ""
render Absent = ""

ebnf :: Ebnf a -> String
ebnf (Ebnf grammar) =
  intercalate "\n" (["\\begin{ebnf}"] ++ map production ordered ++ ["\\end{ebnf}"])
  where
    ordered = sortOn (fst . snd) (Map.toList (execState grammar Map.empty))
    production (name, (_, rhs)) = "<" ++ name ++ "> := " ++ rhs ++ " \\\\"

latex :: Char -> String
latex ch = case ch of
  '⟦' -> math "llbracket"
  '⟧' -> math "rrbracket"
  '↦' -> math "mapsto"
  '⤍' -> math "dashrightarrow"
  'Φ' -> math "Phi"
  'ξ' -> math "xi"
  'ρ' -> math "rho"
  'φ' -> math "phi"
  '⊥' -> math "bot"
  'Δ' -> math "Delta"
  'λ' -> math "lambda"
  '∅' -> math "varnothing"
  '\\' -> "\\textbackslash{}"
  '^' -> "\\textasciicircum{}"
  '|' -> "\\textbar{}"
  '>' -> "\\textgreater{}"
  '\'' -> "\\textquotesingle{}"
  '"' -> "\\char34{}"
  _
    | ch `elem` "_{}" -> ['\\', ch]
    | otherwise -> [ch]
  where
    math name = "\\(\\" ++ name ++ "\\)"
