-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module Ebnf (ebnf, formatted, Format (..), Ebnf) where

import Control.Applicative (Alternative (..))
import Control.Monad (unless)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, execStateT, gets, modify')
import Data.Foldable (asum)
import Data.List (intercalate, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Grammar
import Lexical (Token (..))

data Format = Plain | Latex

newtype Ebnf a = Ebnf (StateT (Map String (Int, String)) ((->) Format) Rhs)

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
  recursive name branches = self
    where
      self = rule name (asum (map alternative branches))
      alternative (Base term) = term
      alternative (Postfix production step) = production (flip ($) <$> self <*> step)
  rule name (Ebnf body) = Ebnf $ do
    known <- gets (Map.member name)
    unless known $ do
      index <- gets Map.size
      modify' (Map.insert name (index, ""))
      rhs <- body
      modify' (Map.insert name (index, render rhs))
    pure (Sequence ("<" ++ name ++ ">"))
  terminal = literal '"'
  lexical (Token name regex _) = rule name (literal '/' regex)
  lexeme = id
  twofold _ = id
  exclude _ _ = empty
  attempt = id
  expect _ = id
  action _ = Ebnf (pure Epsilon)
  check (Ebnf rhs) _ = Ebnf rhs

literal :: Char -> String -> Ebnf a
literal delimiter word = Ebnf $ lift $ \format ->
  Sequence (delimiter : escaped format ++ [delimiter])
  where
    escaped Plain = word
    escaped Latex = concatMap latex word

render :: Rhs -> String
render (Choice text) = text
render (Sequence text) = text
render Epsilon = ""
render Absent = ""

ebnf :: Ebnf a -> String
ebnf = formatted Latex

formatted :: Format -> Ebnf a -> String
formatted format (Ebnf grammar) = intercalate "\n" $ case format of
  Plain -> rows
  Latex -> ["\\begin{ebnf}"] ++ map (++ " \\\\") rows ++ ["\\end{ebnf}"]
  where
    rows = ["<" ++ name ++ "> := " ++ rhs | (name, (_, rhs)) <- ordered]
    ordered = sortOn (fst . snd) (Map.toList (execStateT grammar Map.empty format))

latex :: Char -> String
latex ch = case ch of
  '🌵' -> concatMap latex "\\x{1F335}"
  '⟦' -> math "llbracket"
  '⟧' -> math "rrbracket"
  '↦' -> math "mapsto"
  '⤍' -> math "dashrightarrow"
  'Φ' -> math "Phi"
  'ξ' -> math "upxi"
  'ρ' -> math "uprho"
  'φ' -> math "upvarphi"
  '⊥' -> math "bot"
  'Δ' -> math "Delta"
  'λ' -> math "uplambda"
  '∅' -> math "varnothing"
  '\\' -> "\\textbackslash{}"
  '^' -> "\\textasciicircum{}"
  '|' -> "\\textbar{}"
  '>' -> "\\textgreater{}"
  '\'' -> "\\textquotesingle{}"
  '"' -> "\\char34{}"
  _
    | ch `elem` "_{}$%" -> ['\\', ch]
    | otherwise -> [ch]
  where
    math name = "\\(\\" ++ name ++ "\\)"
