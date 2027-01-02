{-# LANGUAGE FlexibleInstances #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module Grammar where

import Control.Applicative (Alternative)
import Control.Monad (void, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, evalStateT, get, put)
import Data.Char (isSpace)
import qualified Data.List as List
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Void (Void)
import qualified Lexical
import Text.Megaparsec
import qualified Text.Megaparsec.Char.Lexer as L
import Text.Printf (printf)

data Script = Ascii | Unicode
  deriving (Eq)

data Style = Free | Open | Fixed Script String SourcePos

type Parser = StateT Style (Parsec Void T.Text)

data Extension = Sugar | Meta

data Branch g a = Base (g a) | Postfix (g a -> g a) (g (a -> a))

class Alternative g => Grammar g where
  recursive :: String -> [Branch g a] -> g a
  rule :: String -> g a -> g a
  terminal :: String -> g String
  symbol :: String -> g String
  symbol = lexeme . terminal
  lexical :: Lexical.Token a -> g a
  lexeme :: g a -> g a
  twofold :: Parser String -> g String -> g String
  exclude :: Extension -> Parser a -> g a
  attempt :: g a -> g a
  expect :: String -> g a -> g a
  action :: Parser a -> g a
  check :: g a -> (a -> Parser b) -> g b

free :: Parser a -> Parsec Void T.Text a
free parser = evalStateT parser Free

whiteSpace :: Parser ()
whiteSpace = void (takeWhileP Nothing isSpace)

continued :: Parser a -> [Branch Parser a] -> Parser a
continued start branches = List.foldl' (flip ($)) <$> start <*> many (choice [step | Postfix _ step <- branches])

instance Grammar Parser where
  recursive _ branches = continued (choice [term | Base term <- branches]) branches
  rule _ = id
  terminal = fmap T.unpack . chunk . T.pack
  symbol = fmap T.unpack . L.symbol whiteSpace . T.pack
  lexical (Lexical.Token _ _ reader) = lift reader
  lexeme = L.lexeme whiteSpace
  exclude _ = id
  attempt = try
  expect = label
  action = id
  check = (>>=)
  twofold ascii' unicode' = get >>= spelled
    where
      spelled :: Style -> Parser String
      spelled Free = ascii' <|> unicode'
      spelled Open = do
        pos <- getSourcePos
        (script, word) <- written
        put (Fixed script word pos)
        return word
      spelled (Fixed first spelling at) = do
        offset <- getOffset
        pos <- getSourcePos
        (script, word) <- written
        when
          (script /= first)
          ( registerParseError
              ( FancyError
                  offset
                  ( Set.singleton
                      ( ErrorFail
                          ( printf
                              "The %s symbol \"%s\" at %s mixes with the %s \"%s\" at %s, while --monoform is set"
                              (named script)
                              word
                              (place pos)
                              (named first)
                              spelling
                              (place at)
                          )
                      )
                  )
              )
              >> put Free
          )
        return word
      written :: Parser (Script, String)
      written = ((,) Ascii <$> ascii') <|> ((,) Unicode <$> unicode')
      named :: Script -> String
      named Ascii = "ASCII"
      named Unicode = "Unicode"
      place :: SourcePos -> String
      place pos = printf "%d:%d" (unPos (sourceLine pos)) (unPos (sourceColumn pos))
