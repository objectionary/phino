-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module Lexical (Token (..), label, function, byte) where

import Data.Char (isAsciiLower, isControl, isDigit, isSpace)
import qualified Data.Text as T
import Data.Void (Void)
import Text.Megaparsec hiding (Token, label)
import Text.Megaparsec.Char

data Token a = Token String String (Parsec Void T.Text a)

label :: Token T.Text
label = Token "Label" "[+-]?[a-z][^][,.|':;!?}{)(⟧⟦↦⤍>\"ξΦ⊥\\p{Zs}\\p{Cc}]*" $ do
  sign <- optional (try (oneOf ['+', '-'] <* lookAhead (oneOf ['a' .. 'z'])))
  first <- oneOf ['a' .. 'z']
  rest <- many (choice [try (char '-' <* notFollowedBy (char '>')), satisfy allowed] <?> "allowed character")
  return (T.pack (maybe id (:) sign (first : rest)))
  where
    allowed :: Char -> Bool
    allowed ch = ch `notElem` ",.|':;!?][}{)(⟧⟦-↦⤍>\"ξΦ⊥" && not (isSpace ch) && not (isControl ch)

function :: Token String
function =
  Token "Function" "[A-Z][0-9a-z_φ]*" labelName
  where
    labelName =
      ( do
          first <- oneOf ['A' .. 'Z']
          rest <-
            many
              ( satisfy
                  (\ch -> isDigit ch || isAsciiLower ch || ch == '_' || ch == 'φ')
                  <?> "allowed character in function name"
              )
          return (first : rest)
      )
        <?> "function name"

byte :: Token String
byte = Token "Byte" "[0-9A-F]{2}" $ do
  f <- hexDigitChar >>= upperHex
  s <- hexDigitChar >>= upperHex
  return [f, s]
  where
    upperHex :: Char -> Parsec Void T.Text Char
    upperHex ch
      | isDigit ch || ('A' <= ch && ch <= 'F') = return ch
      | otherwise = fail ("expected 0-9 or A-F, got " ++ show ch)
