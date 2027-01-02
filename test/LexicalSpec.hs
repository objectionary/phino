-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module LexicalSpec where

import Control.Monad (forM_)
import Data.Maybe (isJust)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Lexical
import Regexp qualified
import Test.Hspec
import Text.Megaparsec (parseMaybe)

spec :: Spec
spec = do
  agreement
    label
    [ "a"
    , "p🌵foo"
    , "n🌵a7"
    , "a-b"
    , "a-"
    , "z9🌵-x"
    , "aB"
    , "a_b"
    , "j$Native_debug"
    , "jm$object@init@"
    , "a%2F"
    ]
    [ "Ab"
    , "_a"
    , "$a"
    , "@a"
    , "%a"
    , "a🦊"
    , "aφ"
    , "a/"
    , "aé"
    , "a١"
    , "🌵a"
    , "9a"
    , ""
    , "A"
    , "+"
    , "+foo"
    , "-a7"
    , "a->"
    , "a↦"
    , "a⟧"
    , "aΦ"
    , "aξ"
    , "a\t"
    , "a\xa0"
    , "a\NUL"
    , "a "
    ]
  agreement function ["F", "A_φ2", "L_xyz"] ["", "φ", "a", "AB", "F-", "X\n", "Lλ"]
  agreement byte ["00", "AF", "C1", "9B"] ["", "A", "aF", "Aa", "ff", "FG", "000", "01-", "00\n"]

agreement :: Token a -> [String] -> [String] -> Spec
agreement (Token name regex reader) accepted rejected =
  describe name $
    forM_ ([(s, True) | s <- accepted] ++ [(s, False) | s <- rejected]) $ \(sample, expected) ->
      it ("recognizes the complete token " ++ show sample ++ " consistently") $ do
        matched <-
          Regexp.match (encodeUtf8 (T.pack ("\\A(?:" ++ regex ++ ")\\z"))) (encodeUtf8 (T.pack sample))
        (matched, isJust (parseMaybe reader (T.pack sample))) `shouldBe` (expected, expected)
