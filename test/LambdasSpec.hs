{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module LambdasSpec (spec) where

import AST
import Control.Exception (SomeException, evaluate)
import Control.Monad (forM_)
import Data.List (isInfixOf)
import Data.Maybe (isJust, isNothing)
import Data.Text qualified as T
import Fixtures (buildTerm, withLambdasOf)
import Forks (Fabric (..), fabric)
import Lambdas
  ( Ending (..)
  , Exhausted (..)
  , Lambda (..)
  , Lambdas
  , Line (..)
  , Meta (..)
  , cast
  , cursor
  , emptyLambdas
  , matched
  , minted
  , readLambdas
  , readings
  , rebuilt
  , retraced
  , rewritten
  , stayed
  , supply
  , symbolIndex
  , symbolized
  , taken
  , terminators
  , thrown
  )
import Parser (parseExpressionThrows)
import Rule (RuleContext (..), normal)
import System.Mem.StableName (makeStableName)
import System.Timeout (timeout)
import Test.Hspec
import Voids (bottomed)
import Yaml qualified as Y

lambdasOf :: T.Text -> IO Lambdas
lambdasOf text = withLambdasOf text readLambdas

entry :: T.Text -> T.Text
entry key = "- λ: " <> key <> "\n  dataize:\n    𝛿1: $.ρ\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"

joint :: T.Text
joint = "- λ: L_fork\n  dataize:\n    𝛿1: $.c\n  join:\n    on: 𝛿1\n    left: $.a\n    right: $.b\n"

answering :: Lambdas -> T.Text -> Maybe T.Text
answering known func = _key <$> matched known func

lined :: Lambdas -> T.Text -> [Line]
lined known func = maybe [] _lines (matched known func)

order :: Lambdas -> T.Text -> [T.Text]
order known func = concatMap bound (lined known func)
  where
    bound :: Line -> [T.Text]
    bound (Dataized meta _) = [_spelling meta]
    bound (Morphed meta _) = [_spelling meta]
    bound (Undressed meta _) = [_spelling meta]
    bound (Evaluated meta _) = [_spelling meta]
    bound (Deferred meta _) = [_spelling meta]
    bound (Stayed meta _) = [_spelling meta]
    bound (Symbolized meta _) = [_spelling meta]
    bound (Rewritten meta _ _) = [_spelling meta]
    bound (Cast one _ two _) = [_spelling one, _spelling two]

dataizes :: Lambdas -> T.Text -> [(T.Text, T.Text)]
dataizes known func = [(_spelling meta, _spelling source) | Dataized meta source <- lined known func]

morphs :: Lambdas -> T.Text -> [(T.Text, T.Text)]
morphs known func = [(_spelling meta, _spelling source) | Morphed meta source <- lined known func]

undresses :: Lambdas -> T.Text -> [(T.Text, T.Text)]
undresses known func = [(_spelling meta, _spelling source) | Undressed meta source <- lined known func]

fired :: Lambdas -> T.Text -> [(T.Text, T.Text)]
fired known func = [(_spelling meta, _spelling source) | Evaluated meta source <- lined known func]

defers :: Lambdas -> T.Text -> [(T.Text, T.Text)]
defers known func = [(_spelling meta, _spelling source) | Deferred meta source <- lined known func]

stays :: Lambdas -> T.Text -> [(T.Text, T.Text)]
stays known func = [(_spelling meta, _spelling source) | Stayed meta source <- lined known func]

symbolizes :: Lambdas -> T.Text -> [(T.Text, T.Text)]
symbolizes known func = [(_spelling meta, _spelling source) | Symbolized meta source <- lined known func]

casts :: Lambdas -> T.Text -> [(T.Text, T.Text, T.Text, T.Text)]
casts known func =
  [ (_spelling one, _spelling first, _spelling two, _spelling second)
  | Cast one first two second <- lined known func
  ]

rewrites :: Lambdas -> T.Text -> [(T.Text, T.Text, Int)]
rewrites known func =
  [(_spelling meta, _spelling source, length rules) | Rewritten meta source rules <- lined known func]

truth :: T.Text
truth =
  "      rules:\n        - name: true-literal\n          pattern: Φ.true\n          result: Φ.bool( if ↦ ⟦ Δ ⤍ 01- ⟧ )\n"

rewrote :: [(String, String)] -> String -> IO Expression
rewrote rules term = do
  parsed <-
    mapM
      ( \(source, target) ->
          (\from to -> Y.Rule "kq" Nothing Nothing from to Nothing Nothing Nothing)
            <$> parseExpressionThrows source
            <*> parseExpressionThrows target
      )
      rules
  parseExpressionThrows term
    >>= fmap fst . rewritten (RuleContext buildTerm Nothing normal False) parsed

answers :: Lambdas -> T.Text -> Maybe Expression
answers known func = case _ending <$> matched known func of
  Just (Answering term) -> Just term
  _ -> Nothing

joining :: Lambdas -> T.Text -> Maybe (Either T.Text Expression)
joining known func = case _ending <$> matched known func of
  Just (Joining on _ _ _) -> Just (either (Left . _spelling) Right on)
  _ -> Nothing

sides :: Lambdas -> T.Text -> Maybe (Expression, Expression)
sides known func = case _ending <$> matched known func of
  Just (Joining _ left right _) -> Just (left, right)
  _ -> Nothing

fallback :: Lambdas -> T.Text -> Maybe Fabric
fallback known func = case _ending <$> matched known func of
  Just (Joining _ _ _ name) -> name
  _ -> Nothing

spec :: Spec
spec = do
  entryDefinitions
  retainedTerms
  castTerms
  lambdaOperations
  symbolSupply

entryDefinitions :: Spec
entryDefinitions = do
  describe "tells what a firing reads of its formation" $ do
    let reads' :: T.Text -> [Either Int Bytes] -> IO (Maybe [(Expression, Maybe Int)])
        reads' text operands = (\known -> readings operands <$> matched known "L_fork") <$> lambdasOf text
        path :: T.Text -> Expression
        path = ExDispatch ExXi . AtLabel

    it "pairs an operand brought down to a symbol with that symbol" $
      reads'
        "- λ: L_fork\n  dataize:\n    𝛿1: $.p\n    𝛿2: $.q\n  morph:\n    𝑛1: $.r\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
        [Left 47, Right (BtOne "A3")]
        `shouldReturn` Just [(path "p", Just 47), (path "q", Nothing), (path "r", Nothing)]

    it "names the sides of a join that are paths" $
      reads' joint [Left 58]
        `shouldReturn` Just [(path "c", Just 58), (path "a", Nothing), (path "b", Nothing)]

  describe "readLambdas" $ do
    entryKeys
    operandOrdering
    joinOrdering
    metaDependencies
    operandBlocks
    invalidEntries

  describe "terminators" $
    it "collects the terminators of every entry, each of them once" $ do
      known <-
        withLambdasOf
          "- λ: L_grün\n  terminators: [L_wurf, L_halt]\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n- λ: L_blau\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n- λ: L_rot\n  terminators: [L_halt, L_bruch]\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
          readLambdas
      terminators known `shouldBe` ["L_wurf", "L_halt", "L_bruch"]

  describe "thrown" $ do
    it "tells a formation holding a terminator raises" $ do
      term <- parseExpressionThrows "⟦ notiz ↦ \"schlecht\", λ ⤍ L_wurf ⟧"
      thrown ["L_wurf"] term `shouldBe` True

    it "tells an application of a formation holding a terminator raises" $ do
      term <- parseExpressionThrows "⟦ notiz ↦ ∅, λ ⤍ L_wurf ⟧( notiz ↦ \"schlecht\" )"
      thrown ["L_wurf"] term `shouldBe` True

    it "tells a formation holding another λ function does not raise" $ do
      term <- parseExpressionThrows "⟦ notiz ↦ \"schlecht\", λ ⤍ L_fang ⟧"
      thrown ["L_wurf"] term `shouldBe` False

    it "tells a dispatch off a formation holding a terminator does not raise" $ do
      term <- parseExpressionThrows "⟦ λ ⤍ L_wurf ⟧.notiz"
      thrown ["L_wurf"] term `shouldBe` False
  where
    entryKeys = do
      it "reads the λ function its key names" $ do
        known <- lambdasOf (entry "L_number_plus")
        answering known "L_number_plus" `shouldBe` Just "L_number_plus"

      it "reads one λ function for the whole family its key spells" $ do
        known <- lambdasOf (entry "L_box_[0-9]+_number")
        answering known "L_box_42_number" `shouldBe` Just "L_box_[0-9]+_number"

      it "does not match symbolic aliases as λ names" $ do
        known <- lambdasOf (entry "L_number_(plus|times)" <> "  alias: L_op\n")
        answering known "L_number_plus" `shouldBe` Just "L_number_(plus|times)"
        answering known "L_op" `shouldBe` Nothing

      it "reads two keys whose families share no λ name" $ do
        known <- lambdasOf (entry "L_[a-z]+_plus" <> entry "L_number_[0-9]+")
        answering known "L_number_42" `shouldBe` Just "L_number_[0-9]+"

      it "cannot read a λ function whose name merely starts with a key" $ do
        known <- lambdasOf (entry "L_number_plus")
        answering known "L_number_plus_twice" `shouldBe` Nothing

      it "reads a single key that no other key is compared with, even an anchored one" $ do
        known <- lambdasOf (entry "^L_a$")
        answering known "L_a" `shouldBe` Just "^L_a$"

      it "cannot read a λ function no entry answers" $ do
        known <- lambdasOf (entry "L_number_plus")
        answering known "L_bytes_not" `shouldBe` Nothing

      it "reads the operands of 'dataize' in the order their metas number them" $ do
        known <- lambdasOf "- λ: L_pair\n  dataize:\n    𝛿2: $.x\n    𝛿1: $.ρ\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
        map (_spelling . fst) (maybe [] _dataized (matched known "L_pair")) `shouldBe` ["𝛿1", "𝛿2"]

      it "reads the operands of 'dataize' in numeric order past nine" $ do
        known <-
          lambdasOf "- λ: L_pair\n  dataize:\n    𝛿10: $.b\n    𝛿9: $.a\n    𝛿1: $.ρ\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
        map (_spelling . fst) (maybe [] _dataized (matched known "L_pair")) `shouldBe` ["𝛿1", "𝛿9", "𝛿10"]

      it "reads a meta under both the name it is spelled with and the name it binds" $ do
        known <- lambdasOf "- λ: L_pair\n  dataize:\n    𝛿1: $.ρ\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
        map (_name . fst) (maybe [] _dataized (matched known "L_pair")) `shouldBe` ["d1"]

      it "keeps under 'dataize' only the operands reading '$'" $ do
        known <-
          lambdasOf "- λ: L_entry\n  morph:\n    𝑛1: $.v.φ\n  dataize:\n    𝛿1: $.n\n    𝛿2: 𝑛1\n  𝑛: ⟦ ⟧\n"
        map (_spelling . fst) (maybe [] _dataized (matched known "L_entry")) `shouldBe` ["𝛿1"]

      it "reads an operand of 'dataize' naming a meta as a line reading that meta" $ do
        known <-
          lambdasOf "- λ: L_entry\n  morph:\n    𝑛1: $.v.φ\n  dataize:\n    𝛿1: $.n\n    𝛿2: 𝑛1\n  𝑛: ⟦ ⟧\n"
        dataizes known "L_entry" `shouldBe` [("𝛿2", "𝑛1")]

      it "runs a 'dataize' line after the 'stay' line binding the meta it reads" $ do
        known <-
          lambdasOf
            "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  dataize:\n    𝛿1: 𝑛2\n  stay:\n    𝑛2: 𝑛1\n  𝑛: 𝑛2\n"
        order known "L_hold" `shouldBe` ["𝑛2", "𝛿1"]

      it "runs a 'dataize' line before an 'evaluate' line no meta orders" $ do
        known <-
          lambdasOf
            "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  dataize:\n    𝛿1: 𝑛1\n  evaluate:\n    𝑛2: 𝑛1\n  𝑛: 𝑛2\n"
        order known "L_hold" `shouldBe` ["𝛿1", "𝑛2"]

      it "reads the operands of 'morph' under expression metas" $ do
        known <- lambdasOf "- λ: L_pick\n  morph:\n    𝑛1: $.then\n    𝑛2: $.else\n  𝑛: 𝑛1\n"
        map (_spelling . fst) (maybe [] _morphed (matched known "L_pick")) `shouldBe` ["𝑛1", "𝑛2"]

      it "keeps under 'morph' only the operands reading '$'" $ do
        known <- lambdasOf "- λ: L_hold\n  morph:\n    𝑛1: $.a\n    𝑛3: 𝑛2\n  stay:\n    𝑛2: 𝑛1\n  𝑛: 𝑛3\n"
        map (_spelling . fst) (maybe [] _morphed (matched known "L_hold")) `shouldBe` ["𝑛1"]

      it "reads an operand of 'morph' naming a meta as a line reading that meta" $ do
        known <- lambdasOf "- λ: L_hold\n  morph:\n    𝑛1: $.a\n    𝑛3: 𝑛2\n  stay:\n    𝑛2: 𝑛1\n  𝑛: 𝑛3\n"
        morphs known "L_hold" `shouldBe` [("𝑛3", "𝑛2")]
    operandOrdering = do
      it "runs a 'morph' line after the 'rewrite' line binding the meta it reads" $ do
        known <-
          lambdasOf
            ( "- λ: L_hold\n  morph:\n    𝑛1: $.a\n    𝑛3: 𝑛2\n  rewrite:\n    𝑛2:\n      of: 𝑛1\n"
                <> truth
                <> "  𝑛: 𝑛3\n"
            )
        order known "L_hold" `shouldBe` ["𝑛2", "𝑛3"]

      it "runs a 'morph' line before an 'evaluate' line no meta orders" $ do
        known <-
          lambdasOf
            "- λ: L_hold\n  morph:\n    𝑛1: $.a\n    𝑛4: 𝑛2\n  stay:\n    𝑛2: 𝑛1\n  evaluate:\n    𝑛3: 𝑛2\n  𝑛: 𝑛3\n"
        order known "L_hold" `shouldBe` ["𝑛2", "𝑛4", "𝑛3"]

      it "reads the term an operand is reduced from" $ do
        known <- lambdasOf "- λ: L_pair\n  dataize:\n    𝛿1: $.x\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
        operand <- parseExpressionThrows "$.x"
        map snd (maybe [] _dataized (matched known "L_pair")) `shouldBe` [operand]

      it "reads the term the firing answers with" $ do
        known <- lambdasOf "- λ: L_pair\n  𝑛: Φ.number( φ ↦ ⟦ λ ⤍ 𝜎 ⟧ )\n"
        term <- parseExpressionThrows "Φ.number( φ ↦ ⟦ λ ⤍ 𝜎 ⟧ )"
        answers known "L_pair" `shouldBe` Just term

      it "reads a 'join' block joining on a meta 'dataize' bound" $ do
        known <- lambdasOf joint
        joining known "L_fork" `shouldBe` Just (Left "𝛿1")

      it "reads a 'join' block joining on a path from '$' as one that dataizes nothing" $ do
        known <- lambdasOf "- λ: L_join\n  join:\n    on: $.on\n    left: $.left\n    right: $.right\n"
        path <- parseExpressionThrows "$.on"
        joining known "L_join" `shouldBe` Just (Right path)

      it "reads the two sides of a 'join' block as terms" $ do
        known <- lambdasOf joint
        left <- parseExpressionThrows "$.a"
        right <- parseExpressionThrows "$.b"
        sides known "L_fork" `shouldBe` Just (left, right)

      it "reads a 'join' block whose sides are metas 'morph' and 'stay' bound" $ do
        known <-
          lambdasOf
            "- λ: L_fork\n  dataize:\n    𝛿1: $.c\n  morph:\n    𝑛1: $.a\n    𝑛2: $.b\n  stay:\n    𝑛3: 𝑛1\n  join:\n    on: 𝛿1\n    left: 𝑛3\n    right: 𝑛2\n"
        left <- parseExpressionThrows "𝑛3"
        right <- parseExpressionThrows "𝑛2"
        sides known "L_fork" `shouldBe` Just (left, right)

      it "reads a 'join' block whose sides are metas 'symbolize' bound" $ do
        known <-
          lambdasOf
            "- λ: L_fork\n  dataize:\n    𝛿1: $.c\n  morph:\n    𝑛1: $.a\n    𝑛2: $.b\n  symbolize:\n    𝑛3: 𝑛1\n    𝑛4: 𝑛2\n  join:\n    on: 𝛿1\n    left: 𝑛3\n    right: 𝑛4\n"
        left <- parseExpressionThrows "𝑛3"
        right <- parseExpressionThrows "𝑛4"
        sides known "L_fork" `shouldBe` Just (left, right)

      it "reads a 'join' block whose sides are metas 'defer' bound" $ do
        known <-
          lambdasOf
            "- λ: L_fork\n  dataize:\n    𝛿1: $.c\n  morph:\n    𝑛1: $.a\n    𝑛2: $.b\n  defer:\n    𝑛3: 𝑛1\n    𝑛4: 𝑛2\n  join:\n    on: 𝛿1\n    left: 𝑛3\n    right: 𝑛4\n"
        left <- parseExpressionThrows "𝑛3"
        right <- parseExpressionThrows "𝑛4"
        sides known "L_fork" `shouldBe` Just (left, right)

      it "reads a 'join' block whose sides are metas 'evaluate' bound" $ do
        known <-
          lambdasOf
            "- λ: L_fork\n  dataize:\n    𝛿1: $.c\n  morph:\n    𝑛1: $.a\n    𝑛2: $.b\n  evaluate:\n    𝑛3: 𝑛1\n    𝑛4: 𝑛2\n  join:\n    on: 𝛿1\n    left: 𝑛3\n    right: 𝑛4\n"
        left <- parseExpressionThrows "𝑛3"
        right <- parseExpressionThrows "𝑛4"
        sides known "L_fork" `shouldBe` Just (left, right)

      it "runs each 'evaluate' line of a join right after the 'stay' line it reads" $ do
        known <-
          lambdasOf
            "- λ: L_fork\n  dataize:\n    𝛿1: $.φ\n  morph:\n    𝑛1: $.left\n    𝑛2: $.right\n  stay:\n    𝑛3: 𝑛1\n    𝑛4: 𝑛2\n  evaluate:\n    𝑛5: 𝑛3\n    𝑛6: 𝑛4\n  symbolize:\n    𝑛7: 𝑛5\n    𝑛8: 𝑛6\n  defer:\n    𝑛9: 𝑛7\n    𝑛10: 𝑛8\n  join:\n    on: 𝛿1\n    left: 𝑛9\n    right: 𝑛10\n"
        order known "L_fork" `shouldBe` ["𝑛3", "𝑛5", "𝑛4", "𝑛6", "𝑛7", "𝑛9", "𝑛8", "𝑛10"]
    joinOrdering = do
      it "runs each 'defer' line of a join right after the 'symbolize' line it reads" $ do
        known <-
          lambdasOf
            "- λ: L_fork\n  dataize:\n    𝛿1: $.c\n  morph:\n    𝑛1: $.a\n    𝑛2: $.b\n  defer:\n    𝑛7: 𝑛5\n    𝑛8: 𝑛6\n  symbolize:\n    𝑛5: 𝑛3\n    𝑛6: 𝑛4\n  stay:\n    𝑛3: 𝑛1\n    𝑛4: 𝑛2\n  join:\n    on: 𝛿1\n    left: 𝑛7\n    right: 𝑛8\n"
        order known "L_fork" `shouldBe` ["𝑛3", "𝑛4", "𝑛5", "𝑛7", "𝑛6", "𝑛8"]

      it "reads a 'join' block with one side a path and the other a meta" $ do
        known <-
          lambdasOf
            "- λ: L_fork\n  dataize:\n    𝛿1: $.c\n  morph:\n    𝑛1: $.b\n  join:\n    on: 𝛿1\n    left: $.a\n    right: 𝑛1\n"
        left <- parseExpressionThrows "$.a"
        right <- parseExpressionThrows "𝑛1"
        sides known "L_fork" `shouldBe` Just (left, right)

      it "reads the λ function the 'otherwise' of a 'join' block names" $ do
        known <- lambdasOf (joint <> "    otherwise: L_join\n")
        fallback known "L_fork" `shouldBe` Just (fabric (Function "L_join"))

      it "reads the names of the parts of a fabricated formation the 'otherwise' of a 'join' block gives" $ do
        known <-
          lambdasOf
            (joint <> "    otherwise:\n      λ: L_join\n      on: c🌵\n      left: a🌵\n      right: b🌵\n")
        fallback known "L_fork"
          `shouldBe` Just (Fabric (Function "L_join") (AtLabel "c🌵") (AtLabel "a🌵") (AtLabel "b🌵"))

      it
        "keeps the default name of a part of a fabricated formation the 'otherwise' of a 'join' block does not give"
        $ do
          known <- lambdasOf (joint <> "    otherwise:\n      λ: L_join\n      left: a🌵\n")
          fallback known "L_fork"
            `shouldBe` Just (Fabric (Function "L_join") (AtLabel "on🌵") (AtLabel "a🌵") (AtLabel "right🌵"))

      it "reads an 'otherwise' holding only a λ as one keeping every default name" $ do
        known <- lambdasOf (joint <> "    otherwise:\n      λ: L_join\n")
        fallback known "L_fork" `shouldBe` Just (fabric (Function "L_join"))

      it "reads a 'join' block with no 'otherwise' as one fabricating nothing" $ do
        known <- lambdasOf joint
        fallback known "L_fork" `shouldBe` Nothing

      it "reads an entry with a 'join' block as one answering no term of its own" $ do
        known <- lambdasOf joint
        answers known "L_fork" `shouldBe` Nothing

      it "reads an entry with an '𝑛' key as one joining nowhere" $ do
        known <- lambdasOf (entry "L_pair")
        joining known "L_pair" `shouldBe` Nothing

      it "reads the lines of 'defer' with the metas they read" $ do
        known <-
          lambdasOf
            "- λ: L_hold\n  morph:\n    𝑛1: $.a\n    𝑛2: $.b\n  defer:\n    𝑛4: 𝑛2\n    𝑛3: 𝑛1\n  𝑛: 𝑛3\n"
        defers known "L_hold" `shouldBe` [("𝑛3", "𝑛1"), ("𝑛4", "𝑛2")]

      it "reads the metas the lines of 'evaluate' fire" $ do
        known <-
          lambdasOf
            "- λ: L_hold\n  morph:\n    𝑛1: $.a\n    𝑛2: $.b\n  evaluate:\n    𝑛3: 𝑛1\n    𝑛4: 𝑛2\n  𝑛: 𝑛3\n"
        fired known "L_hold" `shouldBe` [("𝑛3", "𝑛1"), ("𝑛4", "𝑛2")]

      it "reads an 'evaluate' line firing what the line above it fired" $ do
        known <-
          lambdasOf "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  evaluate:\n    𝑛2: 𝑛1\n    𝑛3: 𝑛2\n  𝑛: 𝑛3\n"
        fired known "L_hold" `shouldBe` [("𝑛2", "𝑛1"), ("𝑛3", "𝑛2")]

      it "runs an 'evaluate' line before a 'defer' line no meta orders" $ do
        known <-
          lambdasOf
            "- λ: L_hold\n  morph:\n    𝑛1: $.a\n    𝑛2: $.b\n  defer:\n    𝑛4: 𝑛2\n  evaluate:\n    𝑛3: 𝑛1\n  𝑛: 𝑛3\n"
        order known "L_hold" `shouldBe` ["𝑛3", "𝑛4"]

      it "runs a line before the line of its own block reading what it made" $ do
        known <-
          lambdasOf "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  evaluate:\n    𝑛2: 𝑛3\n    𝑛3: 𝑛1\n  𝑛: 𝑛2\n"
        order known "L_hold" `shouldBe` ["𝑛3", "𝑛2"]
    metaDependencies = do
      it "runs the lines in the order of the metas they read, whatever the order of their blocks" $ do
        known <-
          lambdasOf
            "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  evaluate:\n    𝑛3: 𝑛2\n  defer:\n    𝑛2: 𝑛1\n  𝑛: 𝑛3\n"
        order known "L_hold" `shouldBe` ["𝑛2", "𝑛3"]

      it "reads an entry naming no 'evaluate' block at all" $ do
        known <- lambdasOf "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  𝑛: 𝑛1\n"
        fired known "L_hold" `shouldBe` []

      it "reads the lines of 'stay' with the metas they read" $ do
        known <-
          lambdasOf
            "- λ: L_hold\n  morph:\n    𝑛1: $.a\n    𝑛2: $.b\n  stay:\n    𝑛4: 𝑛2\n    𝑛3: 𝑛1\n  𝑛: 𝑛3\n"
        stays known "L_hold" `shouldBe` [("𝑛3", "𝑛1"), ("𝑛4", "𝑛2")]

      it "runs a 'stay' line after the line binding the meta it reads" $ do
        known <-
          lambdasOf
            "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  stay:\n    𝑛3: 𝑛2\n  evaluate:\n    𝑛2: 𝑛1\n  𝑛: 𝑛3\n"
        order known "L_hold" `shouldBe` ["𝑛2", "𝑛3"]

      it "runs a 'defer' line before a 'stay' line no meta orders" $ do
        known <-
          lambdasOf
            "- λ: L_hold\n  morph:\n    𝑛1: $.a\n    𝑛2: $.b\n  stay:\n    𝑛3: 𝑛1\n  defer:\n    𝑛4: 𝑛2\n  𝑛: 𝑛3\n"
        order known "L_hold" `shouldBe` ["𝑛4", "𝑛3"]

      it "reads an entry naming no 'stay' block at all" $ do
        known <- lambdasOf "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  𝑛: 𝑛1\n"
        stays known "L_hold" `shouldBe` []

      it "reads the lines of 'symbolize' with the metas they read" $ do
        known <-
          lambdasOf
            "- λ: L_hold\n  morph:\n    𝑛1: $.a\n    𝑛2: $.b\n  symbolize:\n    𝑛4: 𝑛2\n    𝑛3: 𝑛1\n  𝑛: 𝑛3\n"
        symbolizes known "L_hold" `shouldBe` [("𝑛3", "𝑛1"), ("𝑛4", "𝑛2")]

      it "runs a 'symbolize' line after the 'stay' line binding the meta it reads" $ do
        known <-
          lambdasOf
            "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  symbolize:\n    𝑛3: 𝑛2\n  stay:\n    𝑛2: 𝑛1\n  𝑛: 𝑛3\n"
        order known "L_hold" `shouldBe` ["𝑛2", "𝑛3"]

      it "runs a 'stay' line before a 'symbolize' line no meta orders" $ do
        known <-
          lambdasOf
            "- λ: L_hold\n  morph:\n    𝑛1: $.a\n    𝑛2: $.b\n  symbolize:\n    𝑛3: 𝑛1\n  stay:\n    𝑛4: 𝑛2\n  𝑛: 𝑛3\n"
        order known "L_hold" `shouldBe` ["𝑛4", "𝑛3"]

      it "reads an entry naming no 'symbolize' block at all" $ do
        known <- lambdasOf "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  𝑛: 𝑛1\n"
        symbolizes known "L_hold" `shouldBe` []

      it "keeps under 'undress' only the operands reading '$'" $ do
        known <-
          lambdasOf "- λ: L_hold\n  undress:\n    𝑛1: $.a\n    𝑛3: 𝑛2\n  stay:\n    𝑛2: 𝑛1\n  𝑛: 𝑛3\n"
        map (_spelling . fst) (maybe [] _undressed (matched known "L_hold")) `shouldBe` ["𝑛1"]

      it "reads the lines of 'undress' with the metas they read" $ do
        known <-
          lambdasOf
            "- λ: L_hold\n  morph:\n    𝑛1: $.a\n    𝑛2: $.b\n  undress:\n    𝑛4: 𝑛2\n    𝑛3: 𝑛1\n  𝑛: 𝑛3\n"
        undresses known "L_hold" `shouldBe` [("𝑛3", "𝑛1"), ("𝑛4", "𝑛2")]

      it "runs a 'morph' line reading what an operand of 'undress' bound" $ do
        known <- lambdasOf "- λ: L_hold\n  undress:\n    𝑛1: $.a\n  morph:\n    𝑛2: 𝑛1\n  𝑛: 𝑛2\n"
        morphs known "L_hold" `shouldBe` [("𝑛2", "𝑛1")]

      it "runs an 'undress' line after the 'stay' line binding the meta it reads" $ do
        known <-
          lambdasOf
            "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  undress:\n    𝑛3: 𝑛2\n  stay:\n    𝑛2: 𝑛1\n  𝑛: 𝑛3\n"
        order known "L_hold" `shouldBe` ["𝑛2", "𝑛3"]
    operandBlocks = do
      it "reads a 'join' block whose sides are metas 'undress' bound" $ do
        known <-
          lambdasOf
            "- λ: L_fork\n  dataize:\n    𝛿1: $.c\n  undress:\n    𝑛1: $.a\n    𝑛2: $.b\n  join:\n    on: 𝛿1\n    left: 𝑛1\n    right: 𝑛2\n"
        left <- parseExpressionThrows "𝑛1"
        right <- parseExpressionThrows "𝑛2"
        sides known "L_fork" `shouldBe` Just (left, right)

      it "reads an entry naming no 'undress' block at all" $ do
        known <- lambdasOf "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  𝑛: 𝑛1\n"
        undresses known "L_hold" `shouldBe` []

      it "reads the lines of 'rewrite' with the metas they read and the count of their rules" $ do
        known <-
          lambdasOf
            ( "- λ: L_hold\n  morph:\n    𝑛1: $.a\n    𝑛2: $.b\n  rewrite:\n    𝑛4:\n      of: 𝑛2\n"
                <> truth
                <> "        - name: false-literal\n          pattern: Φ.false\n          result: Φ.bool( if ↦ ⟦ Δ ⤍ 00- ⟧ )\n    𝑛3:\n      of: 𝑛1\n"
                <> truth
                <> "  𝑛: 𝑛3\n"
            )
        rewrites known "L_hold" `shouldBe` [("𝑛3", "𝑛1", 1), ("𝑛4", "𝑛2", 2)]

      it "reads a line of 'rewrite' sharing its rules with another one through a YAML anchor" $ do
        known <-
          lambdasOf
            "- λ: L_hold\n  morph:\n    𝑛1: $.a\n    𝑛2: $.b\n  rewrite:\n    𝑛3:\n      of: 𝑛1\n      rules: &bool\n        - name: true-literal\n          pattern: Φ.true\n          result: Φ.bool( if ↦ ⟦ Δ ⤍ 01- ⟧ )\n    𝑛4:\n      of: 𝑛2\n      rules: *bool\n  𝑛: 𝑛3\n"
        rewrites known "L_hold" `shouldBe` [("𝑛3", "𝑛1", 1), ("𝑛4", "𝑛2", 1)]

      it "runs a 'rewrite' line after the 'evaluate' line binding the meta it reads" $ do
        known <-
          lambdasOf
            ( "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  rewrite:\n    𝑛3:\n      of: 𝑛2\n"
                <> truth
                <> "  evaluate:\n    𝑛2: 𝑛1\n  𝑛: 𝑛3\n"
            )
        order known "L_hold" `shouldBe` ["𝑛2", "𝑛3"]

      it "runs a 'rewrite' line before a 'symbolize' line no meta orders" $ do
        known <-
          lambdasOf
            ( "- λ: L_hold\n  morph:\n    𝑛1: $.a\n    𝑛2: $.b\n  symbolize:\n    𝑛3: 𝑛1\n  rewrite:\n    𝑛4:\n      of: 𝑛2\n"
                <> truth
                <> "  𝑛: 𝑛3\n"
            )
        order known "L_hold" `shouldBe` ["𝑛4", "𝑛3"]

      it "reads a 'join' block whose sides are metas 'rewrite' bound" $ do
        known <-
          lambdasOf
            ( "- λ: L_fork\n  dataize:\n    𝛿1: $.c\n  morph:\n    𝑛1: $.a\n    𝑛2: $.b\n  rewrite:\n    𝑛3:\n      of: 𝑛1\n"
                <> truth
                <> "    𝑛4:\n      of: 𝑛2\n"
                <> truth
                <> "  join:\n    on: 𝛿1\n    left: 𝑛3\n    right: 𝑛4\n"
            )
        left <- parseExpressionThrows "𝑛3"
        right <- parseExpressionThrows "𝑛4"
        sides known "L_fork" `shouldBe` Just (left, right)

      it "reads an entry naming no 'rewrite' block at all" $ do
        known <- lambdasOf "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  𝑛: 𝑛1\n"
        rewrites known "L_hold" `shouldBe` []

      it "reads the two lines of 'cast' as one line casting the pair of metas they read" $ do
        known <-
          lambdasOf
            "- λ: L_hold\n  morph:\n    𝑛1: $.a\n    𝑛2: $.b\n  cast:\n    𝑛4: 𝑛2\n    𝑛3: 𝑛1\n  𝑛: 𝑛3\n"
        casts known "L_hold" `shouldBe` [("𝑛3", "𝑛1", "𝑛4", "𝑛2")]

      it "runs an 'evaluate' line after the 'cast' block binding the meta it reads" $ do
        known <-
          lambdasOf
            "- λ: L_hold\n  morph:\n    𝑛1: $.a\n    𝑛2: $.b\n  evaluate:\n    𝑛5: 𝑛4\n  cast:\n    𝑛3: 𝑛1\n    𝑛4: 𝑛2\n  𝑛: 𝑛5\n"
        order known "L_hold" `shouldBe` ["𝑛3", "𝑛4", "𝑛5"]
    invalidEntries = do
      it "runs a 'cast' block after the 'defer' lines binding both metas it reads" $ do
        known <-
          lambdasOf
            "- λ: L_hold\n  morph:\n    𝑛1: $.a\n    𝑛2: $.b\n  cast:\n    𝑛5: 𝑛3\n    𝑛6: 𝑛4\n  defer:\n    𝑛3: 𝑛1\n    𝑛4: 𝑛2\n  𝑛: 𝑛5\n"
        order known "L_hold" `shouldBe` ["𝑛3", "𝑛4", "𝑛5", "𝑛6"]

      it "runs a 'symbolize' line before a 'cast' block no meta orders" $ do
        known <-
          lambdasOf
            "- λ: L_hold\n  morph:\n    𝑛1: $.a\n    𝑛2: $.b\n  cast:\n    𝑛3: 𝑛1\n    𝑛4: 𝑛2\n  symbolize:\n    𝑛5: 𝑛1\n  𝑛: 𝑛3\n"
        order known "L_hold" `shouldBe` ["𝑛5", "𝑛3", "𝑛4"]

      it "reads a 'join' block whose sides are metas 'cast' bound" $ do
        known <-
          lambdasOf
            "- λ: L_fork\n  dataize:\n    𝛿1: $.c\n  morph:\n    𝑛1: $.a\n    𝑛2: $.b\n  cast:\n    𝑛3: 𝑛1\n    𝑛4: 𝑛2\n  join:\n    on: 𝛿1\n    left: 𝑛3\n    right: 𝑛4\n"
        left <- parseExpressionThrows "𝑛3"
        right <- parseExpressionThrows "𝑛4"
        sides known "L_fork" `shouldBe` Just (left, right)

      it "reads an entry naming no 'cast' block at all" $ do
        known <- lambdasOf "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  𝑛: 𝑛1\n"
        casts known "L_hold" `shouldBe` []

      it "reads an entry naming no 'defer' block at all" $ do
        known <- lambdasOf "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  𝑛: 𝑛1\n"
        defers known "L_hold" `shouldBe` []

      it "reads an entry naming neither operand block" $ do
        known <- lambdasOf "- λ: L_pair\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
        map (_spelling . fst) (maybe [] _dataized (matched known "L_pair")) `shouldBe` []

      forM_
        ( entryErrors
            ++ operandErrors
            ++ evaluationErrors
            ++ dataizationErrors
            ++ morphingErrors
            ++ deferralErrors
            ++ undressingErrors
            ++ symbolErrors
            ++ rewriteErrors
            ++ castErrors
            ++ joinErrors
            ++ fallbackErrors
            ++ sideErrors
            ++ schemaErrors
        )
        ( \(desc, text, reason) ->
            it ("cannot read " ++ desc) $
              lambdasOf text `shouldThrow` (\err -> reason `isInfixOf` show (err :: SomeException))
        )
    entryErrors =
      [
        ( "a file which is no list of entries" :: String
        , "λ: L_pair\n" :: T.Text
        , "cannot be read" :: String
        )
      , ("an entry with no λ key", "- 𝑛: ⟦ λ ⤍ 𝜎 ⟧\n", "no 'λ' key")
      ,
        ( "an entry with no answer at all"
        , "- λ: L_pair\n"
        , "The entry of λ function 'L_pair' has neither an '𝑛' key nor a 'join' block"
        )
      , ("an entry whose answer is no term of the calculus", "- λ: L_pair\n  𝑛: ⟦ λ ⤍\n", "cannot be read")
      , ("two entries under one key", entry "L_pair" <> entry "L_pair", "is used by more than one entry")
      ,
        ( "two entries with overlapping regular expressions"
        , entry "L_(foo|bar)" <> entry "L_foo"
        , "match some of the same lambda names"
        )
      ,
        ( "two keys overlapping on a name neither of them spells"
        , entry "L_[a-z]+_plus" <> entry "L_number_[a-z]+"
        , "such as 'L_number_plus'"
        )
      ,
        ( "a key with a back reference phino cannot compare"
        , entry "L_(a)\\1" <> entry "L_b"
        , "cannot be compared"
        )
      , ("a key which is no regular expression", entry "L_[pair", "is not a regular expression")
      ]
    operandErrors =
      [
        ( "an operand of 'dataize' which is no bytes meta"
        , "- λ: L_pair\n  dataize:\n    𝑛1: $.x\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
        , "is not a bytes meta"
        )
      ,
        ( "an operand of 'morph' which is no expression meta"
        , "- λ: L_pair\n  morph:\n    𝛿1: $.x\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
        , "is not an expression meta"
        )
      ,
        ( "an operand referencing a meta the entry never matched"
        , "- λ: L_pair\n  dataize:\n    𝛿1: '!n'\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
        , "cannot be referenced"
        )
      ,
        ( "an answer reading the data its operands came down to"
        , "- λ: L_pair\n  dataize:\n    𝛿1: $.ρ\n  𝑛: ⟦ Δ ⤍ 𝛿1 ⟧\n"
        , "reads data"
        )
      ,
        ( "an answer writing a numbered symbol"
        , "- λ: L_pair\n  𝑛: '⟦ a ↦ ⟦ λ ⤍ 𝜎1 ⟧, b ↦ ⟦ λ ⤍ 𝜎 ⟧ ⟧'\n"
        , "writes the numbered symbol '𝜎1'"
        )
      ,
        ( "an answer carrying an anonymous meta of another kind"
        , "- λ: L_pair\n  𝑛: '⟦ φ ↦ !n ⟧'\n"
        , "cannot be referenced"
        )
      ]
    evaluationErrors =
      [
        ( "an 'evaluate' line firing a meta the entry never bound"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  evaluate:\n    𝑛3: 𝑛2\n  𝑛: 𝑛3\n"
        , "names no meta bound by 'morph' or by any line"
        )
      ,
        ( "an 'evaluate' line bound to what is no expression meta"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  evaluate:\n    𝛿1: 𝑛1\n  𝑛: 𝑛1\n"
        , "is not an expression meta"
        )
      ,
        ( "an 'evaluate' line firing a meta that came down to data"
        , "- λ: L_hold\n  dataize:\n    𝛿1: $.ρ\n  evaluate:\n    𝑛1: 𝛿1\n  𝑛: 𝑛1\n"
        , "is not an expression meta"
        )
      ,
        ( "an 'evaluate' line firing a term instead of a meta"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  evaluate:\n    𝑛2: $.a\n  𝑛: 𝑛2\n"
        , "is not an expression meta"
        )
      ,
        ( "a meta bound by 'morph' and again by 'evaluate'"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  evaluate:\n    𝑛1: 𝑛1\n  𝑛: 𝑛1\n"
        , "The meta '𝑛1' of λ function 'L_hold' is bound by more than one line"
        )
      ,
        ( "a line reading the meta it binds"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  evaluate:\n    𝑛2: 𝑛2\n  𝑛: 𝑛2\n"
        , "The line binding '𝑛2' of λ function 'L_hold' reads the meta it binds"
        )
      ,
        ( "two lines reading what each other made"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  evaluate:\n    𝑛2: 𝑛3\n  defer:\n    𝑛3: 𝑛2\n  𝑛: 𝑛2\n"
        , "The line binding '𝑛2' of λ function 'L_hold' reads the meta it binds"
        )
      ,
        ( "a line reading what two lines reading each other made, blaming one of the two"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  evaluate:\n    𝑛5: 𝑛3\n  defer:\n    𝑛3: 𝑛4\n    𝑛4: 𝑛3\n  𝑛: 𝑛5\n"
        , "The line binding '𝑛3' of λ function 'L_hold' reads the meta it binds"
        )
      ,
        ( "an answer naming a meta no block binds"
        , "- λ: L_pair\n  dataize:\n    𝛿1: $.ρ\n  𝑛: 𝑛7\n"
        , "reads the meta 'n7' that no block binds"
        )
      ]
    dataizationErrors =
      [
        ( "an operand of 'dataize' reading a meta"
        , "- λ: L_pair\n  dataize:\n    𝛿1: $.x.𝜏1\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
        , "of 'dataize' of λ function 'L_pair' reads the meta 't1'"
        )
      ,
        ( "an operand of 'dataize' reading a meta inside a term"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  dataize:\n    𝛿1: 𝑛1.x\n  𝑛: 𝑛1\n"
        , "The operand '𝛿1' of 'dataize' of λ function 'L_hold' reads the meta 'n1', while only a path from '$' or a meta alone can be reduced there"
        )
      ,
        ( "an operand of 'dataize' naming a meta nothing binds"
        , "- λ: L_hold\n  dataize:\n    𝛿1: 𝑛5\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
        , "The operand '𝑛5' of λ function 'L_hold' names no meta bound by 'morph' or by any line"
        )
      ,
        ( "an operand of 'dataize' which is no term of the calculus"
        , "- λ: L_hold\n  dataize:\n    𝛿1: ⟦ λ ⤍\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
        , "Error in $[0].dataize.𝛿1: expression:1:6"
        )
      ,
        ( "an operand of 'dataize' naming a meta that came down to data"
        , "- λ: L_hold\n  dataize:\n    𝛿1: $.a\n    𝛿2: 𝛿1\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
        , "Error in $[0].dataize.𝛿2"
        )
      ]
    morphingErrors =
      [
        ( "an operand of 'morph' reading a meta"
        , "- λ: L_pair\n  morph:\n    𝑛1: $.x.𝜏1\n  𝑛: 𝑛1\n"
        , "of 'morph' of λ function 'L_pair' reads the meta 't1'"
        )
      ,
        ( "an operand of 'morph' reading a meta inside a term"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n    𝑛2: 𝑛1.x\n  𝑛: 𝑛2\n"
        , "The operand '𝑛2' of 'morph' of λ function 'L_hold' reads the meta 'n1', while only a path from '$' or a meta alone can be reduced there"
        )
      ,
        ( "an operand of 'morph' naming a meta nothing binds"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n    𝑛2: 𝑛5\n  𝑛: 𝑛2\n"
        , "The operand '𝑛5' of λ function 'L_hold' names no meta bound by 'morph' or by any line"
        )
      ,
        ( "an operand of 'morph' which is no term of the calculus"
        , "- λ: L_hold\n  morph:\n    𝑛1: ⟦ λ ⤍\n  𝑛: 𝑛1\n"
        , "Error in $[0].morph.𝑛1: expression:1:6"
        )
      ,
        ( "an operand of 'morph' naming the meta it binds"
        , "- λ: L_hold\n  morph:\n    𝑛1: 𝑛1\n  𝑛: 𝑛1\n"
        , "The line binding '𝑛1' of λ function 'L_hold' reads the meta it binds"
        )
      ]
    deferralErrors =
      [
        ( "a 'defer' line deferring a meta the entry never bound"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  defer:\n    𝑛3: 𝑛2\n  𝑛: 𝑛3\n"
        , "names no meta bound by 'morph' or by any line"
        )
      ,
        ( "a 'defer' line bound to what is no expression meta"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  defer:\n    𝛿1: 𝑛1\n  𝑛: 𝑛1\n"
        , "is not an expression meta"
        )
      ,
        ( "a meta bound by 'defer' and again by 'evaluate'"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  defer:\n    𝑛2: 𝑛1\n  evaluate:\n    𝑛2: 𝑛1\n  𝑛: 𝑛2\n"
        , "The meta '𝑛2' of λ function 'L_hold' is bound by more than one line"
        )
      ,
        ( "a meta bound by 'evaluate' and again by 'defer' in its other spelling"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  evaluate:\n    𝑛3: 𝑛1\n  defer:\n    \"!n3\": 𝑛1\n  𝑛: 𝑛3\n"
        , "The meta '!n3' of λ function 'L_hold' is bound by more than one line"
        )
      ,
        ( "a meta bound twice by 'defer' in its two spellings"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n    𝑛2: $.b\n  defer:\n    𝑛3: 𝑛1\n    \"!n3\": 𝑛2\n  𝑛: 𝑛3\n"
        , "is bound by more than one line"
        )
      ]
    undressingErrors =
      [
        ( "an operand of 'undress' which is no expression meta"
        , "- λ: L_hold\n  undress:\n    𝛿1: $.a\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
        , "is not an expression meta"
        )
      ,
        ( "an operand of 'undress' reading a meta inside a term"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  undress:\n    𝑛2: 𝑛1.x\n  𝑛: 𝑛2\n"
        , "The operand '𝑛2' of 'undress' of λ function 'L_hold' reads the meta 'n1', while only a path from '$' or a meta alone can be reduced there"
        )
      ,
        ( "an operand of 'undress' naming a meta nothing binds"
        , "- λ: L_hold\n  undress:\n    𝑛2: 𝑛5\n  𝑛: 𝑛2\n"
        , "The operand '𝑛5' of λ function 'L_hold' names no meta bound by 'morph' or by any line"
        )
      ,
        ( "a meta bound by 'morph' and again by 'undress'"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  undress:\n    𝑛1: $.b\n  𝑛: 𝑛1\n"
        , "The meta '𝑛1' of λ function 'L_hold' is bound by more than one line"
        )
      ]
    symbolErrors =
      [
        ( "a 'stay' line keeping a meta the entry never bound"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  stay:\n    𝑛3: 𝑛2\n  𝑛: 𝑛3\n"
        , "names no meta bound by 'morph' or by any line"
        )
      ,
        ( "a 'stay' line bound to what is no expression meta"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  stay:\n    𝛿1: 𝑛1\n  𝑛: 𝑛1\n"
        , "is not an expression meta"
        )
      ,
        ( "a 'stay' line keeping a term instead of a meta"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  stay:\n    𝑛2: $.a\n  𝑛: 𝑛2\n"
        , "is not an expression meta"
        )
      ,
        ( "a 'symbolize' line reading a meta the entry never bound"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  symbolize:\n    𝑛3: 𝑛2\n  𝑛: 𝑛3\n"
        , "names no meta bound by 'morph' or by any line"
        )
      ,
        ( "a 'symbolize' line reading a term instead of a meta"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  symbolize:\n    𝑛2: $.a\n  𝑛: 𝑛2\n"
        , "is not an expression meta"
        )
      ,
        ( "a meta bound by 'stay' and again by 'symbolize'"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  stay:\n    𝑛2: 𝑛1\n  symbolize:\n    𝑛2: 𝑛1\n  𝑛: 𝑛2\n"
        , "The meta '𝑛2' of λ function 'L_hold' is bound by more than one line"
        )
      ]
    rewriteErrors =
      [
        ( "a 'rewrite' line reading a meta the entry never bound"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  rewrite:\n    𝑛3:\n      of: 𝑛2\n" <> truth <> "  𝑛: 𝑛3\n"
        , "names no meta bound by 'morph' or by any line"
        )
      ,
        ( "a 'rewrite' line bound to what is no expression meta"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  rewrite:\n    𝛿1:\n      of: 𝑛1\n" <> truth <> "  𝑛: 𝑛1\n"
        , "is not an expression meta"
        )
      ,
        ( "a 'rewrite' line reading a term instead of a meta"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  rewrite:\n    𝑛2:\n      of: $.a\n" <> truth <> "  𝑛: 𝑛2\n"
        , "is not an expression meta"
        )
      ,
        ( "a 'rewrite' line naming no meta it reads"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  rewrite:\n    𝑛2:\n" <> truth <> "  𝑛: 𝑛2\n"
        , "The line '𝑛2' of the 'rewrite' block of λ function 'L_hold' has no 'of' key"
        )
      ,
        ( "a 'rewrite' line holding no rules"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  rewrite:\n    𝑛2:\n      of: 𝑛1\n  𝑛: 𝑛2\n"
        , "The line '𝑛2' of the 'rewrite' block of λ function 'L_hold' has no 'rules' key"
        )
      ,
        ( "a 'rewrite' line with a key it does not read"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  rewrite:\n    𝑛2:\n      of: 𝑛1\n      once: true\n"
            <> truth
            <> "  𝑛: 𝑛2\n"
        , "The key 'once' of the line '𝑛2' of the 'rewrite' block of λ function 'L_hold' is none of its keys: of, rules"
        )
      ,
        ( "a 'rewrite' line naming its meta alone, as a 'stay' line does"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  rewrite:\n    𝑛2: 𝑛1\n  𝑛: 𝑛2\n"
        , "rewrite.𝑛2: parsing KeyMap failed, expected Object, but encountered String"
        )
      ,
        ( "a rule of 'rewrite' minting a fresh symbol"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  rewrite:\n    𝑛2:\n      of: 𝑛1\n      rules:\n        - name: minting\n          pattern: Φ.true\n          result: ⟦ λ ⤍ 𝜎 ⟧\n  𝑛: 𝑛2\n"
        , "anonymous meta '!S' cannot be referenced in 'result' of rule 'minting'"
        )
      ,
        ( "a rule of 'rewrite' writing a symbol nobody minted"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  rewrite:\n    𝑛2:\n      of: 𝑛1\n      rules:\n        - name: naming\n          pattern: Φ.true\n          result: ⟦ λ ⤍ 𝜎4 ⟧\n  𝑛: 𝑛2\n"
        , "The rule 'naming' of the 'rewrite' block of λ function 'L_hold' writes the symbol '𝜎4' into its result, while only a firing mints a symbol"
        )
      ,
        ( "a rule of 'rewrite' reading a meta it never binds"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  rewrite:\n    𝑛2:\n      of: 𝑛1\n      rules:\n        - name: unbound\n          pattern: ⟦ φ ↦ 𝑒1 ⟧\n          result: ⟦ φ ↦ 𝑒2 ⟧\n  𝑛: 𝑛2\n"
        , "The rule 'unbound' reads the meta 'e2' it never binds"
        )
      ,
        ( "a rule of 'rewrite' calling sum without arguments"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  rewrite:\n    𝑛2:\n      of: 𝑛1\n      rules:\n        - name: empty\n          pattern: Φ.true\n          result: 𝑒2\n          where: [{meta: 𝑒2, function: sum}]\n  𝑛: 𝑛2\n"
        , "Function 'sum' in rule 'empty' takes at least 1 expression or bytes"
        )
      ,
        ( "a rule of 'rewrite' with no result"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  rewrite:\n    𝑛2:\n      of: 𝑛1\n      rules:\n        - name: empty\n          pattern: Φ.true\n  𝑛: 𝑛2\n"
        , "key \"result\" not found"
        )
      ]
    castErrors =
      [
        ( "a 'cast' block holding one line"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  cast:\n    𝑛2: 𝑛1\n  𝑛: 𝑛2\n"
        , "The 'cast' block of λ function 'L_hold' holds 1 line, while it casts one pair and takes exactly two"
        )
      ,
        ( "a 'cast' block holding three lines"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n    𝑛2: $.b\n    𝑛3: $.c\n  cast:\n    𝑛4: 𝑛1\n    𝑛5: 𝑛2\n    𝑛6: 𝑛3\n  𝑛: 𝑛4\n"
        , "The 'cast' block of λ function 'L_hold' holds 3 lines, while it casts one pair and takes exactly two"
        )
      ,
        ( "a 'cast' line reading a term instead of a meta"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  cast:\n    𝑛2: 𝑛1\n    𝑛3: $.b\n  𝑛: 𝑛2\n"
        , "is not an expression meta"
        )
      ,
        ( "a 'cast' line reading a meta the entry never bound"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  cast:\n    𝑛2: 𝑛1\n    𝑛3: 𝑛7\n  𝑛: 𝑛2\n"
        , "The operand '𝑛7' of λ function 'L_hold' names no meta bound by 'morph' or by any line"
        )
      ,
        ( "a meta bound by 'stay' and again by the second line of 'cast'"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n    𝑛2: $.b\n  stay:\n    𝑛4: 𝑛1\n  cast:\n    𝑛3: 𝑛1\n    𝑛4: 𝑛2\n  𝑛: 𝑛3\n"
        , "The meta '𝑛4' of λ function 'L_hold' is bound by more than one line"
        )
      ,
        ( "a 'cast' block reading, through another line, a meta it binds"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  evaluate:\n    𝑛2: 𝑛4\n  cast:\n    𝑛3: 𝑛1\n    𝑛4: 𝑛2\n  𝑛: 𝑛3\n"
        , "The line binding '𝑛2' of λ function 'L_hold' reads the meta it binds"
        )
      ,
        ( "a meta bound by 'morph' and again by 'stay'"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  stay:\n    𝑛1: 𝑛1\n  𝑛: 𝑛1\n"
        , "The meta '𝑛1' of λ function 'L_hold' is bound by more than one line"
        )
      ,
        ( "a meta bound by 'morph' and again by 'defer'"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  defer:\n    𝑛1: 𝑛1\n  𝑛: 𝑛1\n"
        , "The meta '𝑛1' of λ function 'L_hold' is bound by more than one line"
        )
      ]
    joinErrors =
      [
        ( "an entry with both an '𝑛' key and a 'join' block"
        , joint <> "  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
        , "The entry of λ function 'L_fork' has both an '𝑛' key and a 'join' block, while a join answers the term it joins"
        )
      ,
        ( "a 'join' block joining on an expression meta"
        , "- λ: L_fork\n  join:\n    on: 𝑛1\n    left: $.a\n    right: $.b\n"
        , "The 'on' of the 'join' block of λ function 'L_fork' is '𝑛1', while it must name a bytes meta of 'dataize' reading a path from '$', such as '𝛿1', or be a path from '$', such as '$.on'"
        )
      ,
        ( "a 'join' block joining on a bytes meta 'dataize' never bound"
        , "- λ: L_fork\n  dataize:\n    𝛿1: $.c\n  join:\n    on: 𝛿2\n    left: $.a\n    right: $.b\n"
        , "The 'on' of the 'join' block of λ function 'L_fork' is '𝛿2', while it must name a bytes meta of 'dataize'"
        )
      ,
        ( "a 'join' block joining on a bytes meta a 'dataize' line binds"
        , "- λ: L_fork\n  dataize:\n    𝛿1: $.c\n    𝛿2: 𝑛1\n  morph:\n    𝑛1: $.d\n  join:\n    on: 𝛿2\n    left: $.a\n    right: $.b\n"
        , "The 'on' of the 'join' block of λ function 'L_fork' is '𝛿2', while it must name a bytes meta of 'dataize' reading a path from '$'"
        )
      ,
        ( "a 'join' block joining on a path off 'Φ'"
        , "- λ: L_fork\n  join:\n    on: Φ.c\n    left: $.a\n    right: $.b\n"
        , "The 'on' of the 'join' block of λ function 'L_fork' is 'Φ.c'"
        )
      ,
        ( "a 'join' block joining on an application"
        , "- λ: L_fork\n  join:\n    on: $.c(x ↦ $.d)\n    left: $.a\n    right: $.b\n"
        , "The 'on' of the 'join' block of λ function 'L_fork' is '$.c(x ↦ $.d)'"
        )
      ,
        ( "a 'join' block with no 'on' key"
        , "- λ: L_fork\n  dataize:\n    𝛿1: $.c\n  join:\n    left: $.a\n    right: $.b\n"
        , "The 'join' block of λ function 'L_fork' has no 'on' key"
        )
      ,
        ( "a 'join' block with no 'left' key"
        , "- λ: L_fork\n  dataize:\n    𝛿1: $.c\n  join:\n    on: 𝛿1\n    right: $.b\n"
        , "The 'join' block of λ function 'L_fork' has no 'left' key"
        )
      ,
        ( "a 'join' block with no 'right' key"
        , "- λ: L_fork\n  dataize:\n    𝛿1: $.c\n  join:\n    on: 𝛿1\n    left: $.a\n"
        , "The 'join' block of λ function 'L_fork' has no 'right' key"
        )
      ,
        ( "a 'join' block with a key it does not read"
        , joint <> "    middle: $.m\n"
        , "The key 'middle' of the 'join' block of λ function 'L_fork' is none of its keys: on, left, right, otherwise"
        )
      ]
    fallbackErrors =
      [
        ( "a 'join' block whose 'otherwise' is no λ name"
        , joint <> "    otherwise: l_join\n"
        , "The 'otherwise' of the 'join' block of λ function 'L_fork' is 'l_join', while it must name a λ function, such as 'L_join'"
        )
      ,
        ( "a 'join' block whose 'otherwise' names a symbol"
        , joint <> "    otherwise: 𝜎3\n"
        , "The 'otherwise' of the 'join' block of λ function 'L_fork' is '𝜎3', while it must name a λ function, such as 'L_join'"
        )
      ,
        ( "an 'otherwise' naming a part by a name with no 🌵"
        , joint <> "    otherwise:\n      λ: L_join\n      on: c\n"
        , "The 'on' of the 'otherwise' of the 'join' block of λ function 'L_fork' is 'c', while it must name an attribute ending with '🌵', such as 'on🌵'"
        )
      ,
        ( "an 'otherwise' naming a part by what is no attribute"
        , joint <> "    otherwise:\n      λ: L_join\n      left: a🌵.b🌵\n"
        , "The 'left' of the 'otherwise' of the 'join' block of λ function 'L_fork' is 'a🌵.b🌵', while it must name an attribute ending with '🌵'"
        )
      ,
        ( "an 'otherwise' giving one name to two parts"
        , joint <> "    otherwise:\n      λ: L_join\n      left: on🌵\n"
        , "The 'otherwise' of the 'join' block of λ function 'L_fork' gives one name to two of 'on', 'left' and 'right'"
        )
      ,
        ( "an 'otherwise' with no 'λ' key"
        , joint <> "    otherwise:\n      on: c🌵\n"
        , "The 'otherwise' of the 'join' block of λ function 'L_fork' has no 'λ' key"
        )
      ,
        ( "an 'otherwise' with a key it does not read"
        , joint <> "    otherwise:\n      λ: L_join\n      middle: m🌵\n"
        , "The key 'middle' of the 'otherwise' of the 'join' block of λ function 'L_fork' is none of its keys: λ, on, left, right"
        )
      ,
        ( "an 'otherwise' whose 'λ' is no λ name"
        , joint <> "    otherwise:\n      λ: l_join\n"
        , "The 'otherwise' of the 'join' block of λ function 'L_fork' is 'l_join', while it must name a λ function"
        )
      ,
        ( "an 'otherwise' which is a list"
        , joint <> "    otherwise: [L_join]\n"
        , "The 'otherwise' of the 'join' block of λ function 'L_fork' is neither a λ name nor a mapping with the keys λ, on, left, right"
        )
      ]
    sideErrors =
      [
        ( "a 'join' block which is no mapping"
        , "- λ: L_fork\n  dataize:\n    𝛿1: $.c\n  join: [𝛿1, $.a, $.b]\n"
        , "join: parsing"
        )
      ,
        ( "a side of a 'join' block naming a meta nothing binds"
        , "- λ: L_fork\n  dataize:\n    𝛿1: $.c\n  join:\n    on: 𝛿1\n    left: 𝑛1\n    right: $.b\n"
        , "The side 'left' of the 'join' block of λ function 'L_fork' reads the meta 'n1' that none of 'morph', 'undress', 'evaluate', 'stay', 'rewrite', 'symbolize', 'cast' and 'defer' binds"
        )
      ,
        ( "a side of a 'join' block reading a meta inside a term"
        , "- λ: L_fork\n  dataize:\n    𝛿1: $.c\n  morph:\n    𝑛1: $.a\n  join:\n    on: 𝛿1\n    left: 𝑛1.x\n    right: $.b\n"
        , "The side 'left' of the 'join' block of λ function 'L_fork' reads the meta 'n1' inside a term, while a side is a path from '$' or a meta alone"
        )
      ,
        ( "a side of a 'join' block which is no term of the calculus"
        , "- λ: L_fork\n  dataize:\n    𝛿1: $.c\n  join:\n    on: 𝛿1\n    left: ⟦ λ ⤍\n    right: $.b\n"
        , "cannot be read"
        )
      ]
    schemaErrors =
      [
        ( "a 'fork' block, which is gone"
        , "- λ: L_fork\n  dataize:\n    𝛿1: $.c\n  fork:\n    on: 𝛿1\n    left: $.a\n    right: $.b\n"
        , "The key 'fork' of λ function 'L_fork' is none of the keys an entry reads"
        )
      ,
        ( "an 'unfold' block, which is gone"
        , "- λ: L_fork\n  morph:\n    𝑛1: $.a\n  unfold:\n    𝑛2: 𝑛1\n  𝑛: 𝑛2\n"
        , "The key 'unfold' of λ function 'L_fork' is none of the keys an entry reads"
        )
      ,
        ( "an 'unbox' block, which is gone"
        , "- λ: L_fork\n  morph:\n    𝑛1: $.a\n  unbox:\n    𝑛2: 𝑛1\n  𝑛: 𝑛2\n"
        , "The key 'unbox' of λ function 'L_fork' is none of the keys an entry reads"
        )
      ,
        ( "an 'upcast' block, which is gone"
        , "- λ: L_fork\n  morph:\n    𝑛1: $.a\n    𝑛2: $.b\n  upcast:\n    𝑛3: 𝑛1\n    𝑛4: 𝑛2\n  𝑛: 𝑛3\n"
        , "The key 'upcast' of λ function 'L_fork' is none of the keys an entry reads"
        )
      ,
        ( "a terminator another entry answers"
        , "- λ: L_fork\n  morph:\n    𝑛1: $.a\n  terminators: [L_throw]\n  𝑛: 𝑛1\n- λ: L_th.*\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
        , "the terminator 'L_throw' of the key 'L_fork' is answered by the key 'L_th.*'"
        )
      ,
        ( "a terminator its own entry answers"
        , "- λ: L_.*\n  morph:\n    𝑛1: $.a\n  terminators: [L_throw]\n  𝑛: 𝑛1\n"
        , "the terminator 'L_throw' of the key 'L_.*' is answered by the key 'L_.*'"
        )
      ,
        ( "a 'terminators' key holding no list"
        , "- λ: L_fork\n  morph:\n    𝑛1: $.a\n  terminators: L_throw\n  𝑛: 𝑛1\n"
        , "terminators"
        )
      ,
        ( "a 'site' reading a path of two attributes"
        , "- λ: L_fork\n  site: $.a.b\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
        , "The 'site' of λ function 'L_fork' is '$.a.b', while it must be a path of one attribute from '$', such as '$.site🌵'"
        )
      ,
        ( "a 'site' naming a meta"
        , "- λ: L_fork\n  site: 𝑛1\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
        , "The 'site' of λ function 'L_fork' is '𝑛1', while it must be a path of one attribute from '$'"
        )
      ,
        ( "a 'site' reading the ρ"
        , "- λ: L_fork\n  site: $.ρ\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
        , "The 'site' of λ function 'L_fork' is '$.ρ', while it must be a path of one attribute from '$'"
        )
      ,
        ( "a 'lenient' key, which is gone"
        , "- λ: L_fork\n  morph:\n    𝑛1: $.a\n  lenient: []\n  𝑛: 𝑛1\n"
        , "The key 'lenient' of λ function 'L_fork' is none of the keys an entry reads"
        )
      ,
        ( "a list of symbolic aliases instead of one name"
        , "- λ: L_one\n  alias: [EQ]\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
        , "alias: parsing"
        )
      ,
        ( "a misspelled 'dataize' block"
        , "- λ: L_pair\n  datize:\n    𝛿1: $.ρ\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
        , "The key 'datize' of λ function 'L_pair' is none of the keys an entry reads"
        )
      ,
        ( "a 'defer' key saying a flag instead of holding lines"
        , "- λ: L_hold\n  morph:\n    𝑛1: $.a\n  defer: true\n  𝑛: 𝑛1\n"
        , "defer: parsing"
        )
      ]

retainedTerms :: Spec
retainedTerms =
  describe "stayed" $ do
    it "drops the ρ a dispatch is applied to" $ do
      term <- parseExpressionThrows "Φ.bytes( ρ ↦ ⟦ x ↦ ∅ ⟧ )"
      kept <- parseExpressionThrows "Φ.bytes"
      stayed term `shouldBe` kept

    it "drops the ρ a dispatch is applied to after an argument binding no ρ" $ do
      term <- parseExpressionThrows "Φ.bytes( φ ↦ ⟦ λ ⤍ 𝜎1 ⟧ )( ρ ↦ ⟦ x ↦ ∅ ⟧ )"
      kept <- parseExpressionThrows "Φ.bytes( φ ↦ ⟦ λ ⤍ 𝜎1 ⟧ )"
      stayed term `shouldBe` kept

    it "drops every ρ a chain of applications gives a dispatch" $ do
      term <- parseExpressionThrows "ξ.f( ρ ↦ ⟦ a ↦ ∅ ⟧ )( uz ↦ ⟦⟧ )( ρ ↦ ⟦ b ↦ ∅ ⟧ )"
      kept <- parseExpressionThrows "ξ.f( uz ↦ ⟦⟧ )"
      stayed term `shouldBe` kept

    it "keeps the ρ a formation is applied to" $ do
      term <- parseExpressionThrows "⟦ ρ ↦ ∅, t ↦ ∅ ⟧( t ↦ ⟦⟧ )( ρ ↦ ⟦ x ↦ ∅ ⟧ )"
      kept <- parseExpressionThrows "⟦ ρ ↦ ∅, t ↦ ∅ ⟧( t ↦ ⟦⟧ )( ρ ↦ ⟦ x ↦ ∅ ⟧ )"
      stayed term `shouldBe` kept

    it "drops a ρ standing deep inside the argument of an application" $ do
      term <- parseExpressionThrows "Φ.number( φ ↦ Φ.bytes( φ ↦ ⟦ λ ⤍ 𝜎1 ⟧ )( ρ ↦ ⟦ x ↦ ∅ ⟧ ) )"
      kept <- parseExpressionThrows "Φ.number( φ ↦ Φ.bytes( φ ↦ ⟦ λ ⤍ 𝜎1 ⟧ ) )"
      stayed term `shouldBe` kept

    it "drops a ρ standing in a method of a formation and not only in its φ" $ do
      term <- parseExpressionThrows "⟦ φ ↦ ⟦⟧, m ↦ ⟦ φ ↦ Φ.f( ρ ↦ ⟦ x ↦ ∅ ⟧ ) ⟧ ⟧"
      kept <- parseExpressionThrows "⟦ φ ↦ ⟦⟧, m ↦ ⟦ φ ↦ Φ.f ⟧ ⟧"
      stayed term `shouldBe` kept

    it "drops a ρ standing inside a ρ the term keeps" $ do
      term <- parseExpressionThrows "⟦ x ↦ ∅ ⟧( ρ ↦ Φ.f( ρ ↦ ⟦ y ↦ ∅ ⟧ ) )"
      kept <- parseExpressionThrows "⟦ x ↦ ∅ ⟧( ρ ↦ Φ.f )"
      stayed term `shouldBe` kept

    it "keeps a term carrying no ρ at all" $ do
      term <- parseExpressionThrows "Φ.number( φ ↦ Φ.bytes( φ ↦ ⟦ λ ⤍ 𝜎2 ⟧ ) )"
      kept <- parseExpressionThrows "Φ.number( φ ↦ Φ.bytes( φ ↦ ⟦ λ ⤍ 𝜎2 ⟧ ) )"
      stayed term `shouldBe` kept

    it "keeps the bindings beside the one it changed" $ do
      term <- parseExpressionThrows "⟦ ja ↦ ξ.w, ne ↦ Φ.bytes( ρ ↦ ⟦ x ↦ ∅ ⟧ ), ob ↦ Φ.k( z ↦ ξ.w ) ⟧.ne"
      kept <- parseExpressionThrows "⟦ ja ↦ ξ.w, ne ↦ Φ.bytes, ob ↦ Φ.k( z ↦ ξ.w ) ⟧.ne"
      stayed term `shouldBe` kept

    it "drops the ρ in a term holding the level below it twice without walking it as a tree" $ do
      let doubled :: Expression -> Expression
          doubled inner = ExFormation [BiTau (AtLabel "ka") inner, BiTau (AtLabel "vo") inner]
          deep :: Expression
          deep =
            iterate
              doubled
              (ExApplication (ExDispatch ExRoot (AtLabel "ru")) (ArTau AtRho (ExFormation [BiVoid (AtLabel "e")])))
              !! 60
          kept :: Expression
          kept = iterate doubled (ExDispatch ExRoot (AtLabel "ru")) !! 60
      timeout 10000000 (evaluate (stayed deep == kept)) `shouldReturn` Just True

castTerms :: Spec
castTerms =
  describe "cast" $ do
    it "casts a bare symbol into a copy of a decorator whose φ is a bare symbol" $ do
      bare <- parseExpressionThrows "⟦ λ ⤍ 𝜎5 ⟧"
      shape <- parseExpressionThrows "⟦ φ ↦ ⟦ λ ⤍ 𝜎8 ⟧, wj ↦ Φ.hu ⟧"
      made <- parseExpressionThrows "⟦ φ ↦ ⟦ λ ⤍ 𝜎5 ⟧, wj ↦ Φ.hu ⟧"
      cast bare shape `shouldBe` Just made

    it "casts a bare symbol into a copy of a decorator holding an object beside its φ" $ do
      bare <- parseExpressionThrows "⟦ λ ⤍ 𝜎13 ⟧"
      shape <- parseExpressionThrows "⟦ kz ↦ ⟦⟧, φ ↦ ⟦ λ ⤍ 𝜎2 ⟧ ⟧"
      made <- parseExpressionThrows "⟦ kz ↦ ⟦⟧, φ ↦ ⟦ λ ⤍ 𝜎13 ⟧ ⟧"
      cast bare shape `shouldBe` Just made

    it "casts a bare symbol down every decorator of the φ chain" $ do
      bare <- parseExpressionThrows "⟦ λ ⤍ 𝜎2 ⟧"
      shape <- parseExpressionThrows "⟦ φ ↦ ⟦ φ ↦ ⟦ λ ⤍ 𝜎9 ⟧, if ↦ ξ.ty ⟧, and ↦ ∅ ⟧"
      made <- parseExpressionThrows "⟦ φ ↦ ⟦ φ ↦ ⟦ λ ⤍ 𝜎2 ⟧, if ↦ ξ.ty ⟧, and ↦ ∅ ⟧"
      cast bare shape `shouldBe` Just made

    forM_
      [
        ( "a decorator whose φ is a fork" :: String
        , "⟦ kq ↦ ⟦⟧, φ ↦ ⟦ λ ⤍ L_fork, on🌵 ↦ ⟦ λ ⤍ 𝜎4 ⟧, left🌵 ↦ ⟦ φ ↦ ⟦ λ ⤍ 𝜎5 ⟧ ⟧, right🌵 ↦ ⟦ φ ↦ ⟦ λ ⤍ 𝜎6 ⟧ ⟧ ⟧ ⟧"
        , "⟦ kq ↦ ⟦⟧, φ ↦ ⟦ λ ⤍ 𝜎3 ⟧ ⟧"
        )
      ,
        ( "a decorator two steps down to a fork"
        , "⟦ φ ↦ ⟦ φ ↦ ⟦ λ ⤍ L_fork, on🌵 ↦ ⟦ λ ⤍ 𝜎4 ⟧ ⟧, if ↦ ξ.ty ⟧, and ↦ ∅ ⟧"
        , "⟦ φ ↦ ⟦ φ ↦ ⟦ λ ⤍ 𝜎3 ⟧, if ↦ ξ.ty ⟧, and ↦ ∅ ⟧"
        )
      , ("a decorator whose φ chain ends in no symbol", "⟦ φ ↦ Φ.kq ⟧", "⟦ φ ↦ ⟦ λ ⤍ 𝜎3 ⟧ ⟧")
      , ("a decorator whose φ chain ends in a datum", "⟦ φ ↦ ⟦ Δ ⤍ 1F- ⟧ ⟧", "⟦ φ ↦ ⟦ λ ⤍ 𝜎3 ⟧ ⟧")
      ,
        ( "a decorator whose φ chain ends in a symbol beside other bindings"
        , "⟦ φ ↦ ⟦ λ ⤍ 𝜎6, zv ↦ ∅ ⟧ ⟧"
        , "⟦ φ ↦ ⟦ λ ⤍ 𝜎3 ⟧ ⟧"
        )
      ,
        ( "a decorator holding a symbol off its φ chain"
        , "⟦ φ ↦ ⟦ λ ⤍ 𝜎6 ⟧, zv ↦ ⟦ λ ⤍ 𝜎7 ⟧ ⟧"
        , "⟦ φ ↦ ⟦ λ ⤍ 𝜎3 ⟧, zv ↦ ⟦ λ ⤍ 𝜎7 ⟧ ⟧"
        )
      ,
        ( "a decorator holding the symbol of its φ chain once more off it"
        , "⟦ φ ↦ ⟦ λ ⤍ 𝜎6 ⟧, zv ↦ ⟦ λ ⤍ 𝜎6 ⟧ ⟧"
        , "⟦ φ ↦ ⟦ λ ⤍ 𝜎3 ⟧, zv ↦ ⟦ λ ⤍ 𝜎6 ⟧ ⟧"
        )
      ,
        ( "a decorator whose φ chain runs through an application"
        , "⟦ φ ↦ Φ.kq( φ ↦ ⟦ λ ⤍ 𝜎6 ⟧ ) ⟧"
        , "⟦ φ ↦ ⟦ λ ⤍ 𝜎3 ⟧ ⟧"
        )
      ]
      ( \(desc, into, expected) ->
          it ("casts a bare symbol into a copy of " ++ desc) $ do
            bare <- parseExpressionThrows "⟦ λ ⤍ 𝜎3 ⟧"
            shape <- parseExpressionThrows into
            made <- parseExpressionThrows expected
            cast bare shape `shouldBe` Just made
      )

    forM_
      [ ("another bare symbol" :: String, "⟦ λ ⤍ 𝜎3 ⟧", "⟦ λ ⤍ 𝜎4 ⟧")
      ,
        ( "a formation binding no φ"
        , "⟦ λ ⤍ 𝜎3 ⟧"
        , "⟦ λ ⤍ L_fork, on🌵 ↦ ⟦ λ ⤍ 𝜎4 ⟧, left🌵 ↦ ⟦ φ ↦ ⟦ λ ⤍ 𝜎5 ⟧ ⟧ ⟧"
        )
      , ("a term that is no formation", "⟦ λ ⤍ 𝜎3 ⟧", "Φ.kq( φ ↦ ⟦ λ ⤍ 𝜎6 ⟧ )")
      , ("a term whose φ is void", "⟦ λ ⤍ 𝜎3 ⟧", "⟦ φ ↦ ∅, zv ↦ ⟦ λ ⤍ 𝜎6 ⟧ ⟧")
      , ("a decorator from a term that is no bare symbol", "⟦ φ ↦ ⟦ λ ⤍ 𝜎3 ⟧ ⟧", "⟦ φ ↦ ⟦ λ ⤍ 𝜎6 ⟧ ⟧")
      ]
      ( \(desc, from, into) ->
          it ("casts nothing into " ++ desc) $ do
            bare <- parseExpressionThrows from
            shape <- parseExpressionThrows into
            cast bare shape `shouldBe` Nothing
      )

lambdaOperations :: Spec
lambdaOperations = do
  describe "rewritten" $ do
    rewriteTraversal
    rewriteTraces

  describe "rebuilt" $ do
    let whereby :: Y.Extra
        whereby =
          Y.Extra
            (Y.ArgExpression (ExMeta "e2"))
            "contextualize"
            [Y.ArgExpression ExXi, Y.ArgExpression (ExFormation [BiMeta "B1"])]
        built :: String -> [Y.Extra] -> IO (Maybe [Expression])
        built shape extras = do
          term <- parseExpressionThrows "⟦ ux ↦ ∅, ke ↦ Φ ⟧"
          rule <-
            ( \from to ->
                Y.Rule "kq" Nothing Nothing from to Nothing (if null extras then Nothing else Just extras) Nothing
            )
              <$> parseExpressionThrows "⟦ ke ↦ Φ, 𝐵1 ⟧"
              <*> parseExpressionThrows shape
          (_, trace) <- rewritten (RuleContext buildTerm Nothing normal False) [rule] term
          mapM rebuilt trace
    it "finds the object a rule built with other attributes than it took apart" $ do
      made <- parseExpressionThrows "⟦ ux ↦ ∅ ⟧"
      built "⟦ 𝐵1 ⟧" [] >>= (`shouldBe` Just [made])
    it "finds the object a rule built in its where part" $ do
      made <- parseExpressionThrows "⟦ ux ↦ ∅ ⟧"
      built "𝑒2" [whereby] >>= (`shouldBe` Just [made])
    it "finds nothing where a rule kept all attributes" $
      built "⟦ 𝐵1, ke ↦ ⟦⟧ ⟧" [] >>= (`shouldBe` Just [])

  describe "retraced" $ do
    shadowMovement
    conditionalShadows
    copyShadows

  describe "symbolized" $ do
    datumSymbols
    constantMethods

  describe "emptyLambdas" $
    it "cannot read a λ function without the file naming one" $
      answering emptyLambdas "L_number_plus" `shouldBe` Nothing
  where
    rewriteTraversal = do
      it "rewrites the term a rule matches as a whole" $ do
        made <- rewrote [("Φ.true", "Φ.bool( if ↦ ⟦ Δ ⤍ 01- ⟧ )")] "Φ.true"
        expected <- parseExpressionThrows "Φ.bool( if ↦ ⟦ Δ ⤍ 01- ⟧ )"
        made `shouldBe` expected

      it "rewrites a term a rule matches inside the argument of an application" $ do
        made <- rewrote [("Φ.true", "Φ.bool( if ↦ ⟦ Δ ⤍ 01- ⟧ )")] "Φ.jq( ho ↦ Φ.true )"
        expected <- parseExpressionThrows "Φ.jq( ho ↦ Φ.bool( if ↦ ⟦ Δ ⤍ 01- ⟧ ) )"
        made `shouldBe` expected

      it "rewrites every place a rule matches inside a formation" $ do
        made <- rewrote [("Φ.true", "Φ.vw")] "⟦ kq ↦ Φ.true, φ ↦ ⟦ zt ↦ Φ.true ⟧ ⟧"
        expected <- parseExpressionThrows "⟦ kq ↦ Φ.vw, φ ↦ ⟦ zt ↦ Φ.vw ⟧ ⟧"
        made `shouldBe` expected

      it "binds the metas of the pattern in the result" $ do
        made <- rewrote [("Φ.flag( on ↦ 𝑒1 )", "Φ.bool( if ↦ 𝑒1 )")] "Φ.flag( on ↦ ⟦ λ ⤍ 𝜎6 ⟧ )"
        expected <- parseExpressionThrows "Φ.bool( if ↦ ⟦ λ ⤍ 𝜎6 ⟧ )"
        made `shouldBe` expected

      it "takes the first rule matching a term" $ do
        made <- rewrote [("Φ.true", "Φ.yq"), ("Φ.𝜏1", "Φ.nx")] "Φ.true"
        expected <- parseExpressionThrows "Φ.yq"
        made `shouldBe` expected

      it "tries a later rule where an earlier one does not match" $ do
        made <- rewrote [("Φ.false", "Φ.yq"), ("Φ.true", "Φ.nx")] "Φ.true"
        expected <- parseExpressionThrows "Φ.nx"
        made `shouldBe` expected

      it "rewrites the outermost term a rule matches and nothing inside what it made" $ do
        made <- rewrote [("⟦ φ ↦ 𝑒1 ⟧", "𝑒1")] "⟦ φ ↦ ⟦ φ ↦ ξ.ρ.kq ⟧ ⟧"
        expected <- parseExpressionThrows "⟦ φ ↦ ξ.ρ.kq ⟧"
        made `shouldBe` expected

      it "leaves what a rule made as it is, not normalized" $ do
        made <- rewrote [("Φ.true", "⟦ hv ↦ ⟦⟧ ⟧.hv")] "Φ.true"
        expected <- parseExpressionThrows "⟦ hv ↦ ⟦⟧ ⟧.hv"
        made `shouldBe` expected

      it "keeps a term no rule matches" $ do
        term <- parseExpressionThrows "Φ.false( ev ↦ ⟦ Δ ⤍ 2E- ⟧ )"
        made <- rewrote [("Φ.true", "Φ.vw")] "Φ.false( ev ↦ ⟦ Δ ⤍ 2E- ⟧ )"
        made `shouldBe` term

      it "hands back the very term no rule matches, so a shared term stays shared" $ do
        term <-
          evaluate
            ( iterate
                (\half -> ExFormation [BiTau (AtLabel "lo") half, BiTau (AtLabel "hi") half])
                (ExFormation [])
                !! 9
            )
        rule <-
          (\from to -> Y.Rule "kq" Nothing Nothing from to Nothing Nothing Nothing)
            <$> parseExpressionThrows "Φ.true"
            <*> parseExpressionThrows "Φ.vw"
        made <- rewritten (RuleContext buildTerm Nothing normal False) [rule] term >>= evaluate . fst
        (==) <$> (makeStableName $! made) <*> (makeStableName $! term) `shouldReturn` True

      it "walks a term holding the level below it twice, no rule matching, without walking it as a tree" $ do
        term <-
          evaluate
            ( iterate
                (\half -> ExFormation [BiTau (AtLabel "wo") half, BiTau (AtLabel "ty") half])
                (ExDispatch ExRoot (AtLabel "uz"))
                !! 60
            )
        rule <-
          (\from to -> Y.Rule "kq" Nothing Nothing from to Nothing Nothing Nothing)
            <$> parseExpressionThrows "⟦ Δ ⤍ 02- ⟧"
            <*> parseExpressionThrows "⟦ Δ ⤍ 03- ⟧"
        timeout
          10000000
          (rewritten (RuleContext buildTerm Nothing normal False) [rule] term >>= evaluate . (== term) . fst)
          `shouldReturn` Just True
    rewriteTraces = do
      it "rewrites a term holding the level below it twice once per distinct part" $ do
        let doubled :: Expression -> Expression
            doubled half =
              ExApplication
                (ExDispatch ExRoot (AtLabel "ge"))
                (ArTau (AtLabel "ma") (ExFormation [BiTau (AtLabel "ap") half, BiTau (AtLabel "si") half]))
        term <- evaluate (iterate doubled (ExDispatch ExRoot (AtLabel "true")) !! 60)
        rule <-
          (\from to -> Y.Rule "kq" Nothing Nothing from to Nothing Nothing Nothing)
            <$> parseExpressionThrows "Φ.true"
            <*> parseExpressionThrows "Φ.vw"
        timeout
          10000000
          ( rewritten (RuleContext buildTerm Nothing normal False) [rule] term
              >>= evaluate . (== iterate doubled (ExDispatch ExRoot (AtLabel "vw")) !! 60) . fst
          )
          `shouldReturn` Just True

      it "reports no trace where no rule matches" $ do
        term <- parseExpressionThrows "⟦ ux ↦ ⊥, ke ↦ ⊥ ⟧"
        rule <-
          (\from to -> Y.Rule "kq" Nothing Nothing from to Nothing Nothing Nothing)
            <$> parseExpressionThrows "⟦ zz ↦ 𝑒1, 𝐵1 ⟧"
            <*> parseExpressionThrows "⟦ zz ↦ 𝑒1, 𝐵1 ⟧"
        (made, trace) <- rewritten (RuleContext buildTerm Nothing normal False) [rule] term
        (made == term, isNothing trace) `shouldBe` (True, True)

      it "reports a trace where a rule builds a term equal to the one it matched" $ do
        term <- parseExpressionThrows "⟦ ux ↦ ⊥, ke ↦ ⊥ ⟧"
        rule <-
          (\from to -> Y.Rule "kq" Nothing Nothing from to Nothing Nothing Nothing)
            <$> parseExpressionThrows "⟦ ux ↦ 𝑒1, ke ↦ 𝑒2, 𝐵1 ⟧"
            <*> parseExpressionThrows "⟦ ux ↦ 𝑒2, ke ↦ 𝑒1, 𝐵1 ⟧"
        (_, trace) <- rewritten (RuleContext buildTerm Nothing normal False) [rule] term
        isJust trace `shouldBe` True
    shadowMovement = do
      it "moves the names of the shadow with the bottoms a blind rule swapped" $ do
        term <- parseExpressionThrows "⟦ ux ↦ ⊥, ke ↦ ⊥ ⟧"
        rule <-
          (\from to -> Y.Rule "kq" Nothing Nothing from to Nothing Nothing Nothing)
            <$> parseExpressionThrows "⟦ ux ↦ 𝑒1, ke ↦ 𝑒2, 𝐵1 ⟧"
            <*> parseExpressionThrows "⟦ ux ↦ 𝑒2, ke ↦ 𝑒1, 𝐵1 ⟧"
        (_, trace) <- rewritten (RuleContext buildTerm Nothing normal False) [rule] term
        shadow <-
          mapM
            ( \found ->
                retraced
                  (RuleContext buildTerm Nothing normal False)
                  bottomed
                  found
                  term
                  (ExFormation [BiTau (AtLabel "ux") (ExMeta "n·⊥3"), BiTau (AtLabel "ke") (ExMeta "n·⊥7")])
            )
            trace
        shadow
          `shouldBe` Just (ExFormation [BiTau (AtLabel "ux") (ExMeta "n·⊥7"), BiTau (AtLabel "ke") (ExMeta "n·⊥3")])

      it "leaves bare the bottoms a rule with a condition swapped" $ do
        term <- parseExpressionThrows "⟦ ux ↦ ⊥, ke ↦ ⊥ ⟧"
        rule <-
          ( \from to -> Y.Rule "kq" Nothing Nothing from to (Just (Y.Not (Y.IsFormation (ExMeta "𝑒1")))) Nothing Nothing
          )
            <$> parseExpressionThrows "⟦ ux ↦ 𝑒1, ke ↦ 𝑒2, 𝐵1 ⟧"
            <*> parseExpressionThrows "⟦ ux ↦ 𝑒2, ke ↦ 𝑒1, 𝐵1 ⟧"
        (_, trace) <- rewritten (RuleContext buildTerm Nothing normal False) [rule] term
        shadow <-
          mapM
            ( \found ->
                retraced
                  (RuleContext buildTerm Nothing normal False)
                  bottomed
                  found
                  term
                  (ExFormation [BiTau (AtLabel "ux") (ExMeta "n·⊥3"), BiTau (AtLabel "ke") (ExMeta "n·⊥7")])
            )
            trace
        shadow `shouldBe` Just term

      it "keeps the shadow of a part beside the one a rule with a condition rewrote" $ do
        term <- parseExpressionThrows "⟦ ux ↦ Φ.ge( ap ↦ ⊥ ), ke ↦ ⟦ Δ ⤍ 01- ⟧ ⟧"
        rule <-
          (\from to -> Y.Rule "kq" Nothing Nothing from to (Just (Y.Absolute from)) Nothing Nothing)
            <$> parseExpressionThrows "⟦ Δ ⤍ 01- ⟧"
            <*> parseExpressionThrows "⟦ Δ ⤍ 02- ⟧"
        (_, trace) <- rewritten (RuleContext buildTerm Nothing normal False) [rule] term
        shadow <-
          mapM
            ( \found ->
                retraced
                  (RuleContext buildTerm Nothing normal False)
                  bottomed
                  found
                  term
                  ( ExFormation
                      [ BiTau
                          (AtLabel "ux")
                          (ExApplication (ExDispatch ExRoot (AtLabel "ge")) (ArTau (AtLabel "ap") (ExMeta "n·⊥5")))
                      , BiTau (AtLabel "ke") (ExFormation [BiDelta (BtOne "01")])
                      ]
                  )
            )
            trace
        shadow
          `shouldBe` Just
            ( ExFormation
                [ BiTau
                    (AtLabel "ux")
                    (ExApplication (ExDispatch ExRoot (AtLabel "ge")) (ArTau (AtLabel "ap") (ExMeta "n·⊥5")))
                , BiTau (AtLabel "ke") (ExFormation [BiDelta (BtOne "02")])
                ]
            )
    conditionalShadows =
      forM_
        [("with a condition", Just (Y.Not (Y.IsFormation (ExMeta "𝑒1")))), ("with no condition", Nothing)]
        $ \(kind, condition) ->
          it ("retraces a term holding the level below it twice once per distinct part, by a rule " ++ kind) $ do
            let doubled :: Expression -> Expression -> Expression
                doubled leaf =
                  (!! 60)
                    . iterate (\half -> ExFormation [BiTau (AtLabel "lo") half, BiTau (AtLabel "hi") half])
                    . const leaf
            term <-
              evaluate
                ( doubled
                    ( ExFormation
                        [BiTau (AtLabel "ux") ExTermination, BiTau (AtLabel "ke") (ExDispatch ExRoot (AtLabel "true"))]
                    )
                    ExXi
                )
            shadow <-
              evaluate
                ( doubled
                    ( ExFormation
                        [BiTau (AtLabel "ux") (ExMeta "n·⊥4"), BiTau (AtLabel "ke") (ExDispatch ExRoot (AtLabel "true"))]
                    )
                    ExXi
                )
            rule <-
              (\from to -> Y.Rule "kq" Nothing Nothing from to condition Nothing Nothing)
                <$> parseExpressionThrows "⟦ ux ↦ 𝑒1, ke ↦ Φ.true ⟧"
                <*> parseExpressionThrows "⟦ ux ↦ 𝑒1, ke ↦ Φ.vw ⟧"
            (_, trace) <- rewritten (RuleContext buildTerm Nothing normal False) [rule] term
            timeout
              10000000
              ( mapM
                  (retraced (RuleContext buildTerm Nothing normal False) bottomed `flip` term `flip` shadow)
                  trace
                  >>= evaluate
                    . ( ==
                          Just
                            ( doubled
                                ( ExFormation
                                    [BiTau (AtLabel "ux") (ExMeta "n·⊥4"), BiTau (AtLabel "ke") (ExDispatch ExRoot (AtLabel "vw"))]
                                )
                                ExXi
                            )
                      )
              )
              `shouldReturn` Just True
    copyShadows = do
      it "leaves bare a bottom of a copy a blind rule matched as an equal term spelled in another order" $ do
        term <-
          parseExpressionThrows
            "⟦ ux ↦ Φ.fq( ap ↦ ⟦ ge ↦ ⊥, ke ↦ ⊥ ⟧ ), ke ↦ Φ.fq( ap ↦ ⟦ ke ↦ ⊥, ge ↦ ⊥ ⟧ ) ⟧"
        rule <-
          (\from to -> Y.Rule "kq" Nothing Nothing from to Nothing Nothing Nothing)
            <$> parseExpressionThrows "Φ.fq( ap ↦ ⟦ 𝜏1 ↦ 𝑒1, 𝐵1 ⟧ )"
            <*> parseExpressionThrows "⟦ kz ↦ 𝑒1 ⟧"
        (_, trace) <- rewritten (RuleContext buildTerm Nothing normal False) [rule] term
        shadow <-
          mapM
            ( \found ->
                retraced
                  (RuleContext buildTerm Nothing normal False)
                  bottomed
                  found
                  term
                  ( ExFormation
                      [ BiTau
                          (AtLabel "ux")
                          ( ExApplication
                              (ExDispatch ExRoot (AtLabel "fq"))
                              ( ArTau
                                  (AtLabel "ap")
                                  (ExFormation [BiTau (AtLabel "ge") (ExMeta "n·⊥1"), BiTau (AtLabel "ke") (ExMeta "n·⊥2")])
                              )
                          )
                      , BiTau
                          (AtLabel "ke")
                          ( ExApplication
                              (ExDispatch ExRoot (AtLabel "fq"))
                              ( ArTau
                                  (AtLabel "ap")
                                  (ExFormation [BiTau (AtLabel "ke") (ExMeta "n·⊥3"), BiTau (AtLabel "ge") (ExMeta "n·⊥4")])
                              )
                          )
                      ]
                  )
            )
            trace
        shadow
          `shouldBe` Just
            ( ExFormation
                [ BiTau (AtLabel "ux") (ExFormation [BiTau (AtLabel "kz") (ExMeta "n·⊥1")])
                , BiTau (AtLabel "ke") (ExFormation [BiTau (AtLabel "kz") ExTermination])
                ]
            )

      it "retraces at once a wide formation its shadow lists in another order" $ do
        let term =
              ExFormation
                [BiTau (AtLabel (T.pack ("wq" ++ show index))) ExTermination | index <- [0 .. 199 :: Int]]
            shadow =
              ExFormation
                ( reverse
                    [ BiTau (AtLabel (T.pack ("wq" ++ show index))) (ExMeta (T.pack ("n·⊥" ++ show index)))
                    | index <- [0 .. 199 :: Int]
                    ]
                )
        rule <-
          (\from to -> Y.Rule "kq" Nothing Nothing from to Nothing Nothing Nothing)
            <$> parseExpressionThrows "⟦ 𝜏1 ↦ 𝑒1, 𝜏2 ↦ 𝑒2, 𝜏3 ↦ 𝑒3, 𝐵1 ⟧"
            <*> parseExpressionThrows "⟦ kz ↦ 𝑒1 ⟧"
        (_, trace) <- rewritten (RuleContext buildTerm Nothing normal False) [rule] term
        timeout
          10000000
          ( mapM
              (retraced (RuleContext buildTerm Nothing normal False) bottomed `flip` term `flip` shadow)
              trace
              >>= evaluate . (== Just (ExFormation [BiTau (AtLabel "kz") (ExMeta "n·⊥0")]))
          )
          `shouldReturn` Just True
    datumSymbols = do
      it "turns the datum of a formation into a fresh symbol" $ do
        term <- parseExpressionThrows "⟦ Δ ⤍ 4A-2C ⟧"
        masked <- parseExpressionThrows "⟦ λ ⤍ 𝜎8 ⟧"
        (\(made, _, _) -> made) (symbolized emptyLambdas (const False) term 7) `shouldBe` masked

      it "tells the datum every fresh symbol stands for" $ do
        term <- parseExpressionThrows "⟦ Δ ⤍ 4A-2C ⟧"
        (\(_, known, _) -> known) (symbolized emptyLambdas (const False) term 7)
          `shouldBe` [(8, BtMany ["4A", "2C"])]

      it "counts every symbol it minted" $ do
        term <- parseExpressionThrows "Φ.number( φ ↦ ⟦ Δ ⤍ 0E- ⟧ )"
        (\(_, _, spent) -> spent) (symbolized emptyLambdas (const False) term 11) `shouldBe` 12

      it "leaves alone the site of a formation its entry names" $ do
        registered <- lambdasOf "- λ: L_fork\n  site: $.site🌵\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
        term <- parseExpressionThrows "⟦ λ ⤍ L_fork, site🌵 ↦ ⟦ Δ ⤍ 3A-91 ⟧, on🌵 ↦ ⟦ Δ ⤍ 01- ⟧ ⟧"
        masked <- parseExpressionThrows "⟦ λ ⤍ L_fork, site🌵 ↦ ⟦ Δ ⤍ 3A-91 ⟧, on🌵 ↦ ⟦ λ ⤍ 𝜎6 ⟧ ⟧"
        (\(made, _, _) -> made) (symbolized registered (const False) term 5) `shouldBe` masked

      it "leaves alone a site an application takes as an argument" $ do
        registered <- lambdasOf "- λ: L_fork\n  site: $.site🌵\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
        term <- parseExpressionThrows "Φ.g( v🌵x ↦ ⟦ Δ ⤍ 05- ⟧, site🌵 ↦ ⟦ Δ ⤍ 0B- ⟧ )"
        masked <- parseExpressionThrows "Φ.g( v🌵x ↦ ⟦ λ ⤍ 𝜎4 ⟧, site🌵 ↦ ⟦ Δ ⤍ 0B- ⟧ )"
        (\(made, _, _) -> made) (symbolized registered (const False) term 3) `shouldBe` masked

      it "turns an argument named as a site into a symbol where no entry names a site" $ do
        term <- parseExpressionThrows "Φ.g( site🌵 ↦ ⟦ Δ ⤍ 0B- ⟧ )"
        masked <- parseExpressionThrows "Φ.g( site🌵 ↦ ⟦ λ ⤍ 𝜎4 ⟧ )"
        (\(made, _, _) -> made) (symbolized emptyLambdas (const False) term 3) `shouldBe` masked

      it "turns the site into a symbol in a formation whose entry names no site" $ do
        registered <- lambdasOf "- λ: L_fork\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
        term <- parseExpressionThrows "⟦ λ ⤍ L_fork, site🌵 ↦ ⟦ Δ ⤍ 3A-91 ⟧ ⟧"
        masked <- parseExpressionThrows "⟦ λ ⤍ L_fork, site🌵 ↦ ⟦ λ ⤍ 𝜎6 ⟧ ⟧"
        (\(made, _, _) -> made) (symbolized registered (const False) term 5) `shouldBe` masked

      it "leaves a term holding no datum as it is" $ do
        term <-
          parseExpressionThrows "⟦ φ ↦ Φ.wert( φ ↦ ⟦ λ ⤍ 𝜎5 ⟧ ).zahl, λ ⤍ L_kern, tief ↦ ξ.ρ.q( am ↦ ξ.w ) ⟧"
        symbolized emptyLambdas (const False) term 5 `shouldBe` (term, [], 5)

      it "keeps the bindings beside the datum it turned into a symbol" $ do
        term <-
          parseExpressionThrows
            "Φ.paar( φ ↦ ⟦ λ ⤍ L_kern, eins ↦ ξ.w.r, zwei ↦ ⟦ Δ ⤍ 7B- ⟧, drei ↦ Φ.k( z ↦ ξ.w ) ⟧ )"
        masked <-
          parseExpressionThrows
            "Φ.paar( φ ↦ ⟦ λ ⤍ L_kern, eins ↦ ξ.w.r, zwei ↦ ⟦ λ ⤍ 𝜎4 ⟧, drei ↦ Φ.k( z ↦ ξ.w ) ⟧ )"
        (\(made, _, _) -> made) (symbolized emptyLambdas (const False) term 3) `shouldBe` masked

      it "walks the φ an application binds down to the datum" $ do
        term <- parseExpressionThrows "Φ.number( φ ↦ Φ.bytes( φ ↦ ⟦ Δ ⤍ 3F-F0-00-00-00-00-00-00 ⟧ ) )"
        masked <- parseExpressionThrows "Φ.number( φ ↦ Φ.bytes( φ ↦ ⟦ λ ⤍ 𝜎3 ⟧ ) )"
        (\(made, _, _) -> made) (symbolized emptyLambdas (const False) term 2) `shouldBe` masked

      it "walks the head of an application binding no φ" $ do
        term <- parseExpressionThrows "Φ.bytes( φ ↦ ⟦ Δ ⤍ 61- ⟧ )( ρ ↦ ⟦ w ↦ ∅ ⟧ )"
        masked <- parseExpressionThrows "Φ.bytes( φ ↦ ⟦ λ ⤍ 𝜎20 ⟧ )( ρ ↦ ⟦ w ↦ ∅ ⟧ )"
        (\(made, _, _) -> made) (symbolized emptyLambdas (const False) term 19) `shouldBe` masked

      it "walks the φ of a formation down to the datum" $ do
        term <- parseExpressionThrows "⟦ φ ↦ ⟦ φ ↦ ⟦ Δ ⤍ 07- ⟧ ⟧ ⟧"
        masked <- parseExpressionThrows "⟦ φ ↦ ⟦ φ ↦ ⟦ λ ⤍ 𝜎5 ⟧ ⟧ ⟧"
        (\(made, _, _) -> made) (symbolized emptyLambdas (const False) term 4) `shouldBe` masked

      it "keeps the datum the φ a formation declares itself holds" $ do
        term <- parseExpressionThrows "⟦ φ ↦ Φ.plus( a ↦ ξ.i, b ↦ ⟦ Δ ⤍ 01- ⟧ ), i ↦ ⟦ λ ⤍ 𝜎2 ⟧ ⟧"
        (\(made, _, _) -> made) (symbolized emptyLambdas (== term) term 6) `shouldBe` term

      it "keeps the datum the ρ of a formation holding no λ binds" $ do
        term <- parseExpressionThrows "⟦ ρ ↦ ⟦ Δ ⤍ 02- ⟧, q ↦ ∅ ⟧"
        (\(made, _, _) -> made) (symbolized emptyLambdas (const False) term 9) `shouldBe` term

      it "keeps the datum a method of a formation holding no λ binds" $ do
        term <- parseExpressionThrows "⟦ φ ↦ ⟦⟧, neg ↦ ⟦ Δ ⤍ BF-F0-00-00-00-00-00-00 ⟧ ⟧"
        (\(made, _, _) -> made) (symbolized emptyLambdas (const False) term 9) `shouldBe` term
    constantMethods = do
      it "mints no symbol for a constant the method of a number holds" $ do
        term <-
          parseExpressionThrows
            "⟦ φ ↦ Φ.bytes( φ ↦ ⟦ Δ ⤍ 40-45-00-00-00-00-00-00 ⟧ ), abs ↦ ⟦ φ ↦ ξ.ρ.lt( x ↦ Φ.number( φ ↦ Φ.bytes( φ ↦ ⟦ Δ ⤍ 00-00-00-00-00-00-00-00 ⟧ ) ) ) ⟧ ⟧"
        (\(_, known, _) -> known) (symbolized emptyLambdas (const False) term 603)
          `shouldBe` [(604, BtMany ["40", "45", "00", "00", "00", "00", "00", "00"])]

      it "turns the datum the ρ of an atom binds into a fresh symbol" $ do
        term <- parseExpressionThrows "⟦ λ ⤍ L_bytes_size, ρ ↦ ⟦ Δ ⤍ 2B-07 ⟧ ⟧"
        masked <- parseExpressionThrows "⟦ λ ⤍ L_bytes_size, ρ ↦ ⟦ λ ⤍ 𝜎32 ⟧ ⟧"
        (\(made, _, _) -> made) (symbolized emptyLambdas (const False) term 31) `shouldBe` masked

      it "turns the datum an attribute of an atom binds into a fresh symbol" $ do
        term <-
          parseExpressionThrows "Φ.bool( if ↦ ⟦ λ ⤍ L_fork, left ↦ ∅, right ↦ ∅, on🌵 ↦ ⟦ Δ ⤍ FF- ⟧ ⟧ )"
        masked <-
          parseExpressionThrows "Φ.bool( if ↦ ⟦ λ ⤍ L_fork, left ↦ ∅, right ↦ ∅, on🌵 ↦ ⟦ λ ⤍ 𝜎58 ⟧ ⟧ )"
        (\(made, _, _) -> made) (symbolized emptyLambdas (const False) term 57) `shouldBe` masked

      it "turns the datum a named argument other than φ holds into a fresh symbol" $ do
        term <- parseExpressionThrows "Φ.f( q ↦ ⟦ Δ ⤍ 1D- ⟧ )"
        masked <- parseExpressionThrows "Φ.f( q ↦ ⟦ λ ⤍ 𝜎4 ⟧ )"
        (\(made, _, _) -> made) (symbolized emptyLambdas (const False) term 3) `shouldBe` masked

      it "turns the datum an argument holds into a fresh symbol" $ do
        term <- parseExpressionThrows "Φ.vk( ry ↦ ⟦ Δ ⤍ 5B- ⟧ )"
        masked <- parseExpressionThrows "Φ.vk( ry ↦ ⟦ λ ⤍ 𝜎14 ⟧ )"
        (\(made, _, _) -> made) (symbolized emptyLambdas (const False) term 13) `shouldBe` masked

      it "walks the target of a dispatch down to the datum" $ do
        term <- parseExpressionThrows "⟦ Δ ⤍ 6E- ⟧.kx"
        masked <- parseExpressionThrows "⟦ λ ⤍ 𝜎8 ⟧.kx"
        (\(made, _, _) -> made) (symbolized emptyLambdas (const False) term 7) `shouldBe` masked

      it "walks a formation bound to an argument down to the datum it holds in φ" $ do
        term <- parseExpressionThrows "Φ.bool( if ↦ ⟦ λ ⤍ L_fork, φ ↦ ⟦ Δ ⤍ FF- ⟧ ⟧ )"
        masked <- parseExpressionThrows "Φ.bool( if ↦ ⟦ λ ⤍ L_fork, φ ↦ ⟦ λ ⤍ 𝜎147 ⟧ ⟧ )"
        (\(made, _, _) -> made) (symbolized emptyLambdas (const False) term 146) `shouldBe` masked

      it "mints the symbols in the order the term spells its data" $ do
        term <- parseExpressionThrows "Φ.ws( φ ↦ ⟦ Δ ⤍ 3C- ⟧ )( tz ↦ ⟦ Δ ⤍ 9D- ⟧ )"
        (\(_, known, _) -> known) (symbolized emptyLambdas (const False) term 5)
          `shouldBe` [(6, BtOne "3C"), (7, BtOne "9D")]

      it "mints nothing for a term holding no datum" $ do
        term <- parseExpressionThrows "Φ.number( φ ↦ Φ.bytes( φ ↦ ⟦ λ ⤍ 𝜎2 ⟧ ) )"
        (\(_, _, spent) -> spent) (symbolized emptyLambdas (const False) term 6) `shouldBe` 6

symbolSupply :: Spec
symbolSupply = do
  describe "minted" $ do
    let reserve answer start = do
          (bindings, next) <- supply start >>= minted answer
          pure (map (symbolIndex . snd) bindings, cursor next)
    it "mints one fresh symbol per bare 𝜎 the answer carries" $ do
      answer <- parseExpressionThrows "⟦ a ↦ ⟦ λ ⤍ 𝜎 ⟧, b ↦ ⟦ λ ⤍ 𝜎 ⟧ ⟧"
      reserve answer 4 `shouldBe` Right ([5, 6], 6)

    it "counts every symbol it minted into the state" $ do
      answer <- parseExpressionThrows "⟦ a ↦ ⟦ λ ⤍ 𝜎 ⟧, b ↦ ⟦ λ ⤍ 𝜎 ⟧ ⟧"
      reserve answer 0 `shouldBe` Right ([1, 2], 2)

    it "mints nothing for a symbol the answer already numbers" $ do
      answer <- parseExpressionThrows "⟦ λ ⤍ 𝜎1 ⟧"
      reserve answer 4 `shouldBe` Right ([], 4)

    it "mints nothing for an answer carrying no symbol at all" $ do
      answer <- parseExpressionThrows "⟦ Δ ⤍ 00- ⟧"
      reserve answer 4 `shouldBe` Right ([], 4)
      reserve answer maxBound `shouldBe` Right ([], maxBound)

    it "accepts exactly the remaining supply and refuses the whole batch otherwise" $ do
      answer <- parseExpressionThrows "⟦ a ↦ ⟦ λ ⤍ 𝜎 ⟧, b ↦ ⟦ λ ⤍ 𝜎 ⟧ ⟧"
      reserve answer (maxBound - 2) `shouldBe` Right ([maxBound - 1, maxBound], maxBound)
      reserve answer (maxBound - 1) `shouldBe` Left Exhausted

    it "never hands out zero or wraps past the last symbol" $ do
      answer <- parseExpressionThrows "⟦ λ ⤍ 𝜎 ⟧"
      reserve answer (-1) `shouldBe` Left Exhausted
      reserve answer (maxBound - 1) `shouldBe` Right ([maxBound], maxBound)
      reserve answer maxBound `shouldBe` Left Exhausted

  describe "taken" $ do
    it "takes the last symbol the program already carries" $ do
      program <- parseExpressionThrows "⟦ a ↦ ⟦ λ ⤍ 𝜎3 ⟧, b ↦ ⟦ λ ⤍ 𝜎7 ⟧ ⟧"
      taken program `shouldBe` 7

    it "takes nothing from a program carrying no symbol" $ do
      program <- parseExpressionThrows "⟦ Δ ⤍ 00- ⟧"
      taken program `shouldBe` 0
