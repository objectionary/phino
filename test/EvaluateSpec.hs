{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ViewPatterns #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module EvaluateSpec (spec) where

import AST
import CLI.Helpers (started)
import Control.Applicative ((<|>))
import Control.Exception (SomeException, try)
import Control.Monad
import Data.Aeson
  ( FromJSON (parseJSON)
  , camelTo2
  , defaultOptions
  , fieldLabelModifier
  , genericParseJSON
  )
import Data.Char (isDigit)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Int (Int64)
import Data.List (isInfixOf, nub, partition)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Text qualified as T
import Data.Time (getZonedTime)
import Data.Yaml qualified as Decode
import Deps
  ( Duration (..)
  , Evaluation (EvEmptied, EvHeader, EvJoined, EvMinted, EvRecalled, EvRun)
  , Header (Header)
  , Judgment (Morphing)
  , SaveEvalFunc
  , Term (TeExpression)
  , World (World)
  )
import Encoding (Encoding (UNICODE))
import Engine qualified
import Files (allPathsIn)
import Fixtures
  ( defaultReduceContext
  , documentContext
  , fixtureLambdas
  , frugal
  , recorded
  , recorded'
  , recordedTerse
  , recordedXml
  , withLambdas
  , withLambdasOf
  , yielded
  )
import GHC.Clock (getMonotonicTime)
import GHC.Generics (Generic)
import Grown (reversed)
import Lambdas (Exhausted (..), Lambdas, readLambdas)
import Lining (LineFormat (SINGLELINE))
import Locator (locatedExpression)
import Margin (defaultMargin)
import Matcher (substEmpty)
import Morph
  ( Deadline (..)
  , ReduceContext (..)
  , Steps (..)
  , emptyState
  , execBuildTerm
  , factual
  , memoized
  , morph
  , tallied
  )
import Parser (Form (MONOFORM), parseExpressionThrows')
import Printer (printExpression, printExpression', printExpressionHidingRho')
import Sides qualified
import Sugar (SugarType (SWEET))
import System.FilePath (makeRelative, takeFileName)
import System.Timeout (timeout)
import Test.Hspec
import Yaml (ExtraArgument (..))

data Fetch = Fresh | Prewarmed | Dispatched
  deriving (Eq)

data SymbolPack = SymbolPack
  { symbolic :: String
  , location :: Maybe String
  , input :: String
  , partial :: Maybe Bool
  , acyclic :: Maybe Bool
  , loops :: Maybe Int
  , steps :: Maybe Int
  , firings :: Maybe Int
  , nodes :: Maybe Int
  , cycles :: Maybe Int
  , protocol :: String
  , markup :: Maybe String
  , terse :: Maybe String
  , result :: Maybe String
  , fails :: Maybe String
  , hideRho :: Maybe Bool
  , cheat :: Maybe Bool
  , megabytes :: Maybe Int64
  }
  deriving (Generic, Show)

instance FromJSON SymbolPack where
  parseJSON = genericParseJSON defaultOptions{fieldLabelModifier = camelTo2 '-'}

testSymbols :: FilePath -> Expectation
testSymbols pth = do
  pack@SymbolPack{..} <- Decode.decodeFileThrow pth
  expr <- parseExpressionThrows' MONOFORM input
  loc <- parseExpressionThrows' MONOFORM (fromMaybe "Q" location)
  let hidden = hideRho /= Just False
  withLambdasOf (T.pack symbolic) $ \file -> do
    known <- readLambdas file
    (_, written) <- recorded' hidden $ \record -> do
      ctx <- contextOf pack expr loc known record
      record (EvRun Morphing (T.pack (printExpression loc)))
      started expr ctx
      case fails of
        Just message ->
          morph expr emptyState ctx `shouldThrow` (\err -> message `isInfixOf` show (err :: SomeException))
        Nothing -> do
          (yielded -> morphed, _, _) <- maybe id frugal megabytes (morph expr emptyState ctx)
          forM_ result $ \res -> do
            expected <- parseExpressionThrows' MONOFORM res
            spelled hidden morphed `shouldBe` spelled False expected
    written `shouldBe` protocol
  where
    spelled :: Bool -> Expression -> String
    spelled hidden term =
      (if hidden then printExpressionHidingRho' else printExpression')
        term
        (SWEET, UNICODE, SINGLELINE, defaultMargin)

testMarkup :: FilePath -> Expectation
testMarkup pth = do
  pack@SymbolPack{..} <- Decode.decodeFileThrow pth
  expr <- parseExpressionThrows' MONOFORM input
  loc <- parseExpressionThrows' MONOFORM (fromMaybe "Q" location)
  withLambdasOf (T.pack symbolic) $ \file -> do
    known <- readLambdas file
    (_, written) <- recordedXml $ \record -> do
      ctx <- contextOf pack expr loc known record
      record (EvRun Morphing (T.pack (printExpression loc)))
      started expr ctx
      morph expr emptyState ctx
    written `shouldBe` fromMaybe "" markup

tersely :: FilePath -> IO (SymbolPack, Expression, String)
tersely pth = do
  pack@SymbolPack{..} <- Decode.decodeFileThrow pth
  expr <- parseExpressionThrows' MONOFORM input
  loc <- parseExpressionThrows' MONOFORM (fromMaybe "Q" location)
  withLambdasOf (T.pack symbolic) $ \file -> do
    known <- readLambdas file
    now <- getZonedTime
    (_, written) <- recordedTerse $ \record -> do
      ctx <- contextOf pack expr loc known record
      record . EvHeader (Header "0.0.183" Nothing now ["morph"] (World Nothing 1 1 1 1) Nothing) loc
        =<< locatedExpression loc expr
      started expr ctx
      try (void (morph expr emptyState ctx)) :: IO (Either SomeException ())
    pure (pack, expr, written)

testTerse :: FilePath -> Expectation
testTerse pth = do
  (SymbolPack{..}, _, written) <- tersely pth
  written `shouldBe` fromMaybe "" terse

testDefined :: FilePath -> Expectation
testDefined pth = do
  (_, expr, written) <- tersely pth
  let (headings, defining) = partition (T.isSuffixOf "):") (T.lines (T.pack written))
  dangling (length (symbols expr)) [] (nub (concatMap numerals headings)) defining `shouldBe` []
  where
    dangling :: Int -> [T.Text] -> [T.Text] -> [T.Text] -> [T.Text]
    dangling given _ strange [] = drop given strange
    dangling given defined strange (line : rest)
      | (made : _) <- numerals line, made `elem` (defined ++ strange') = [line]
      | otherwise = dangling given (take 1 (numerals line) ++ defined) strange' rest
      where
        strange' :: [T.Text]
        strange' = nub (strange ++ filter (`notElem` defined) (drop 1 (numerals line)))
    numerals :: T.Text -> [T.Text]
    numerals = map (T.takeWhile isDigit) . drop 1 . T.splitOn "𝜎"

testReversed :: FilePath -> Expectation
testReversed pth = do
  pack@SymbolPack{..} <- Decode.decodeFileThrow pth
  expr <- parseExpressionThrows' MONOFORM input
  loc <- parseExpressionThrows' MONOFORM (fromMaybe "Q" location)
  withLambdasOf (T.pack symbolic) $ \file -> do
    known <- readLambdas file
    let reduced :: Expression -> IO Expression
        reduced term =
          fst
            <$> recorded'
              True
              ( contextOf pack term loc known
                  >=> (\ctx -> started term ctx >> (\(morphed, _, _) -> yielded morphed) <$> morph term emptyState ctx)
              )
    case fails of
      Just message -> reduced (reversed expr) `shouldThrow` (\err -> message `isInfixOf` show (err :: SomeException))
      Nothing -> do
        straight <- reduced expr
        reduced (reversed expr) `shouldReturnAlike` straight
  where
    shouldReturnAlike :: IO Expression -> Expression -> Expectation
    shouldReturnAlike action expected = action >>= (`shouldSatisfy` alike expected)

contextOf :: SymbolPack -> Expression -> Expression -> Lambdas -> SaveEvalFunc -> IO ReduceContext
contextOf SymbolPack{..} expr loc known record = do
  cells <- memoized (acyclic == Just True)
  facts <- factual (acyclic == Just True)
  tally <- tallied firings
  base <- documentContext expr loc
  pure
    base
      { _partial = partial == Just True
      , _acyclic = acyclic == Just True
      , _maxLoops = fromMaybe 0 loops
      , _memo = cells
      , _facts = Just facts
      , _steps = Steps (fromMaybe 250 steps) 0
      , _tally = tally
      , _maxNodes = nodes
      , _maxCycles = fromMaybe base._maxCycles cycles
      , _symbolic = known
      , _saveEval = record
      , _opened = Just (1, Morphing, loc)
      , _engine = if cheat == Just True then Engine.cheat base._engine else base._engine
      }

testRecalls :: FilePath -> Expectation
testRecalls pth = do
  pack <- Decode.decodeFileThrow pth
  orphanedRecalls
    (fromMaybe [] (lookup (takeFileName pth) fadedRecalls))
    (map (dropWhile (== ' ')) (lines (protocol (pack :: SymbolPack))))
    `shouldBe` []

fadedRecalls :: [(FilePath, [((String, String), (String, String))])]
fadedRecalls =
  [
    ( "keeps-the-name-of-a-bottom-a-recalled-line-names-beside-a-faded-one.yaml"
    , [(("𝑛·1·5", "𝑛·1·3( f ↦ Φ.wrap( w ↦ 𝑛·0·2 ) )"), ("𝑛·1·5", "𝑛·1·3( f ↦ Φ.wrap( w ↦ ⊥ ) )"))]
    )
  ,
    ( "leaves-bare-a-bottom-a-recalled-line-names-beside-an-equal-copy-from-another-void.yaml"
    , [(("𝑛·1·10", "𝑛·1·8( g ↦ 𝑛·1·2 )"), ("𝑛·1·10", "𝑛·1·8( g ↦ ⊥ )"))]
    )
  ,
    ( "leaves-bare-a-bottom-in-a-named-argument-a-recalled-line-repeats.yaml"
    , [(("𝑛·1·9", "𝑛·1·7( f ↦ 𝑛·1·2 )"), ("𝑛·1·9", "𝑛·1·7( f ↦ Φ.wrap( w ↦ ⊥ ) )"))]
    )
  ,
    ( "leaves-bare-a-bottom-in-a-call-a-recalled-line-names-as-a-whole.yaml"
    ,
      [ (("𝑛·1·6", "𝑛·1·5"), ("𝑛·1·6", "𝑛·1·4( tup ↦ Φ.items.tail )"))
      , (("𝑛·1·4", "𝑛·1·3"), ("𝑛·1·4", "𝑛·1·2( g ↦ ⊥ )"))
      ]
    )
  ,
    ( "names-no-bottom-a-join-guards-against-where-an-equal-term-holds-another.yaml"
    , [(("𝑛·1·8", "𝑛·1·6( l ↦ 𝑛·1·2 )"), ("𝑛·1·8", "𝑛·1·6( l ↦ ⊥ )"))]
    )
  ]

orphanedRecalls :: [((String, String), (String, String))] -> [String] -> [String]
orphanedRecalls faded protocolLines = orphans protocolLines []
  where
    orphans :: [String] -> [(String, String)] -> [String]
    orphans [] _ = []
    orphans (line : rest) facts = case ( T.stripPrefix "remembered " (T.pack line)
                                           <|> T.stripPrefix "memoized " (T.pack line)
                                           <|> T.stripPrefix "renamed " (T.pack line)
                                       , T.stripPrefix "recalled " (T.pack line)
                                       ) of
      (Just fact, _) ->
        orphans
          rest
          ( [paired arrow (fst (T.breakOn "  # " fact)) | arrow <- [" ≡ ", " ⇛ "], arrow `T.isInfixOf` fact]
              ++ facts
          )
      (_, Just recall)
        | told (paired " ⇒ " recall) facts -> orphans rest facts
        | otherwise -> line : orphans rest facts
      _ -> orphans rest (applied line rest ++ facts)
    applied :: String -> [String] -> [(String, String)]
    applied line (next : _)
      | " ≔ " `T.isInfixOf` T.pack line && " ≔ " `T.isInfixOf` T.pack next = [(named line, named next)]
    applied _ _ = []
    named :: String -> String
    named = T.unpack . fst . T.breakOn " ≔ " . T.pack
    paired :: T.Text -> T.Text -> (String, String)
    paired arrow text =
      let (left, right) = T.breakOn arrow text
       in (T.unpack left, T.unpack (T.drop (T.length arrow) right))
    told :: (String, String) -> [(String, String)] -> Bool
    told pair facts =
      pair `elem` facts
        || any (\(remembered, recalled) -> recalled == pair && remembered `elem` facts) faded

testShares :: FilePath -> Expectation
testShares pth = do
  pack <- Decode.decodeFileThrow pth
  strays (map (T.strip . T.pack) (lines (protocol (pack :: SymbolPack)))) [] `shouldBe` []
  where
    strays :: [T.Text] -> [T.Text] -> [T.Text]
    strays [] _ = []
    strays (line : rest) known = case T.stripPrefix "shared " line of
      Just definition ->
        let (name, value) = T.breakOn " ≔ " definition
         in strays' line value (name : known) rest
      Nothing -> strays' line line known rest
    strays' :: T.Text -> T.Text -> [T.Text] -> [T.Text] -> [T.Text]
    strays' line body known rest = [line | any (`notElem` known) (names body)] ++ strays rest known
    names :: T.Text -> [T.Text]
    names body = concatMap named (drop 1 (T.splitOn "𝑛·" body))
    named :: T.Text -> [T.Text]
    named suffix
      | T.null digits || "·" `T.isPrefixOf` T.drop (T.length digits) suffix = []
      | otherwise = ["𝑛·" <> digits]
      where
        digits :: T.Text
        digits = T.takeWhile isDigit suffix

spec :: Spec
spec = do
  known <- runIO fixtureLambdas

  recalledArgument
  recalledArguments
  closedCalls
  datumRenaming
  escapedVoids
  symbolicEvaluation
  recalledFacts
  nestedForks
  termEvaluation known
  evaluationLimits
  forkResults
  where
    preserved :: Expression -> T.Text -> Expectation
    preserved = preserved' "⟦ x ↦ ⟦ one ↦ 𝜎1:λ, two ↦ 𝜎1:λ ⟧, y ↦ ⟦ one ↦ 𝜎1:λ, two ↦ 𝜎2:λ ⟧ ⟧"
    preserved' :: String -> Expression -> T.Text -> Expectation
    preserved' wanted program rules = do
      table <- withLambdasOf rules readLambdas
      cells <- memoized True
      facts <- factual True
      base <- documentContext program (ExDispatch ExRoot (AtLabel "app"))
      let ctx = base{_symbolic = table, _acyclic = True, _memo = cells, _facts = Just facts}
          printed term = printExpressionHidingRho' term (SWEET, UNICODE, SINGLELINE, defaultMargin)
      started program ctx
      (yielded -> answer, _, _) <- morph program emptyState ctx
      expected <- parseExpressionThrows' MONOFORM wanted
      unless
        (printed answer == printed expected)
        (expectationFailure ("An independently recalled symbol was changed: " <> printed answer))
    sides :: Expression -> [Expression]
    sides (ExFormation bds) =
      [ side
      | BiTau AtRho (ExFormation fabricated) <- bds
      , BiTau (AtLabel label) side <- fabricated
      , label `elem` ["left🌵", "right🌵"]
      ]
    sides _ = []
    named' :: Expression -> Bool
    named' (ExMeta meta) = isName meta
    named' _ = False
    chosen :: Map.Map Int (Int, Int) -> [Bool] -> Expression -> Maybe (Int, [Bool])
    chosen joins answers (ExFormation bds) = listToMaybe [go answers symbol | BiLambda (FnSymbol symbol) <- bds]
      where
        go :: [Bool] -> Int -> (Int, [Bool])
        go (answer : rest) symbol | Just (left, right) <- Map.lookup symbol joins = go rest (if answer then left else right)
        go remaining symbol = (symbol, remaining)
    chosen _ _ _ = Nothing
    recalledArgument =
      it "keeps an independently recalled symbol when renaming an argument" $ do
        program <-
          parseExpressionThrows'
            MONOFORM
            "⟦ new(x) ↦ ⟦ λ ⤍ L_new ⟧, h(b) ↦ ⟦ λ ⤍ L_h ⟧, top(p, q) ↦ ⟦ λ ⤍ L_top ⟧, go ↦ ⟦ λ ⤍ L_hold, a ↦ Φ.top( p ↦ Φ.new( x ↦ ⟦ Δ ⤍ 01- ⟧ ), q ↦ Φ.new( x ↦ ⟦ Δ ⤍ 02- ⟧ ) ) ⟧, app ↦ Φ.go.out ⟧"
        let rules =
              T.unlines
                [ "- λ: L_new"
                , "  dataize:"
                , "    𝛿1: $.x"
                , "  𝑛: ⟦ λ ⤍ 𝜎 ⟧"
                , "- λ: L_top"
                , "  morph:"
                , "    𝑛1: $.p"
                , "    𝑛2: $.q"
                , "  evaluate:"
                , "    𝑛3: 𝑛1"
                , "    𝑛4: 𝑛2"
                , "  𝑛: ⟦ x ↦ Φ.h( b ↦ 𝑛3 ), y ↦ Φ.h( b ↦ 𝑛4 ) ⟧"
                , "- λ: L_hold"
                , "  morph:"
                , "    𝑛1: $.a.x.got"
                , "    𝑛2: $.a.y.got"
                , "  𝑛: ⟦ out ↦ ⟦ x ↦ 𝑛1, y ↦ 𝑛2 ⟧ ⟧"
                , "- λ: L_h"
                , "  morph:"
                , "    𝑛1: Φ.new( x ↦ ⟦ Δ ⤍ 01- ⟧ )"
                , "    𝑛2: $.b"
                , "  evaluate:"
                , "    𝑛3: 𝑛1"
                , "  𝑛: ⟦ got ↦ ⟦ one ↦ 𝑛3, two ↦ 𝑛2 ⟧ ⟧"
                ]
        preserved program rules
    recalledArguments =
      describe "an independently recalled symbol when renaming multiple arguments" $ do
        let cases =
              [ ("keeps the result of a call that ignores a renamed argument", "𝑛5", "𝑛6")
              , ("keeps the result of a recalled renamed answer", "𝑛6", "𝑛4")
              ]
        forM_ cases $ \(description, early, later) -> it description $ do
          program <-
            parseExpressionThrows'
              MONOFORM
              "⟦ new(x) ↦ ⟦ λ ⤍ L_new ⟧, fixed(i) ↦ ⟦ λ ⤍ L_fixed ⟧, h(b,d) ↦ ⟦ λ ⤍ L_h ⟧, top(p,q,r) ↦ ⟦ λ ⤍ L_top ⟧, go ↦ ⟦ λ ⤍ L_hold, a ↦ Φ.top( p ↦ Φ.new( x ↦ 11-:Δ ), q ↦ Φ.new( x ↦ 22-:Δ ), r ↦ Φ.new( x ↦ 33-:Δ ) ) ⟧, app ↦ Φ.go.out ⟧"
          preserved program $
            T.unlines
              [ "- λ: L_new"
              , "  dataize:"
              , "    𝛿1: $.x"
              , "  𝑛: ⟦ λ ⤍ 𝜎 ⟧"
              , "- λ: L_fixed"
              , "  morph:"
              , "    𝑛1: Φ.new( x ↦ 11-:Δ )"
              , "  evaluate:"
              , "    𝑛2: 𝑛1"
              , "  𝑛: 𝑛2"
              , "- λ: L_top"
              , "  morph:"
              , "    𝑛1: $.p"
              , "    𝑛2: $.q"
              , "    𝑛3: $.r"
              , "  evaluate:"
              , "    𝑛4: 𝑛1"
              , "    𝑛5: 𝑛2"
              , "    𝑛6: 𝑛3"
              , "  𝑛: ⟦ warm ↦ Φ.fixed( i ↦ 𝑛5 ), x ↦ Φ.h( b ↦ 𝑛4, d ↦ "
                  <> early
                  <> " ), y ↦ Φ.h( b ↦ 𝑛5, d ↦ "
                  <> later
                  <> " ) ⟧"
              , "- λ: L_hold"
              , "  dataize:"
              , "    𝛿1: $.a.warm"
              , "  morph:"
              , "    𝑛1: $.a.x.got"
              , "    𝑛2: $.a.y.got"
              , "  𝑛: ⟦ out ↦ ⟦ x ↦ 𝑛1, y ↦ 𝑛2 ⟧ ⟧"
              , "- λ: L_h"
              , "  morph:"
              , "    𝑛1: Φ.fixed( i ↦ $.d )"
              , "    𝑛2: $.b"
              , "  evaluate:"
              , "    𝑛3: 𝑛1"
              , "  𝑛: ⟦ got ↦ ⟦ one ↦ 𝑛3, two ↦ 𝑛2 ⟧ ⟧"
              ]
    closedCalls = do
      describe "renaming arguments while evaluating a closed call" $ do
        let cases =
              [ ("keeps a symbol recalled inside a fresh call", Fresh, True, Nothing)
              , ("keeps a symbol recalled from a prewarmed call", Prewarmed, True, Nothing)
              , ("keeps a recalled symbol when renaming an argument to its producer", Prewarmed, False, Nothing)
              , ("keeps a symbol an exact cache hit supplied inside a wrapper", Prewarmed, False, Just "𝑛3")
              , ("keeps a symbol a replayed call supplied inside a wrapper", Prewarmed, False, Just "𝑛4")
              , ("keeps the symbol supplied while morphing a closed dispatch", Dispatched, False, Nothing)
              ]
        forM_ cases $ \(description, fetching, direct, wrapped) -> it description $ retainedFacts fetching direct wrapped

      describe "a producer first called inside a closed operand"
        $ forM_
          [ ("keeps the symbol minted by a fresh replay", True, "𝜎4:λ")
          , ("keeps the symbol minted by a first evaluation", False, "𝜎3:λ")
          ]
        $ \(description, replay, symbol) -> it description $ do
          program <-
            parseExpressionThrows'
              MONOFORM
              "⟦ new(x) ↦ L_new:λ, p(i) ↦ L_p:λ, h(a) ↦ L_h:λ, hold(a, b) ↦ L_hold:λ, out(a) ↦ L_out:λ, app ↦ Φ.out( a ↦ Φ.hold( a ↦ Φ.new( x ↦ 11-:Δ ).got, b ↦ Φ.new( x ↦ 22-:Δ ).got ).out ).got ⟧"
          preserved'
            ("⟦ x ↦ ⟦ one ↦ " <> symbol <> ", two ↦ 𝜎1:λ ⟧, y ↦ ⟦ one ↦ " <> symbol <> ", two ↦ 𝜎2:λ ⟧ ⟧")
            program
            $ T.unlines
            $ [ "- λ: L_new"
              , "  dataize: {𝛿1: $.x}"
              , "  𝑛: ⟦ got ↦ ⟦ λ ⤍ 𝜎 ⟧ ⟧"
              , "- λ: L_p"
              , "  morph: {𝑛1: $.i}"
              , "  𝑛: ⟦ λ ⤍ 𝜎 ⟧"
              , "- λ: L_hold"
              , "  morph:"
              , "    𝑛1: $.a"
              , "    𝑛2: $.b"
              ]
              ++ (if replay then ["    𝑛3: Φ.p( i ↦ $.b )", "  evaluate: {𝑛4: 𝑛3}"] else [])
              ++ [ "  𝑛: ⟦ out ↦ ⟦ x ↦ Φ.h( a ↦ 𝑛1 ).got, y ↦ Φ.h( a ↦ 𝑛2 ).got ⟧ ⟧"
                 , "- λ: L_h"
                 , "  morph:"
                 , "    𝑛1: Φ.p( i ↦ 𝜎1:λ )"
                 , "    𝑛2: $.a"
                 , "  evaluate: {𝑛3: 𝑛1}"
                 , "  𝑛: ⟦ got ↦ ⟦ one ↦ 𝑛3, two ↦ 𝑛2 ⟧ ⟧"
                 , "- λ: L_out"
                 , "  morph: {𝑛1: $.a.x, 𝑛2: $.a.y}"
                 , "  𝑛: ⟦ got ↦ ⟦ x ↦ 𝑛1, y ↦ 𝑛2 ⟧ ⟧"
                 ]
    retainedFacts fetching direct wrapped = do
      program <-
        parseExpressionThrows'
          MONOFORM
          ( "⟦ new(x) ↦ ⟦ λ ⤍ L_new ⟧, p(i) ↦ ⟦ λ ⤍ L_p ⟧, fetch"
              <> (if dispatch then "(i)" else "")
              <> " ↦ ⟦ λ ⤍ L_fetch ⟧, wrap(a) ↦ ⟦ λ ⤍ L_wrap ⟧, h("
              <> bindings
              <> ") ↦ ⟦ λ ⤍ L_h ⟧, top(p, q) ↦ ⟦ λ ⤍ L_top ⟧, go ↦ ⟦ λ ⤍ L_hold, a ↦ Φ.top( p ↦ Φ.new( x ↦ 11-:Δ ).got, q ↦ Φ.new( x ↦ 22-:Δ ).got ) ⟧, out(a) ↦ ⟦ λ ⤍ L_out ⟧, app ↦ Φ.out( a ↦ Φ.go.out ).got ⟧"
          )
      preserved' wanted program $
        T.unlines $
          [ "- λ: L_new"
          , "  dataize:"
          , "    𝛿1: $.x"
          , "  𝑛: ⟦ got ↦ ⟦ λ ⤍ 𝜎 ⟧ ⟧"
          , "- λ: L_p"
          , "  morph:"
          , "    𝑛1: $.i"
          , "  𝑛: ⟦ λ ⤍ 𝜎 ⟧"
          , "- λ: L_top"
          , "  morph:"
          , "    𝑛1: $.p"
          , "    𝑛2: $.q"
          , "  𝑛: ⟦ p1 ↦ Φ.p( i ↦ 𝑛1 ), p2 ↦ Φ.p( i ↦ 𝑛2 ), a1 ↦ 𝑛1, a2 ↦ 𝑛2 ⟧"
          , "- λ: L_hold"
          , "  morph:"
          , "    𝑛1: $.a.p1"
          , "    𝑛2: $.a.p2"
          , "    𝑛3: $.a.a1"
          , "    𝑛4: $.a.a2"
          ]
            ++ ["    𝑛7: " <> fetch | fetching /= Fresh]
            ++ [ "  evaluate:"
               , "    𝑛5: 𝑛1"
               , "    𝑛6: 𝑛2"
               ]
            ++ ["    𝑛8: 𝑛7" | fetching /= Fresh]
            ++ [ "  𝑛: ⟦ out ↦ ⟦ "
                   <> prelude
                   <> "x ↦ "
                   <> call
                   <> "( "
                   <> first
                   <> "a ↦ 𝑛3 ).got, y ↦ "
                   <> call
                   <> "( "
                   <> second
                   <> "a ↦ 𝑛4 ).got ⟧ ⟧"
               , "- λ: L_wrap"
               , "  morph:"
               , "    𝑛1: Φ.h( a ↦ $.a ).got"
               , "  𝑛: ⟦ got ↦ 𝑛1 ⟧"
               , "- λ: L_h"
               , "  morph:"
               , "    𝑛1: " <> fetch
               , "    𝑛2: " <> field
               ]
            ++ ["    𝑛3: $.a" | direct]
            ++ [ "  evaluate:"
               , "    𝑛4: 𝑛1"
               , "  𝑛: ⟦ got ↦ ⟦ one ↦ 𝑛4, two ↦ 𝑛2 ⟧ ⟧"
               , "- λ: L_out"
               , "  morph:"
               ]
            ++ ["    𝑛1: $.a.w" | isJust wrapped]
            ++ [ "    𝑛2: $.a.x"
               , "    𝑛3: $.a.y"
               , "  𝑛: ⟦ got ↦ ⟦ x ↦ 𝑛2, y ↦ 𝑛3 ⟧ ⟧"
               , "- λ: L_fetch"
               , "  morph:"
               , "    𝑛1: Φ.p( i ↦ " <> argument <> " )"
               , "  evaluate:"
               , "    𝑛2: 𝑛1"
               , if dispatch then "  𝑛: ⟦ got ↦ 𝑛2 ⟧" else "  𝑛: 𝑛2"
               ]
      where
        call = maybe "Φ.h" (const "Φ.wrap") wrapped
        prelude = maybe "" (\arg -> "w ↦ Φ.h( a ↦ " <> arg <> " ).got, ") wrapped
        dispatch = fetching == Dispatched
        argument = case fetching of
          Fresh -> "𝜎1:λ"
          Prewarmed -> "Φ.new( x ↦ 11-:Δ ).got"
          Dispatched -> "$.i"
        fetch = if dispatch then "Φ.fetch( i ↦ 𝜎1:λ ).got" else "Φ.fetch"
        bindings = if direct then "b, a" else "a"
        first = if direct then "b ↦ 𝑛5, " else ""
        second = if direct then "b ↦ 𝑛6, " else ""
        field = if direct then "$.b" else "$.a"
        wanted =
          if direct
            then "⟦ x ↦ ⟦ one ↦ 𝜎3:λ, two ↦ 𝜎3:λ ⟧, y ↦ ⟦ one ↦ 𝜎3:λ, two ↦ 𝜎4:λ ⟧ ⟧"
            else "⟦ x ↦ ⟦ one ↦ 𝜎3:λ, two ↦ 𝜎1:λ ⟧, y ↦ ⟦ one ↦ 𝜎3:λ, two ↦ 𝜎2:λ ⟧ ⟧"
    nestedForks = do
      describe "joins nested forks on one symbol for an atom that answers anew every time it is read" $
        forM_
          [ ("comes to the inner right side when the atom answers true and then false", [True, False], (4, []))
          , ("comes to the inner left side when the atom answers true twice", [True, True], (2, []))
          ,
            ( "comes to the outer right side without reading the atom again when it answers false"
            , [False, True]
            , (3, [True])
            )
          ]
          ( \(desc, answers, expected) -> it desc $ do
              pack@SymbolPack{..} <-
                Decode.decodeFileThrow
                  "test-resources/evaluate-packs/tests-one-symbol-again-inside-a-side-it-chose.yaml"
              expr <- parseExpressionThrows' MONOFORM input
              loc <- parseExpressionThrows' MONOFORM (fromMaybe "Q" location)
              table <- withLambdasOf (T.pack symbolic) readLambdas
              joins <- newIORef Map.empty
              ctx <-
                contextOf
                  pack
                  expr
                  loc
                  table
                  ( \case
                      EvJoined _ _ _ symbol sides' _ _ -> modifyIORef' joins (Map.insert symbol sides')
                      _ -> pure ()
                  )
              (yielded -> morphed, _, _) <- morph expr emptyState ctx
              known' <- readIORef joins
              chosen known' answers morphed `shouldBe` Just expected
          )

      describe "answer symbol supply" $ do
        let setup index = do
              world <- parseExpressionThrows' MONOFORM ("⟦ λ ⤍ 𝜎" ++ show (index :: Int) ++ " ⟧")
              table <-
                withLambdasOf
                  "- λ: L_pair\n  𝑛: ⟦ a ↦ ⟦ λ ⤍ 𝜎 ⟧, b ↦ ⟦ λ ⤍ 𝜎 ⟧ ⟧\n- λ: L_one\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
                  readLambdas
              ctx <- withLambdas table <$> defaultReduceContext ExRoot
              started world ctx
              readIORef ctx._minted `shouldReturn` index
              events <- newIORef []
              let record (EvMinted _ idx _) = modifyIORef' events (idx :)
                  record _ = pure ()
                  fire name =
                    execBuildTerm
                      world
                      ctx{_saveEval = record}
                      "evaluate"
                      [ArgExpression (ExFormation [BiLambda (Function name)]), ArgExpression world]
                      substEmpty
              pure (fire, readIORef ctx._minted, reverse <$> readIORef events)
        it "refuses the next symbol after the largest one the parser accepts" $ do
          (fire, count, events) <- setup maxBound
          fire "L_one" `shouldThrow` (== Exhausted)
          count `shouldReturn` maxBound
          events `shouldReturn` []
        it "leaves the last symbol available after a request for two fails" $ do
          (fire, count, events) <- setup (maxBound - 1)
          fire "L_pair" `shouldThrow` (== Exhausted)
          count `shouldReturn` (maxBound - 1)
          events `shouldReturn` []
          TeExpression answer <- fire "L_one"
          answer `shouldBe` ExFormation [BiLambda (FnSymbol maxBound)]
          events `shouldReturn` [maxBound]
          count `shouldReturn` maxBound
    forkResults = do
      describe "fabricates a formation of two sides of different shapes" $
        it "binds the sides by the names the run gave them, not by the sides themselves" $ do
          let program = "⟦ y ↦ ⟦ c ↦ ⟦ λ ⤍ 𝜎1 ⟧, a ↦ ⟦ φ ↦ Φ.hx, ke ↦ Φ.ty ⟧, b ↦ ⟦ φ ↦ Φ.zu ⟧, λ ⤍ L_fork ⟧.ke ⟧"
          expr <- parseExpressionThrows' MONOFORM program
          table <-
            withLambdasOf
              "- λ: L_fork\n  dataize:\n    𝛿1: $.c\n  join:\n    on: 𝛿1\n    left: $.a\n    right: $.b\n    otherwise: L_join\n"
              readLambdas
          ctx <- withLambdas table <$> defaultReduceContext (ExDispatch ExRoot (AtLabel "y"))
          (yielded -> morphed, _, _) <- morph expr emptyState ctx
          sides morphed `shouldSatisfy` (\found -> length found == 2 && all named' found)

      describe "a fork whose void search was incomplete" $ do
        let at field = do
              pack <-
                Decode.decodeFileThrow
                  "test-resources/evaluate-packs/reports-an-incomplete-void-search-for-a-fork-argument.yaml"
              program <- parseExpressionThrows' MONOFORM (input pack)
              loc <- parseExpressionThrows' MONOFORM ("Φ." ++ field)
              table <- withLambdasOf (T.pack (symbolic pack)) readLambdas
              ctx <- contextOf pack program loc table (const (pure ()))
              started program ctx
              (yielded -> answer, _, _) <- morph program emptyState ctx
              pure answer
            symbolicResult (ExFormation [BiLambda (FnSymbol _)]) = True
            symbolicResult _ = False
        it "dispatches through the branch without supplying an argument" $
          at "dispatch" >>= (`shouldSatisfy` symbolicResult)
        it "reads a sibling without forcing the uncertain branch" $
          at "sibling" `shouldReturn` ExFormation [BiLambda (FnSymbol 7)]
        it "accepts a void found on one side while the other side loops" $
          at "supplied" `shouldReturn` ExFormation [BiLambda (FnSymbol 9)]
        it "answers bottom for an undeclared argument on a fully searched branch" $
          at "absent" `shouldReturn` ExTermination
        it "reports the missing argument on a copy with a known void already filled" $
          at "copied"
            `shouldThrow` ( \err ->
                              "fork attribute partly was incomplete when applying argument m"
                                `isInfixOf` show (err :: SomeException)
                          )

      it "reports an argument when the void search crossed an application to an uncertain fork" $ do
        pack <-
          Decode.decodeFileThrow
            "test-resources/evaluate-packs/reports-an-incomplete-void-search-for-a-fork-argument.yaml"
        ExFormation bindings <-
          parseExpressionThrows'
            MONOFORM
            "⟦ a ↦ ⟦ q ↦ Φ.seed( lost ↦ ⟦⟧ ) ⟧, b ↦ ⟦ q ↦ ⟦⟧ ⟧, pick ↦ ⟦ λ ⤍ L_pick, on ↦ 𝜎1:λ, left ↦ Φ.a, right ↦ Φ.b ⟧, app ↦ Φ.pick.q( n ↦ ⟦⟧ ) ⟧"
        let seed = ExFormation [BiIncomplete (AtLabel "earlier") (Function "L_fork")]
            program = ExFormation (BiTau (AtLabel "seed") seed : bindings)
        table <- withLambdasOf (T.pack (symbolic pack)) readLambdas
        ctx <- contextOf pack program (ExDispatch ExRoot (AtLabel "app")) table (const (pure ()))
        started program ctx
        morph program emptyState ctx
          `shouldThrow` ( \err ->
                            "fork attribute q was incomplete when applying argument n" `isInfixOf` show (err :: SomeException)
                        )

      it "starves when a fork revisits a dispatch cut short under a barren name" $ do
        ctx <- defaultReduceContext (ExDispatch ExRoot (AtLabel "app"))
        let left = AtLabel "left🌵"
            right = AtLabel "right🌵"
            path attr = ExDispatch (ExDispatch (ExDispatch ExXi AtRho) attr) (AtLabel "p")
            branches = [BiTau AtRho ExRoot, BiTau left (path left), BiTau right (path right)]
        name <- Sides.named ctx._sides (ExDispatch (ExFormation branches) right)
        forM_ [meta | ExMeta meta <- [name]] (Sides.barren ctx._sides)
        pick <-
          parseExpressionThrows'
            MONOFORM
            "⟦ λ ⤍ L_pick, on ↦ ⟦ λ ⤍ 𝜎2 ⟧, left ↦ ⟦ a ↦ Φ.atom.f, z ↦ ⟦ φ ↦ ⟦ λ ⤍ 𝜎4 ⟧ ⟧ ⟧, right ↦ ⟦ a ↦ ⟦⟧, z ↦ ⟦ φ ↦ ⟦ λ ⤍ 𝜎6 ⟧ ⟧ ⟧ ⟧"
        app <- parseExpressionThrows' MONOFORM "Φ.pick.z.φ"
        let program =
              ExFormation
                [ BiTau left (ExFormation [BiTau (AtLabel "p") name])
                , BiTau (AtLabel "atom") (ExFormation (BiLambda (Function "L_fork") : branches))
                , BiTau (AtLabel "pick") pick
                , BiTau (AtLabel "app") app
                ]
        table <-
          withLambdasOf
            "- λ: L_pick\n  dataize:\n    𝛿1: $.on\n  join:\n    on: 𝛿1\n    left: $.left\n    right: $.right\n    otherwise: L_fork\n"
            readLambdas
        morph program emptyState (withLambdas table ctx{_steps = Steps 7 0})
          `shouldThrow` (\e -> "--max-steps=7" `isInfixOf` show (e :: SomeException))

datumRenaming :: Spec
datumRenaming =
  describe "renaming a symbol that stands for a datum" $ do
    let program =
          "⟦ add(x) ↦ ⟦ λ ⤍ L_add ⟧, h(c) ↦ ⟦ λ ⤍ L_h ⟧, go ↦ ⟦ λ ⤍ L_hold, p ↦ Φ.add( x ↦ ⟦ Δ ⤍ 01- ⟧ ), k1 ↦ Φ.h( c ↦ Φ.add( x ↦ ⟦ Δ ⤍ 01- ⟧ ) ), k2 ↦ Φ.h( c ↦ Φ.add( x ↦ ⟦ Δ ⤍ 02- ⟧ ) ) ⟧, app ↦ Φ.go.out ⟧"
        rules =
          "- λ: L_add\n  dataize:\n    𝛿1: $.x\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n- λ: L_h\n  morph:\n    𝑛1: $.c\n  symbolize:\n    𝑛2: 𝑛1\n  𝑛: ⟦ got ↦ Φ.add( x ↦ 𝑛2 ) ⟧\n- λ: L_hold\n  dataize:\n    𝛿1: $.p\n  morph:\n    𝑛1: $.k1.got\n    𝑛2: $.k2.got\n  evaluate:\n    𝑛3: 𝑛1\n    𝑛4: 𝑛2\n  𝑛: ⟦ out ↦ ⟦ x ↦ 𝑛3, y ↦ 𝑛4 ⟧ ⟧\n"
        check acyclic' source = do
          expr <- parseExpressionThrows' MONOFORM source
          table <- withLambdasOf rules readLambdas
          cells <- memoized acyclic'
          facts <- factual acyclic'
          ctx <- defaultReduceContext (ExDispatch ExRoot (AtLabel "app"))
          let actual = ctx{_symbolic = table, _acyclic = acyclic', _memo = cells, _facts = Just facts}
          started expr actual
          (yielded -> morphed, _, _) <- morph expr emptyState actual
          case morphed of
            ExFormation bds -> case [idx | BiTau attr value <- bds, attr `elem` [AtLabel "x", AtLabel "y"], Just idx <- [denoted value]] of
              [left, right] -> pure (left == right)
              _ -> expectationFailure ("Expected two symbols: " <> printExpression morphed) >> pure False
            _ -> expectationFailure ("Expected a formation: " <> printExpression morphed) >> pure False
    it "keeps answers on different data distinct without renaming" $
      check False program `shouldReturn` False
    it "keeps answers on different data distinct with renaming" $
      check True program `shouldReturn` False
    it "still shares an answer when both data are equal" $
      check True (T.unpack (T.replace "02-" "01-" (T.pack program))) `shouldReturn` True

escapedVoids :: Spec
escapedVoids =
  describe "names a void in an object handed over after losing an attribute" $
    forM_ [False, True] $ \cheat' -> do
      let check title = it (title <> ", cheat=" <> show cheat')
          both object = emptied cheat' False shed "𝑛2.cant" (direct object) [True, False]
      check "names two voids with equal retained attributes" $ both "Φ"
      check "names two voids with unequal retained attributes" $ both "Φ.done"
      check "keeps the whole answer given first" $ separate cheat' "⟦ cant ↦ ∅, i ↦ Φ ⟧" [True, False]
      check "keeps two different sources of equal answers" $
        separate cheat' "⟦ cant ↦ ∅, i ↦ Φ, z ↦ ξ ⟧.z" [True, False]
      check "forces equal arguments from distinct whole objects" $ postponed cheat' "z" [True, False]
      check "forces two copies of one argument" $ postponed cheat' "b" [True]
      check "reads the same source twice" $ emptied cheat' False shed "𝑛2.cant" "𝑛2.cant" [True]
      check "keeps two whole objects independent" $
        emptied cheat' False "⟦ cant ↦ ∅, i ↦ Φ ⟧" "𝑛2.cant" (direct "Φ.done") [False, False]
      check "retains the source across binding orders" $
        emptied cheat' False "⟦ b ↦ ξ, i ↦ Φ, cant ↦ ∅ ⟧.b" "𝑛2.cant" (direct "Φ") [True, False]
      check "fills a retained void" $
        emptied cheat' False "⟦ cant ↦ ∅, i ↦ ∅, b ↦ ξ ⟧.b" "𝑛2( i ↦ Φ ).cant" (direct "Φ") [True, False]
      check "remembers the first of two lost attributes" $
        emptied cheat' False "⟦ cant ↦ ∅, i ↦ Φ, b ↦ ξ, c ↦ ξ ⟧.b" "𝑛2.c.cant" (direct "Φ") [False, True]
      check "recalls an acyclic answer" $ emptied cheat' True shed "𝑛4.cant" (direct "Φ") [True, False]
  where
    program more =
      "⟦ done ↦ ⟦⟧, pair(l,r) ↦ ⟦ λ ⤍ L_pair ⟧, app ↦ ⟦ b ↦ ⟦ λ ⤍ L_next, o ↦ ⟦ λ ⤍ L_give ⟧"
        <> more
        <> " ⟧, λ ⤍ L_hold ⟧.φ ⟧"
    rules give steps left right =
      T.unlines
        ( [ "- λ: L_hold"
          , "  morph:"
          , "    𝑛1: $.b"
          , "  evaluate:"
          , "    𝑛3: 𝑛1"
          , "  𝑛: ⟦ φ ↦ 𝑛1 ⟧"
          , "- λ: L_give"
          , "  𝑛: \"" <> give <> "\""
          , "- λ: L_next"
          , "  morph:"
          , "    𝑛5: $.o"
          ]
            ++ steps
            ++ ["  𝑛: Φ.pair( l ↦ " <> left <> ", r ↦ " <> right <> " )"]
        )
    shed = "⟦ cant ↦ ∅, i ↦ Φ, b ↦ ξ ⟧.b"
    direct object = "⟦ cant ↦ ∅, i ↦ " <> object <> " ⟧.cant"
    emptied cheat' recall give left right =
      let steps = ["  evaluate:", "    𝑛2: 𝑛5"] ++ ["    𝑛4: 𝑛5" | recall]
       in observed cheat' recall (program "") (rules give steps left right)
    separate cheat' other =
      let steps = ["    𝑛6: $.q", "  evaluate:", "    𝑛2: 𝑛6", "    𝑛4: 𝑛5"]
          entries = rules shed steps "𝑛4.cant" "𝑛2.cant" <> "- λ: L_more\n  𝑛: \"" <> other <> "\"\n"
       in observed cheat' False (program ", q ↦ ⟦ λ ⤍ L_more ⟧") entries
    postponed cheat' attr =
      let world =
            "⟦ done ↦ ⟦⟧, keep(v,w) ↦ ⟦ λ ⤍ L_keep ⟧, pick(p,q) ↦ ⟦ φ ↦ Φ.done, go ↦ Φ.keep( v ↦ ξ.p, w ↦ ξ.q ) ⟧, app ↦ ⟦ b ↦ ⟦ λ ⤍ L_first ⟧, λ ⤍ L_hold ⟧.φ ⟧"
          argument key = "⟦ cant ↦ ∅, i ↦ ⟦ y ↦ ⟦ ρ ↦ ⟦⟧ ⟧ ⟧.y, " <> key <> " ↦ ξ.cant ⟧." <> key
          entries =
            T.unlines
              [ "- λ: L_hold"
              , "  morph:"
              , "    𝑛1: $.b"
              , "  evaluate:"
              , "    𝑛2: 𝑛1"
              , "    𝑛3: 𝑛2"
              , "  𝑛: ⟦ φ ↦ 𝑛1 ⟧"
              , "- λ: L_first"
              , "  𝑛: \"Φ.pick( p ↦ " <> argument "b" <> ", q ↦ " <> argument attr <> " ).go\""
              , "- λ: L_keep"
              , "  morph:"
              , "    𝑛1: $.v"
              , "    𝑛2: $.w"
              , "  𝑛: ⟦ φ ↦ 𝑛1 ⟧"
              ]
       in observed cheat' False world entries
    observed cheat' recall world entries expected = do
      expr <- parseExpressionThrows' MONOFORM world
      table <- withLambdasOf entries readLambdas
      facts <- factual recall
      memo <- memoized recall
      events <- newIORef []
      recalls <- newIORef []
      base <- defaultReduceContext (ExDispatch ExRoot (AtLabel "app"))
      let record (EvEmptied _ name source) = modifyIORef' events ((name, source) :)
          record (EvRecalled _ (ExFormation [BiLambda (Function "L_give")]) answer) = modifyIORef' recalls (answer :)
          record _ = pure ()
          ctx =
            base
              { _symbolic = table
              , _facts = Just facts
              , _acyclic = recall
              , _memo = memo
              , _saveEval = record
              , _engine = if cheat' then Engine.cheat base._engine else base._engine
              }
      started expr ctx
      _ <- morph expr emptyState ctx
      found <- reverse <$> readIORef events
      when recall ((length <$> readIORef recalls) `shouldReturn` 1)
      length found `shouldBe` length expected
      length (nub (map fst found)) `shouldBe` length expected
      map (shedSource . snd) found `shouldBe` expected
      forM_ found $ \(_, source) -> show source `shouldNotSatisfy` isInfixOf "n·∅"
    shedSource (ExDispatch (ExFormation bds) (AtLabel "cant")) = Just (AtLabel "b") `elem` map attributeFromBinding bds
    shedSource _ = False

symbolicEvaluation :: Spec
symbolicEvaluation = do
  describe "evaluate with the λ functions of '--symbolic'" $ do
    let resources = "test-resources/evaluate-packs"
    packs <- runIO (allPathsIn resources)
    forM_ packs (\pth -> it (makeRelative resources pth) (testSymbols pth))

  describe
    "evaluate with the λ functions of '--symbolic' over the bindings of every formation reversed"
    $ do
      let resources = "test-resources/evaluate-packs"
      packs <- runIO (allPathsIn resources)
      forM_ packs (\pth -> it (makeRelative resources pth) (testReversed pth))

  describe "evaluate with the λ functions of '--symbolic' into the XML protocol" $ do
    let resources = "test-resources/evaluate-packs"
    packs <- runIO (allPathsIn resources >>= filterM (fmap (isJust . markup) . Decode.decodeFileThrow))
    forM_ packs (\pth -> it (makeRelative resources pth) (testMarkup pth))

  describe "evaluate with the λ functions of '--symbolic' into the terse minutes" $ do
    let resources = "test-resources/evaluate-packs"
    packs <- runIO (allPathsIn resources >>= filterM (fmap (isJust . terse) . Decode.decodeFileThrow))
    forM_ packs (\pth -> it (makeRelative resources pth) (testTerse pth))

  describe "defines every symbol the terse minutes of a pack mention" $ do
    let resources = "test-resources/evaluate-packs"
    packs <- runIO (allPathsIn resources)
    forM_ packs (\pth -> it (makeRelative resources pth) (testDefined pth))

  describe "recalls only what the protocol of a pack remembered above" $ do
    let resources = "test-resources/evaluate-packs"
    packs <- runIO (allPathsIn resources)
    forM_ packs (\pth -> it (makeRelative resources pth) (testRecalls pth))

recalledFacts :: Spec
recalledFacts = do
  describe "recalls only a fact remembered above, baring a faded name only where listed" $ do
    let faded :: [((String, String), (String, String))]
        faded = [(("𝑛·1·10", "𝑛·1·8( f ↦ 𝑛·1·9, g ↦ 𝑛·1·2 )"), ("𝑛·1·10", "𝑛·1·8( f ↦ 𝑛·1·9, g ↦ ⊥ )"))]
        protocol :: String -> [String]
        protocol recalled =
          [ "emptied 𝑛·1·2 ≔ 𝑛·1·1.cant( x ↦ 0D-:Δ )  # ⊥"
          , "remembered 𝑛·1·10 ≡ 𝑛·1·8( f ↦ 𝑛·1·9, g ↦ 𝑛·1·2 )"
          , "emptied 𝑛·1·12 ≔ 𝑛·1·1.wont( x ↦ 0D-:Δ )  # ⊥"
          , recalled
          ]
    it "accepts the listed faded void name written bare, every other name standing" $
      orphanedRecalls faded (protocol "recalled 𝑛·1·10 ⇒ 𝑛·1·8( f ↦ 𝑛·1·9, g ↦ ⊥ )") `shouldBe` []
    it "accepts the remembered line repeated unchanged" $
      orphanedRecalls [] (protocol "recalled 𝑛·1·10 ⇒ 𝑛·1·8( f ↦ 𝑛·1·9, g ↦ 𝑛·1·2 )") `shouldBe` []
    it "rejects the faded void name written bare where it is not listed" $
      orphanedRecalls [] (protocol "recalled 𝑛·1·10 ⇒ 𝑛·1·8( f ↦ 𝑛·1·9, g ↦ ⊥ )")
        `shouldBe` ["recalled 𝑛·1·10 ⇒ 𝑛·1·8( f ↦ 𝑛·1·9, g ↦ ⊥ )"]
    it "rejects baring a name beside the listed faded one" $
      orphanedRecalls faded (protocol "recalled 𝑛·1·10 ⇒ 𝑛·1·8( f ↦ ⊥, g ↦ ⊥ )")
        `shouldBe` ["recalled 𝑛·1·10 ⇒ 𝑛·1·8( f ↦ ⊥, g ↦ ⊥ )"]
    it "rejects baring the name of the call itself" $
      orphanedRecalls faded (protocol "recalled 𝑛·1·10 ⇒ ⊥( f ↦ 𝑛·1·9, g ↦ ⊥ )")
        `shouldBe` ["recalled 𝑛·1·10 ⇒ ⊥( f ↦ 𝑛·1·9, g ↦ ⊥ )"]
    it "rejects changing another name beside the faded one" $
      orphanedRecalls faded (protocol "recalled 𝑛·1·10 ⇒ 𝑛·1·8( f ↦ 𝑛·1·7, g ↦ ⊥ )")
        `shouldBe` ["recalled 𝑛·1·10 ⇒ 𝑛·1·8( f ↦ 𝑛·1·7, g ↦ ⊥ )"]
    it "rejects naming the other void in place of the faded one" $
      orphanedRecalls faded (protocol "recalled 𝑛·1·10 ⇒ 𝑛·1·8( f ↦ 𝑛·1·9, g ↦ 𝑛·1·12 )")
        `shouldBe` ["recalled 𝑛·1·10 ⇒ 𝑛·1·8( f ↦ 𝑛·1·9, g ↦ 𝑛·1·12 )"]
    it "rejects baring a longer name the faded one only prefixes" $
      orphanedRecalls
        [(("𝑛·1·10", "𝑛·1·8( g ↦ 𝑛·1·2 )"), ("𝑛·1·10", "𝑛·1·8( g ↦ ⊥ )"))]
        [ "emptied 𝑛·1·2 ≔ 𝑛·1·1.cant( x ↦ 0D-:Δ )  # ⊥"
        , "remembered 𝑛·1·10 ≡ 𝑛·1·8( g ↦ 𝑛·1·20 )"
        , "emptied 𝑛·1·12 ≔ 𝑛·1·1.wont( x ↦ 0D-:Δ )  # ⊥"
        , "recalled 𝑛·1·10 ⇒ 𝑛·1·8( g ↦ ⊥ )"
        ]
        `shouldBe` ["recalled 𝑛·1·10 ⇒ 𝑛·1·8( g ↦ ⊥ )"]
    it "accepts a listed faded name though no void was emptied since it was remembered" $
      orphanedRecalls
        [(("𝑛·1·5", "𝑛·1·3( f ↦ Φ.wrap( w ↦ 𝑛·0·2 ) )"), ("𝑛·1·5", "𝑛·1·3( f ↦ Φ.wrap( w ↦ ⊥ ) )"))]
        [ "emptied 𝑛·0·2 ≔ 𝑛·0·1.cant  # ⊥"
        , "emptied 𝑛·0·3 ≔ 𝑛·0·1.wont  # ⊥"
        , "remembered 𝑛·1·5 ≡ 𝑛·1·3( f ↦ Φ.wrap( w ↦ 𝑛·0·2 ) )"
        , "recalled 𝑛·1·5 ⇒ 𝑛·1·3( f ↦ Φ.wrap( w ↦ ⊥ ) )"
        ]
        `shouldBe` []
    it "rejects baring two names though another void was emptied since they were remembered" $
      orphanedRecalls
        []
        [ "emptied 𝑛·1·2 ≔ 𝑛·1·1.cant  # ⊥"
        , "emptied 𝑛·1·3 ≔ 𝑛·1·1.wont  # ⊥"
        , "remembered 𝑛·1·10 ≡ 𝑛·1·8( g ↦ 𝑛·1·2, h ↦ 𝑛·1·3 )"
        , "emptied 𝑛·1·12 ≔ 𝑛·1·11.other  # ⊥"
        , "recalled 𝑛·1·10 ⇒ 𝑛·1·8( g ↦ ⊥, h ↦ ⊥ )"
        ]
        `shouldBe` ["recalled 𝑛·1·10 ⇒ 𝑛·1·8( g ↦ ⊥, h ↦ ⊥ )"]
    it "rejects a listed faded line whose remembered fact above is another one" $
      orphanedRecalls
        faded
        [ "remembered 𝑛·1·10 ≡ 𝑛·1·8( f ↦ 𝑛·1·9, g ↦ 𝑛·1·3 )"
        , "recalled 𝑛·1·10 ⇒ 𝑛·1·8( f ↦ 𝑛·1·9, g ↦ ⊥ )"
        ]
        `shouldBe` ["recalled 𝑛·1·10 ⇒ 𝑛·1·8( f ↦ 𝑛·1·9, g ↦ ⊥ )"]

  describe "names only what a shared record of the protocol of a pack defined above" $ do
    let resources = "test-resources/evaluate-packs"
    packs <- runIO (allPathsIn resources)
    forM_ packs (\pth -> it (makeRelative resources pth) (testShares pth))

termEvaluation :: Lambdas -> Spec
termEvaluation known =
  describe "execBuildTerm 'evaluate'" $ do
    let univ = ExFormation []
        runEvaluate args = do
          ctx <- withLambdas known <$> defaultReduceContext ExRoot
          execBuildTerm univ ctx "evaluate" args substEmpty
    forM_
      [
        ( "the first argument is not a formation"
        , [ArgExpression ExRoot, ArgExpression univ]
        , "Function evaluate() expects a formation"
        )
      ,
        ( "not given exactly two expression arguments"
        , [ArgExpression univ]
        , "requires exactly 2 expression arguments"
        )
      ]
      ( \(desc, args, message) ->
          it ("throws when " ++ desc) $
            runEvaluate args `shouldThrow` (\e -> message `isInfixOf` show (e :: SomeException))
      )

    it "gets stuck on a λ naming a symbol, instead of refusing the formation" $ do
      (_, written) <- recorded $ \record -> do
        ctx <- withLambdas known <$> defaultReduceContext ExRoot
        let stuck = ctx{_saveEval = record}
            fire =
              execBuildTerm
                univ
                stuck
                "evaluate"
                [ArgExpression (ExFormation [BiLambda (FnSymbol 1)]), ArgExpression univ]
                substEmpty
        fire
          `shouldThrow` (\e -> "No entry of --symbolic answers the λ function '𝜎1'" `isInfixOf` show (e :: SomeException))
      written `shouldBe` "  opaque 𝜎1  # 𝕄(𝜎1:λ)\n"

    it "throws when the formation carries more than one λ binding" $
      runEvaluate
        [ ArgExpression (ExFormation [BiLambda (Function "L_one"), BiLambda (Function "L_two")])
        , ArgExpression univ
        ]
        `shouldThrow` (\e -> "Duplicated attribute 'λ'" `isInfixOf` show (e :: SomeException))

    forM_
      [ ("carries no binding at all", ExFormation [])
      , ("carries bindings but none of them a λ", ExFormation [BiVoid AtRho])
      ,
        ( "decorates another object instead of firing a λ"
        , ExFormation [BiTau AtPhi (ExDispatch ExRoot (AtLabel "bool"))]
        )
      ]
      ( \(desc, form) ->
          it ("answers unchanged a formation that " ++ desc) $ do
            answered <- runEvaluate [ArgExpression form, ArgExpression univ]
            case answered of
              TeExpression expr -> expr `shouldBe` form
              _ -> expectationFailure "expected TeExpression"
      )
    it "evaluates a λ-bearing formation to the answer of its entry, normalized" $ do
      let form = ExFormation [BiLambda (Function "L_answer"), BiTau AtRho (ExFormation [BiDelta (BtOne "00")])]
      answered <- withLambdasOf "- λ: L_answer\n  𝑛: ⟦ Δ ⤍ FF- ⟧\n" readLambdas
      ctx <- withLambdas answered <$> defaultReduceContext ExRoot
      result <- execBuildTerm univ ctx "evaluate" [ArgExpression form, ArgExpression univ] substEmpty
      case result of
        TeExpression expr -> expr `shouldBe` ExFormation [BiDelta (BtOne "FF")]
        _ -> expectationFailure "expected TeExpression"

evaluationLimits :: Spec
evaluationLimits = do
  describe "stops a line by the clock of --max-seconds" $
    it "fails a rewrite line that outlasts the deadline" $ do
      let grown :: Int -> Int -> Expression
          grown 0 leaf = ExDispatch ExRoot (AtLabel (T.pack ("ly" <> show leaf)))
          grown depth leaf =
            ExFormation
              [ BiTau (AtLabel "lo") (grown (depth - 1) (2 * leaf))
              , BiTau (AtLabel "hi") (grown (depth - 1) (2 * leaf + 1))
              ]
          wide = grown 16 1
          program =
            ExFormation
              [ BiTau
                  (AtLabel "y")
                  (ExDispatch (ExFormation [BiTau (AtLabel "x") wide, BiLambda (Function "L_wide")]) AtPhi)
              ]
      table <-
        withLambdasOf
          ( "- λ: L_wide\n  morph:\n    𝑛1: $.x\n  rewrite:\n    𝑛2:\n      of: 𝑛1\n      rules:\n"
              <> T.concat
                ( map
                    ( \idx ->
                        "        - name: never" <> T.pack (show idx) <> "\n          pattern: 𝑒1.qz\n          result: 𝑒1\n"
                    )
                    [1 .. 2000 :: Int]
                )
              <> "  𝑛: 𝑛2\n"
          )
          readLambdas
      due <- (+ 0.2) <$> getMonotonicTime
      ctx <- withLambdas table <$> defaultReduceContext (ExDispatch ExRoot (AtLabel "y"))
      timeout 10000000 (morph program emptyState ctx{_deadline = Just (Deadline (Duration "37" 37) due)})
        `shouldThrow` (\e -> "--max-seconds=37" `isInfixOf` show (e :: SomeException))

  describe "joining a branch still waiting for n" $ do
    let program vacancy application binding =
          "⟦ in ↦ ⟦ λ ⤍ L_fork, on🌵 ↦ ⟦ λ ⤍ 𝜎1 ⟧, left🌵 ↦ ⟦ p ↦ ⟦ n ↦ ∅"
            <> vacancy
            <> ", k ↦ ⟦ φ ↦ ⟦ λ ⤍ 𝜎2 ⟧ ⟧ ⟧ ⟧, right🌵 ↦ ⟦ p ↦ ⟦ n ↦ ∅"
            <> vacancy
            <> ", k ↦ ⟦ φ ↦ ⟦ λ ⤍ 𝜎3 ⟧ ⟧, w ↦ ⟦⟧ ⟧ ⟧ ⟧, out ↦ ⟦ λ ⤍ L_fork, on🌵 ↦ ⟦ λ ⤍ 𝜎4 ⟧, left🌵 ↦ Φ.in.p"
            <> application
            <> ", right🌵 ↦ ⟦ n ↦ ∅"
            <> binding
            <> ", k ↦ ⟦ φ ↦ ⟦ λ ⤍ 𝜎5 ⟧ ⟧, z ↦ ⟦⟧ ⟧ ⟧, app ↦ Φ.out.k.φ ⟧"
        rules =
          "- λ: L_fork\n  dataize:\n    𝛿1: $.on🌵\n  morph:\n    𝑛1: $.left🌵\n    𝑛2: $.right🌵\n  evaluate:\n    𝑛3: 𝑛1\n    𝑛4: 𝑛2\n  join:\n    'on': 𝛿1\n    left: 𝑛3\n    right: 𝑛4\n    otherwise: L_fork\n"
        original = program "" "" ""
        partial = program ", m ↦ ∅" "(m ↦ ⟦⟧)" ", m ↦ ⟦⟧"
        check acyclic source entries = do
          expr <- parseExpressionThrows' MONOFORM source
          table <- withLambdasOf entries readLambdas
          ctx <- withLambdas table <$> defaultReduceContext (ExDispatch ExRoot (AtLabel "app"))
          started expr ctx
          (yielded -> morphed, _, _) <- morph expr emptyState ctx{_acyclic = acyclic}
          morphed `shouldBe` ExFormation [BiLambda (FnSymbol 7)]
    it "keeps the argument void until the outer join" $
      check False original rules
    it "recognizes a branch made by another fallback" $
      check
        False
        (T.unpack (T.replace "in ↦ ⟦ λ ⤍ L_fork" "in ↦ ⟦ λ ⤍ L_inner" (T.pack original)))
        (rules <> T.replace "L_fork" "L_inner" rules)
    it "keeps the remaining void after applying one argument" $
      check False partial rules
    it "keeps the remaining void after applying one argument in acyclic mode" $
      check True partial rules
