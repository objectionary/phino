{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module EvaluateSpec (spec) where

import AST
import CLI.Helpers (started)
import Control.Applicative ((<|>))
import Control.Exception (SomeException, try)
import Control.Monad
import Data.Aeson (FromJSON (parseJSON), camelTo2, defaultOptions, fieldLabelModifier, genericParseJSON)
import Data.Char (isDigit)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf, nub, partition, stripPrefix)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Text qualified as T
import Data.Time (getZonedTime)
import Data.Yaml qualified as Decode
import Deps (Duration (..), Evaluation (EvHeader, EvJoined, EvRun), Header (Header), Judgment (Morphing), SaveEvalFunc, Term (TeExpression), World (World))
import Encoding (Encoding (UNICODE))
import Engine qualified
import Files (allPathsIn)
import Fixtures (defaultReduceContext, fixtureLambdas, recorded, recorded', recordedTerse, recordedXml, withLambdas, withLambdasOf)
import GHC.Clock (getMonotonicTime)
import GHC.Generics (Generic)
import Grown (reversed)
import Lambdas (Lambdas, readLambdas)
import Lining (LineFormat (SINGLELINE))
import Locator (locatedExpression)
import Margin (defaultMargin)
import Matcher (substEmpty)
import Morph (Deadline (..), ReduceContext (..), Steps (..), emptyState, execBuildTerm, factual, memoized, morph, tallied)
import Parser (Form (MONOFORM), parseExpressionThrows')
import Printer (printExpression, printExpression', printExpressionHidingRho')
import Sugar (SugarType (SWEET))
import System.FilePath (makeRelative)
import System.Timeout (timeout)
import Tau (seedTaus)
import Test.Hspec
import Yaml (ExtraArgument (..))

data SymbolPack = SymbolPack
  { symbolic :: String
  , location :: Maybe String
  , input :: String
  , partial :: Maybe Bool
  , acyclic :: Maybe Bool
  , loops :: Maybe Int
  , steps :: Maybe Int
  , firings :: Maybe Int
  , protocol :: String
  , markup :: Maybe String
  , terse :: Maybe String
  , result :: Maybe String
  , fails :: Maybe String
  , hideRho :: Maybe Bool
  , cheat :: Maybe Bool
  }
  deriving (Generic, Show)

instance FromJSON SymbolPack where
  parseJSON = genericParseJSON defaultOptions{fieldLabelModifier = camelTo2 '-'}

testSymbols :: FilePath -> Expectation
testSymbols pth = do
  pack@SymbolPack{..} <- Decode.decodeFileThrow pth
  expr <- parseExpressionThrows' MONOFORM input
  seedTaus expr
  loc <- parseExpressionThrows' MONOFORM (fromMaybe "Q" location)
  let hidden = hideRho /= Just False
  withLambdasOf (T.pack symbolic) $ \file -> do
    known <- readLambdas file
    (_, written) <- recorded' hidden $ \record -> do
      ctx <- contextOf pack loc known record
      record (EvRun Morphing (T.pack (printExpression loc)))
      started expr ctx
      case fails of
        Just message ->
          morph expr emptyState ctx `shouldThrow` (\err -> message `isInfixOf` show (err :: SomeException))
        Nothing -> do
          (morphed, _, _) <- morph expr emptyState ctx
          forM_ result $ \res -> do
            expected <- parseExpressionThrows' MONOFORM res
            spelled hidden morphed `shouldBe` spelled False expected
    written `shouldBe` protocol
  where
    spelled :: Bool -> Expression -> String
    spelled hidden term =
      (if hidden then printExpressionHidingRho' else printExpression') term (SWEET, UNICODE, SINGLELINE, defaultMargin)

testMarkup :: FilePath -> Expectation
testMarkup pth = do
  pack@SymbolPack{..} <- Decode.decodeFileThrow pth
  expr <- parseExpressionThrows' MONOFORM input
  seedTaus expr
  loc <- parseExpressionThrows' MONOFORM (fromMaybe "Q" location)
  withLambdasOf (T.pack symbolic) $ \file -> do
    known <- readLambdas file
    (_, written) <- recordedXml $ \record -> do
      ctx <- contextOf pack loc known record
      record (EvRun Morphing (T.pack (printExpression loc)))
      started expr ctx
      morph expr emptyState ctx
    written `shouldBe` fromMaybe "" markup

tersely :: FilePath -> IO (SymbolPack, Expression, String)
tersely pth = do
  pack@SymbolPack{..} <- Decode.decodeFileThrow pth
  expr <- parseExpressionThrows' MONOFORM input
  seedTaus expr
  loc <- parseExpressionThrows' MONOFORM (fromMaybe "Q" location)
  withLambdasOf (T.pack symbolic) $ \file -> do
    known <- readLambdas file
    now <- getZonedTime
    (_, written) <- recordedTerse $ \record -> do
      ctx <- contextOf pack loc known record
      record . EvHeader (Header "0.0.183" Nothing now ["morph"] (World Nothing 1 1 1 1) Nothing) loc =<< locatedExpression loc expr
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
        reduced term = seedTaus term >> fst <$> recorded' True (contextOf pack loc known >=> (\ctx -> started term ctx >> (\(morphed, _, _) -> morphed) <$> morph term emptyState ctx))
    case fails of
      Just message -> reduced (reversed expr) `shouldThrow` (\err -> message `isInfixOf` show (err :: SomeException))
      Nothing -> do
        straight <- reduced expr
        reduced (reversed expr) `shouldReturnAlike` straight
  where
    shouldReturnAlike :: IO Expression -> Expression -> Expectation
    shouldReturnAlike action expected = action >>= (`shouldSatisfy` alike expected)

contextOf :: SymbolPack -> Expression -> Lambdas -> SaveEvalFunc -> IO ReduceContext
contextOf SymbolPack{..} loc known record = do
  cells <- memoized (acyclic == Just True)
  facts <- factual (acyclic == Just True)
  tally <- tallied firings
  base <- defaultReduceContext loc
  pure
    base
      { _partial = partial == Just True
      , _acyclic = acyclic == Just True
      , _maxLoops = fromMaybe 0 loops
      , _memo = cells
      , _facts = Just facts
      , _steps = Steps (fromMaybe 250 steps) 0
      , _tally = tally
      , _symbolic = known
      , _saveEval = record
      , _opened = Just (1, Morphing, loc)
      , _engine = if cheat == Just True then Engine.cheat base._engine else base._engine
      }

testRecalls :: FilePath -> Expectation
testRecalls pth = do
  pack <- Decode.decodeFileThrow pth
  orphanedRecalls (map (dropWhile (== ' ')) (lines (protocol (pack :: SymbolPack)))) `shouldBe` []

orphanedRecalls :: [String] -> [String]
orphanedRecalls protocolLines = orphans protocolLines [] []
  where
    orphans :: [String] -> [(String, String, [String])] -> [String] -> [String]
    orphans [] _ _ = []
    orphans (line : rest) facts voids = case (T.stripPrefix "remembered " (T.pack line) <|> T.stripPrefix "memoized " (T.pack line) <|> T.stripPrefix "renamed " (T.pack line), T.stripPrefix "recalled " (T.pack line)) of
      (Just fact, _) -> orphans rest ([(left, right, voids) | arrow <- [" ≡ ", " ⇛ "], arrow `T.isInfixOf` fact, let (left, right) = paired arrow (fst (T.breakOn "  # " fact))] ++ facts) voids
      (_, Just recall)
        | any (told voids (paired " ⇒ " recall)) facts -> orphans rest facts voids
        | otherwise -> line : orphans rest facts voids
      _ -> orphans rest (applied line rest voids ++ facts) (emptied line ++ voids)
    applied :: String -> [String] -> [String] -> [(String, String, [String])]
    applied line (next : _) voids
      | " ≔ " `T.isInfixOf` T.pack line && " ≔ " `T.isInfixOf` T.pack next = [(named line, named next, voids)]
    applied _ _ _ = []
    emptied :: String -> [String]
    emptied line = [named (T.unpack rest) | Just rest <- [T.stripPrefix "emptied " (T.pack line)]]
    named :: String -> String
    named = T.unpack . fst . T.breakOn " ≔ " . T.pack
    paired :: T.Text -> T.Text -> (String, String)
    paired arrow text = let (left, right) = T.breakOn arrow text in (T.unpack left, T.unpack (T.drop (T.length arrow) right))
    told :: [String] -> (String, String) -> (String, String, [String]) -> Bool
    told voids (left, right) (left', right', voids') = left == left' && bared faded right' right
      where
        faded :: [String]
        faded = if any (`notElem` voids') voids then voids' else []
    bared :: [String] -> String -> String -> Bool
    bared faded remembered recalled
      | Just rest <- fadedRest, Just rest' <- stripPrefix "⊥" recalled = bared faded rest rest'
      | (char : rest) <- remembered, (char' : rest') <- recalled = char == char' && bared faded rest rest'
      | otherwise = null remembered && null recalled
      where
        fadedRest :: Maybe String
        fadedRest = listToMaybe [drop (length name) remembered | name <- faded, name `isPrefixOf` remembered, boundary (drop (length name) remembered)]
        boundary :: String -> Bool
        boundary [] = True
        boundary (char : _) = not (isDigit char || char == '·')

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

  describe "evaluate with the λ functions of '--symbolic'" $ do
    let resources = "test-resources/evaluate-packs"
    packs <- runIO (allPathsIn resources)
    forM_ packs (\pth -> it (makeRelative resources pth) (testSymbols pth))

  describe "evaluate with the λ functions of '--symbolic' over the bindings of every formation reversed" $ do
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

  describe "lets a recalled line bare only a void name that faded since it was remembered" $ do
    let protocol :: String -> [String]
        protocol recalled =
          [ "emptied 𝑛·1·2 ≔ 𝑛·1·1.cant( x ↦ 0D-:Δ )  # ⊥"
          , "remembered 𝑛·1·10 ≡ 𝑛·1·8( f ↦ 𝑛·1·9, g ↦ 𝑛·1·2 )"
          , "emptied 𝑛·1·12 ≔ 𝑛·1·1.wont( x ↦ 0D-:Δ )  # ⊥"
          , recalled
          ]
    it "accepts the faded void name written bare, every other name standing" $
      orphanedRecalls (protocol "recalled 𝑛·1·10 ⇒ 𝑛·1·8( f ↦ 𝑛·1·9, g ↦ ⊥ )") `shouldBe` []
    it "accepts the remembered line repeated unchanged" $
      orphanedRecalls (protocol "recalled 𝑛·1·10 ⇒ 𝑛·1·8( f ↦ 𝑛·1·9, g ↦ 𝑛·1·2 )") `shouldBe` []
    it "rejects baring a name that no emptied line named" $
      orphanedRecalls (protocol "recalled 𝑛·1·10 ⇒ 𝑛·1·8( f ↦ ⊥, g ↦ ⊥ )")
        `shouldBe` ["recalled 𝑛·1·10 ⇒ 𝑛·1·8( f ↦ ⊥, g ↦ ⊥ )"]
    it "rejects baring the name of the call itself" $
      orphanedRecalls (protocol "recalled 𝑛·1·10 ⇒ ⊥( f ↦ 𝑛·1·9, g ↦ ⊥ )")
        `shouldBe` ["recalled 𝑛·1·10 ⇒ ⊥( f ↦ 𝑛·1·9, g ↦ ⊥ )"]
    it "rejects changing another name beside the faded one" $
      orphanedRecalls (protocol "recalled 𝑛·1·10 ⇒ 𝑛·1·8( f ↦ 𝑛·1·7, g ↦ ⊥ )")
        `shouldBe` ["recalled 𝑛·1·10 ⇒ 𝑛·1·8( f ↦ 𝑛·1·7, g ↦ ⊥ )"]
    it "rejects naming the other void in place of the faded one" $
      orphanedRecalls (protocol "recalled 𝑛·1·10 ⇒ 𝑛·1·8( f ↦ 𝑛·1·9, g ↦ 𝑛·1·12 )")
        `shouldBe` ["recalled 𝑛·1·10 ⇒ 𝑛·1·8( f ↦ 𝑛·1·9, g ↦ 𝑛·1·12 )"]
    it "rejects baring a longer name the faded one only prefixes" $
      orphanedRecalls
        [ "emptied 𝑛·1·2 ≔ 𝑛·1·1.cant( x ↦ 0D-:Δ )  # ⊥"
        , "remembered 𝑛·1·10 ≡ 𝑛·1·8( g ↦ 𝑛·1·20 )"
        , "emptied 𝑛·1·12 ≔ 𝑛·1·1.wont( x ↦ 0D-:Δ )  # ⊥"
        , "recalled 𝑛·1·10 ⇒ 𝑛·1·8( g ↦ ⊥ )"
        ]
        `shouldBe` ["recalled 𝑛·1·10 ⇒ 𝑛·1·8( g ↦ ⊥ )"]
    it "rejects baring the void name when no other void was emptied since" $
      orphanedRecalls
        [ "emptied 𝑛·1·2 ≔ 𝑛·1·1.cant( x ↦ 0D-:Δ )  # ⊥"
        , "remembered 𝑛·1·10 ≡ 𝑛·1·8( g ↦ 𝑛·1·2 )"
        , "recalled 𝑛·1·10 ⇒ 𝑛·1·8( g ↦ ⊥ )"
        ]
        `shouldBe` ["recalled 𝑛·1·10 ⇒ 𝑛·1·8( g ↦ ⊥ )"]

  describe "names only what a shared record of the protocol of a pack defined above" $ do
    let resources = "test-resources/evaluate-packs"
    packs <- runIO (allPathsIn resources)
    forM_ packs (\pth -> it (makeRelative resources pth) (testShares pth))

  describe "joins nested forks on one symbol for an atom that answers anew every time it is read" $
    forM_
      [ ("comes to the inner right side when the atom answers true and then false", [True, False], (4, []))
      , ("comes to the inner left side when the atom answers true twice", [True, True], (2, []))
      , ("comes to the outer right side without reading the atom again when it answers false", [False, True], (3, [True]))
      ]
      ( \(desc, answers, expected) -> it desc $ do
          pack@SymbolPack{..} <- Decode.decodeFileThrow "test-resources/evaluate-packs/tests-one-symbol-again-inside-a-side-it-chose.yaml"
          expr <- parseExpressionThrows' MONOFORM input
          loc <- parseExpressionThrows' MONOFORM (fromMaybe "Q" location)
          table <- withLambdasOf (T.pack symbolic) readLambdas
          joins <- newIORef Map.empty
          ctx <- contextOf pack loc table (\case EvJoined _ _ _ symbol sides' _ _ -> modifyIORef' joins (Map.insert symbol sides'); _ -> pure ())
          (morphed, _, _) <- morph expr emptyState ctx
          known' <- readIORef joins
          chosen known' answers morphed `shouldBe` Just expected
      )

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
            fire = execBuildTerm univ stuck "evaluate" [ArgExpression (ExFormation [BiLambda (FnSymbol 1)]), ArgExpression univ] substEmpty
        fire `shouldThrow` (\e -> "No entry of --symbolic answers the λ function '𝜎1'" `isInfixOf` show (e :: SomeException))
      written `shouldBe` "  opaque 𝜎1  # 𝕄(𝜎1:λ)\n"

    it "throws when the formation carries more than one λ binding" $
      runEvaluate [ArgExpression (ExFormation [BiLambda (Function "L_one"), BiLambda (Function "L_two")]), ArgExpression univ]
        `shouldThrow` (\e -> "Duplicated attribute 'λ'" `isInfixOf` show (e :: SomeException))

    forM_
      [ ("carries no binding at all", ExFormation [])
      , ("carries bindings but none of them a λ", ExFormation [BiVoid AtRho])
      , ("decorates another object instead of firing a λ", ExFormation [BiTau AtPhi (ExDispatch ExRoot (AtLabel "bool"))])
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

  describe "stops a line by the clock of --max-seconds" $
    it "fails a rewrite line that outlasts the deadline" $ do
      let grown :: Int -> Int -> Expression
          grown 0 leaf = ExDispatch ExRoot (AtLabel (T.pack ("ly" <> show leaf)))
          grown depth leaf = ExFormation [BiTau (AtLabel "lo") (grown (depth - 1) (2 * leaf)), BiTau (AtLabel "hi") (grown (depth - 1) (2 * leaf + 1))]
          wide = grown 16 1
          program = ExFormation [BiTau (AtLabel "y") (ExDispatch (ExFormation [BiTau (AtLabel "x") wide, BiLambda (Function "L_wide")]) AtPhi)]
      table <- withLambdasOf ("- λ: L_wide\n  morph:\n    𝑛1: $.x\n  rewrite:\n    𝑛2:\n      of: 𝑛1\n      rules:\n" <> T.concat (map (\idx -> "        - name: never" <> T.pack (show idx) <> "\n          pattern: 𝑒1.qz\n          result: 𝑒1\n") [1 .. 2000 :: Int]) <> "  𝑛: 𝑛2\n") readLambdas
      due <- (+ 0.2) <$> getMonotonicTime
      ctx <- withLambdas table <$> defaultReduceContext (ExDispatch ExRoot (AtLabel "y"))
      timeout 10000000 (morph program emptyState ctx{_deadline = Just (Deadline (Duration "37" 37) due)})
        `shouldThrow` (\e -> "--max-seconds=37" `isInfixOf` show (e :: SomeException))

  describe "fabricates a formation of two sides of different shapes" $
    it "binds the sides by the names the run gave them, not by the sides themselves" $ do
      let program = "⟦ y ↦ ⟦ c ↦ ⟦ λ ⤍ 𝜎1 ⟧, a ↦ ⟦ φ ↦ Φ.hx, ke ↦ Φ.ty ⟧, b ↦ ⟦ φ ↦ Φ.zu ⟧, λ ⤍ L_fork ⟧.ke ⟧"
      expr <- parseExpressionThrows' MONOFORM program
      table <- withLambdasOf "- λ: L_fork\n  dataize:\n    𝛿1: $.c\n  join:\n    on: 𝛿1\n    left: $.a\n    right: $.b\n    otherwise: L_join\n" readLambdas
      ctx <- withLambdas table <$> defaultReduceContext (ExDispatch ExRoot (AtLabel "y"))
      (morphed, _, _) <- morph expr emptyState ctx
      sides morphed `shouldSatisfy` (\found -> length found == 2 && all named' found)
  where
    sides :: Expression -> [Expression]
    sides (ExFormation bds) = [side | BiTau AtRho (ExFormation fabricated) <- bds, BiTau (AtLabel label) side <- fabricated, label `elem` ["left🌵", "right🌵"]]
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
