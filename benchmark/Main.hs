-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module Main where

import AST
  ( Attribute (AtLabel)
  , Binding (BiTau)
  , Expression (ExDispatch, ExFormation, ExRoot)
  , hashExpression
  )
import CLI.Helpers (started)
import Compiled (compiled)
import Control.Exception (evaluate)
import Control.Monad (replicateM, replicateM_)
import Data.IORef (IORef, newIORef)
import qualified Data.List.NonEmpty as NE
import Data.String (fromString)
import Data.Time.Clock
import Dataize (Outcome (Dataized, Residual), dataize, reduction)
import Deps
  ( BuildTermFunc
  , Judgment (Dataization, Morphing)
  , dontSaveEval
  , dontSaveMade
  , dontSaveStep
  )
import Encoding (Encoding (UNICODE))
import Engine (Engine (_matching, _normal), builder, stepOf, yaml)
import Evaluate (evaluation)
import Lambdas (Lambdas, readLambdas)
import Lining (LineFormat (MULTILINE, SINGLELINE))
import Margin (defaultMargin)
import Merge (merge)
import Morph
  ( Facts
  , Memo
  , ReduceContext (..)
  , Steps (Steps)
  , Yield (..)
  , emptyState
  , factual
  , memoized
  , morph
  )
import Must (Must (MtDisabled))
import Parser (parseExpressionThrows)
import Printer (printExpression')
import Rewriter (RewriteContext (RewriteContext), rewrite)
import Sides (Sides, sides)
import Sugar (SugarType (SALTY, SWEET))
import Text.Printf (printf)
import Watch (Watch, watch)
import World (barren)
import XMIR (parseXMIRThrows, xmirToPhi)
import Yaml (normalizationRules)

warmups :: Int
warmups = 3

iterations :: Int
iterations = 10

targetBatchMs :: Double
targetBatchMs = 20.0

budget :: Double
budget = 30.0 * 1e6

rewriteCtx :: Engine -> BuildTermFunc -> RewriteContext
rewriteCtx engine build =
  RewriteContext
    ExRoot
    1000
    1000
    False
    Nothing
    build
    (_normal engine)
    (_matching engine)
    MtDisabled
    Nothing
    dontSaveStep
    dontSaveMade

symbolicCtx ::
  Engine ->
  BuildTermFunc ->
  Int ->
  Maybe Memo ->
  Maybe Facts ->
  IORef Int ->
  Sides ->
  Watch ->
  Lambdas ->
  Expression ->
  ReduceContext
symbolicCtx engine build loops memo facts minted named sentry lambdas locator =
  ReduceContext
    locator
    locator
    Nothing
    barren
    25
    25
    Nothing
    Nothing
    (Steps 1000 0)
    Nothing
    minted
    named
    Nothing
    sentry
    memo
    1
    Nothing
    False
    False
    True
    True
    loops
    Morphing
    []
    []
    []
    facts
    lambdas
    []
    False
    Nothing
    build
    reduction
    evaluation
    dontSaveStep
    dontSaveEval
    engine

engines :: [(String, Engine)]
engines = ("symbolic", yaml) : maybe [] (\engine -> [("compiled", engine)]) compiled

timeAction :: IO a -> IO Double
timeAction action = do
  start <- getCurrentTime
  _ <- evaluate =<< action
  end <- getCurrentTime
  pure (realToFrac (diffUTCTime end start) * 1e6)

timeBatch :: Int -> IO a -> IO Double
timeBatch batch action = do
  start <- getCurrentTime
  replicateM_ batch (evaluate =<< action)
  end <- getCurrentTime
  pure (realToFrac (diffUTCTime end start) * 1e6 / fromIntegral batch)

stdDev :: [Double] -> Double -> Double
stdDev xs avg = sqrt (sum (map (\x -> (x - avg) ^ (2 :: Int)) xs) / fromIntegral (length xs))

runBench :: String -> IO a -> IO ()
runBench name action = do
  single <- timeAction action
  let batch = max 1 (round (targetBatchMs * 1000.0 / single))
      afford = max 1 (floor (budget / (single * fromIntegral batch)) :: Int)
      warms = max 0 (min warmups (afford `div` 3))
      iters = max 1 (min iterations (afford - warms))
  replicateM_ warms action
  times <- replicateM iters (timeBatch batch action)
  let total = sum times * fromIntegral batch
      avg = sum times / fromIntegral iters
      mn = minimum times
      mx = maximum times
      sd = stdDev times avg
  putStrLn $ "=== " ++ name ++ " ==="
  putStrLn $ printf "  warmup:     %d iterations" warms
  putStrLn $ printf "  batches:    %d x %d" iters batch
  putStrLn $ printf "  total:      %.3f μs" total
  putStrLn $ printf "  avg:        %.3f μs" avg
  putStrLn $ printf "  min:        %.3f μs" mn
  putStrLn $ printf "  max:        %.3f μs" mx
  putStrLn $ printf "  std dev:    %.3f μs" sd

main :: IO ()
main = do
  src <- readFile "benchmark/tmp/native.phi"
  xsrc <- readFile "benchmark/tmp/Native.xmir"
  dsrc <- readFile "benchmark/demo.phi"
  expr <- parseExpressionThrows src
  demo <- parseExpressionThrows dsrc
  merged <- merge [demo, expr]
  lambdas <- readLambdas "benchmark/atoms.yaml"
  asrc <- readFile "benchmark/accum.phi"
  accum <- parseExpressionThrows asrc
  method <- parseExpressionThrows "⟦ b ↦ ∅, φ ↦ ξ.ρ.plus( b ↦ ξ.b ), ρ ↦ ∅ ⟧"
  counters <- readLambdas "benchmark/accum.yaml"
  runBench "parse/phi" (parseExpressionThrows src)
  runBench "parse/xmir" (parseXMIRThrows xsrc >>= xmirToPhi)
  mapM_
    ( \(label, engine) ->
        runBench
          (normalizing label)
          ( builder engine nested >>= \build ->
              hashExpression . fst . NE.last . fst
                <$> rewrite nested (map (stepOf engine) normalizationRules) (rewriteCtx engine build)
          )
    )
    engines
  runBench
    "print/sweet/multiline"
    (evaluate (length (printExpression' expr (SWEET, UNICODE, MULTILINE, defaultMargin))))
  runBench
    "print/sweet/flat"
    (evaluate (length (printExpression' expr (SWEET, UNICODE, SINGLELINE, defaultMargin))))
  runBench
    "print/salty/multiline"
    (evaluate (length (printExpression' expr (SALTY, UNICODE, MULTILINE, defaultMargin))))
  fsrc <- readFile "benchmark/fork.phi"
  fork <- parseExpressionThrows fsrc
  table <- readLambdas "benchmark/fork.yaml"
  mapM_
    ( \(label, engine) -> do
        mapM_ (aimed engine label "demo" demo lambdas) entries
        aimed engine label "native" merged lambdas probe
        mapM_ (\count -> looped engine label count (padded method count accum) counters) paddings
        mapM_ (recursed engine label fork table) rounds
    )
    engines
  where
    normalizing :: String -> String
    normalizing "symbolic" = "rewrite/normalize"
    normalizing label = printf "rewrite/%s/normalize" label
    nested :: Expression
    nested =
      iterate
        (`ExDispatch` AtLabel (fromString "x"))
        (iterate (\inner -> ExFormation [BiTau (AtLabel (fromString "x")) inner]) (ExFormation []) !! depth)
        !! depth
    depth :: Int
    depth = 200
    rounds :: [Int]
    rounds = [0, 12]
    recursed :: Engine -> String -> Expression -> Lambdas -> Int -> IO ()
    recursed engine label universe table count = do
      locator <- parseExpressionThrows "Φ.app"
      runBench (printf "dataize/%s/fork/%d" label count) (dataized engine count universe table locator)
    entries :: [String]
    entries = ["e1", "e2", "e3", "e4", "e5"]
    probe :: String
    probe = "e5"
    aimed :: Engine -> String -> String -> Expression -> Lambdas -> String -> IO ()
    aimed engine label world universe lambdas name = do
      locator <- parseExpressionThrows ("Φ.l🌵." ++ name)
      runBench (printf "morph/%s/%s/%s" label world name) (symbolic engine 0 universe lambdas locator)
    paddings :: [Int]
    paddings = [0, 400]
    looped :: Engine -> String -> Int -> Expression -> Lambdas -> IO ()
    looped engine label count universe counters = do
      locator <- parseExpressionThrows "Φ.l🌵.e1"
      runBench (printf "morph/%s/accum/%d" label count) (symbolic engine 0 universe counters locator)
    padded :: Expression -> Int -> Expression -> Expression
    padded method count (ExFormation bds) = ExFormation (map grown bds)
      where
        grown :: Binding -> Binding
        grown (BiTau attr (ExFormation inner))
          | attr == AtLabel (fromString "number") =
              BiTau attr (ExFormation (inner ++ map copy [1 .. count]))
        grown binding = binding
        copy :: Int -> Binding
        copy index = BiTau (AtLabel (fromString (printf "m%d" index))) method
    padded _ _ universe = universe
    symbolic :: Engine -> Int -> Expression -> Lambdas -> Expression -> IO Int
    symbolic engine loops universe lambdas locator = do
      ctx <- prepared engine loops universe lambdas locator
      (answer, _, _) <- morph universe emptyState ctx
      pure
        ( case answer of
            Finished term -> hashExpression term
            Unfinished term -> hashExpression term
        )
    dataized :: Engine -> Int -> Expression -> Lambdas -> Expression -> IO Int
    dataized engine loops universe lambdas locator = do
      ctx <- prepared engine loops universe lambdas locator
      (outcome, _, _) <-
        dataize universe emptyState ctx{_judgment = Dataization, _opened = Just (1, Dataization, locator)}
      pure
        ( case outcome of
            Dataized bts -> length (show bts)
            Residual residue -> hashExpression residue
        )
    prepared :: Engine -> Int -> Expression -> Lambdas -> Expression -> IO ReduceContext
    prepared engine loops universe lambdas locator = do
      build <- builder engine universe
      memo <- memoized True
      facts <- Just <$> factual True
      minted <- newIORef 0
      named <- sides
      sentry <- watch
      let ctx = symbolicCtx engine build loops memo facts minted named sentry lambdas locator
      ctx <$ started universe ctx
