{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}
{-# OPTIONS_GHC -Wno-name-shadowing #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module Dataize (dataize, dataize', reduction, Outcome (..)) where

import AST
import Control.Exception (throwIO, try)
import Control.Monad (unless, when)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Maybe (listToMaybe)
import qualified Data.Text as T
import Deps (Evaluation (..), Judgment (..), State (..), resited)
import Engine (Engine (..))
import qualified Inference as In
import Locator (locatedExpression)
import Morph
  ( Morphed
  , ReduceContext (..)
  , ReduceException (..)
  , ReductionFunc
  , carried
  , deeper
  , inferred
  , insideUniverse
  , leadsTo
  , lending
  , onward
  , opening
  , overseen
  , parked
  , parking
  , primed
  , salvaged
  , severing
  , starting
  , supervised
  , universed
  , vetted
  )
import Rewriter (Rewritten)

type Dataized = (Bytes, [Rewritten])

type Dataizable = Morphed

data Outcome
  = Dataized Bytes
  | Residual Expression
  deriving stock (Eq, Show)

dataize :: Expression -> State -> ReduceContext -> IO (Outcome, [Rewritten], State)
dataize universe state ctx =
  try (supervised ctx (reduced universe state ctx))
    >>= either residual (\((bytes, seq), state') -> pure (Dataized bytes, reverse seq, state'))
  where
    residual :: ReduceException -> IO (Outcome, [Rewritten], State)
    residual failure = do
      (seq, state') <- parked universe state ctx failure
      residue <- salvaged ctx =<< locatedExpression ctx._locator (fst (NE.head seq))
      pure (Residual residue, reverse (NE.toList seq), state')

reduced :: Expression -> State -> ReduceContext -> IO (Dataized, State)
reduced universe state ctx = do
  expr <- locatedExpression ctx._locator universe
  vetted Dataization expr ctx
  starting ctx expr
  try (dataize' (expr, (universe, Nothing) :| []) universe state ctx) >>= either stranded pure
  where
    dead :: T.Text
    dead = "⊥"
    stranded :: ReduceException -> IO (Dataized, State)
    stranded (Undataizable term seq state') | ctx._partial = do
      unless
        (dead `elem` ctx._parked)
        (parking ctx seq state' (ctx._saveEval (EvStuck ctx._nesting dead Dataization term)))
      throwIO (StuckAt dead seq state')
    stranded failure = throwIO failure

dataize' :: Dataizable -> Expression -> State -> ReduceContext -> IO (Dataized, State)
dataize' (given, seq) univ held caller = do
  let (state, aware) = carried held caller
  start <- parking caller seq state (primed given caller)
  (expr, entered) <-
    severing start univ state
      =<< parking aware seq state (universed univ aware{_judgment = Dataization})
  ctx <- opening Dataization =<< deeper entered
  parking ctx seq state $ case unknown expr of
    Just idx -> manufactured idx state ctx
    Nothing -> do
      reached <- inferred expr univ state ctx ctx._engine._dataization
      case reached of
        Just (In.Answered step bts, state') -> do
          when (step == (Dataization, "delta")) (ctx._saveEval (EvDelta ctx._nesting bts))
          seq' <- leadsTo seq step (ExBytes bts) ctx
          pure ((bts, NE.toList seq'), state'{_manufactured = Nothing})
        Just (In.Onward way built world, state') -> do
          ctx' <- boxing way built ctx
          (dataizable, state'') <- onward seq state' way univ built ctx'
          dataize' dataizable world state'' ctx'
        Nothing -> throwIO (Undataizable expr seq state)
  where
    boxing :: In.Way -> Expression -> ReduceContext -> IO ReduceContext
    boxing way built ctx
      | way == In.Normalized (Dataization, "box") = do
          ctx._saveEval (EvBoxed ctx._nesting built)
          pure ctx{_saveEval = ctx._saveEval . resited ctx._site built}
      | otherwise = pure ctx
    unknown :: Expression -> Maybe Int
    unknown (ExFormation bds) = listToMaybe [idx | BiLambda (FnSymbol idx) <- bds]
    unknown _ = Nothing
    manufactured :: Int -> State -> ReduceContext -> IO (Dataized, State)
    manufactured idx state ctx = do
      ctx._saveEval (EvManufactured ctx._nesting idx)
      seq' <- leadsTo seq (Dataization, "symbol") (ExBytes datum) ctx
      pure ((datum, NE.toList seq'), state{_manufactured = Just idx})

reduction :: ReductionFunc
reduction univ ctx expr state = do
  (universe, aiming, _) <- insideUniverse expr univ =<< lending expr ctx
  try (overseen aiming (reduced universe state aiming))
    >>= either
      (fmap ((Nothing,) . snd) . parked universe state aiming)
      (\((bytes, _), state') -> pure (Just bytes, state'))

datum :: Bytes
datum = BtMany ["40", "45", "00", "00", "00", "00", "00", "00"]
