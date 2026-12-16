{-# LANGUAGE LambdaCase #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module Replacer
  ( replaceExpression
  , replaceExpressionFast
  , ReplaceExpressionFunc
  )
where

import AST
import Control.Monad.Trans.State.Strict (State, evalState, get, gets, modify', put, runState)
import qualified Data.IntMap.Strict as IntMap
import Data.List (isInfixOf, isPrefixOf)

type ReplaceState a = (a, [Expression], [Expression -> Expression])

type ReplaceExpressionFunc' = ReplaceState Expression -> ReplaceState Expression

type ReplaceExpressionFunc = ReplaceState Expression -> Expression

replaceBindings :: ReplaceState [Binding] -> ReplaceExpressionFunc' -> ReplaceState [Binding]
replaceBindings state@(_, [], _) _ = state
replaceBindings state@(_, _, []) _ = state
replaceBindings state@([], _, _) _ = state
replaceBindings (BiTau attr expr : bds, ptns, repls) func =
  let (expr', ptns', repls') = func (expr, ptns, repls)
      (bds', ptns'', repls'') = replaceBindings (bds, ptns', repls') func
   in (BiTau attr expr' : bds', ptns'', repls'')
replaceBindings (bd : bds, ptns, repls) func =
  let (bds', ptns', repls') = replaceBindings (bds, ptns, repls) func
   in (bd : bds', ptns', repls')

replaceArgument :: ReplaceState Argument -> ReplaceExpressionFunc' -> ReplaceState Argument
replaceArgument (ArTau attr expr, ptns, repls) func =
  let (expr', ptns', repls') = func (expr, ptns, repls)
   in (ArTau attr expr', ptns', repls')

type Replacing = State (Int, [Expression], [Expression -> Expression], IntMap.IntMap [(Expression, Expression)])

replaceExpression' :: ReplaceExpressionFunc'
replaceExpression' (whole, patterns, replacements) =
  let (whole', (_, patterns', replacements', _)) = runState (go whole) (0, patterns, replacements, IntMap.empty)
   in (whole', patterns', replacements')
  where
    go :: Expression -> Replacing Expression
    go expr =
      gets (\(_, ptns, repls, _) -> (ptns, repls)) >>= \case
        (ptn : _, _ : _) -> visit ptn expr
        _ -> pure expr
    visit :: Expression -> Expression -> Replacing Expression
    visit ptn expr
      | inert expr && not (inert ptn) = pure expr
      | expr == ptn =
          get >>= \case
            (count, _ : ptns, repl : repls, memo) -> do
              let (ptns', repls') = swallowed expr (ptns, repls)
              put (count + 1, ptns', repls', memo)
              go (repl expr)
            _ -> pure expr
      | otherwise = do
          barren <- gets (\(_, _, _, memo) -> any (\(term, pattern) -> term == expr && pattern == ptn) (IntMap.findWithDefault [] (hashExpression expr) memo))
          if barren
            then pure expr
            else do
              before <- gets (\(count, _, _, _) -> count)
              expr' <- descend expr
              after <- gets (\(count, _, _, _) -> count)
              if after == before
                then expr <$ modify' (\(count, ptns, repls, memo) -> (count, ptns, repls, IntMap.insertWith (++) (hashExpression expr) [(expr, ptn)] memo))
                else pure expr'
    descend :: Expression -> Replacing Expression
    descend (ExDispatch inner attr) = (`ExDispatch` attr) <$> go inner
    descend (ExApplication inner (ArTau attr arg)) = do
      inner' <- go inner
      ExApplication inner' . ArTau attr <$> go arg
    descend (ExFormation bds) = ExFormation <$> mapM binding bds
    descend expr = pure expr
    binding :: Binding -> Replacing Binding
    binding (BiTau attr expr) = BiTau attr <$> go expr
    binding bd = pure bd

replaceBindingsFast :: Expression -> ReplaceState [Binding] -> ReplaceState [Binding]
replaceBindingsFast _ state@(_, [], _) = state
replaceBindingsFast _ state@(_, _, []) = state
replaceBindingsFast expr (bds, ptn : ptns, repl : repls) = case (ptn, repl expr) of
  (ExFormation [], ExFormation rbds) -> replaceBindingsFast expr (rbds, ptns, repls)
  (ExFormation pbds, ExFormation rbds)
    | pbds `isInfixOf` bds -> replaceBindingsFast expr (findAndReplace bds pbds rbds, ptns, repls)
  _ ->
    let (bds', ptns', repls') = replaceBindingsFast expr (bds, ptns, repls)
     in (bds', ptn : ptns', repl : repls')
  where
    findAndReplace :: [Binding] -> [Binding] -> [Binding] -> [Binding]
    findAndReplace [] _ _ = []
    findAndReplace _ [] rbds = rbds
    findAndReplace xs@(x : xs') pbds rbds
      | pbds `isPrefixOf` xs = rbds ++ findAndReplace (drop (length pbds) xs) pbds rbds
      | otherwise = x : findAndReplace xs' pbds rbds

replaceExpressionFast' :: ReplaceExpressionFunc'
replaceExpressionFast' state@(_, [], _) = state
replaceExpressionFast' state@(_, _, []) = state
replaceExpressionFast' state@(expr, ptns, repls) = case expr of
  ExFormation bds ->
    let (bds', ptns', repls') = replaceBindings (replaceBindingsFast expr (bds, ptns, repls)) replaceExpressionFast'
     in (ExFormation bds', ptns', repls')
  ExDispatch inner attr ->
    let (expr', ptns', repls') = replaceExpressionFast' (inner, ptns, repls)
     in (ExDispatch expr' attr, ptns', repls')
  ExApplication inner arg ->
    let (expr', ptns', repls') = replaceExpressionFast' (inner, ptns, repls)
        (arg', ptns'', repls'') = replaceArgument (arg, ptns', repls') replaceExpressionFast'
     in (ExApplication expr' arg', ptns'', repls'')
  _ -> state

swallowed :: Expression -> ([Expression], [Expression -> Expression]) -> ([Expression], [Expression -> Expression])
swallowed replaced pending = evalState (go [] pending) IntMap.empty
  where
    go :: [Expression] -> ([Expression], [Expression -> Expression]) -> State (IntMap.IntMap [((Expression, Expression), Integer)]) ([Expression], [Expression -> Expression])
    go dropped state@(ptn : ptns, _ : repls) = do
      held <- sum <$> mapM (occurrences ptn) (children replaced)
      if fromIntegral (length (filter (== ptn) dropped)) < held
        then go (ptn : dropped) (ptns, repls)
        else pure state
    go _ state = pure state
    occurrences :: Expression -> Expression -> State (IntMap.IntMap [((Expression, Expression), Integer)]) Integer
    occurrences ptn term
      | inert term && not (inert ptn) = pure 0
      | term == ptn = pure 1
      | otherwise =
          gets (lookup (term, ptn) . IntMap.findWithDefault [] (hashExpression term)) >>= \case
            Just count -> pure count
            Nothing -> do
              count <- sum <$> mapM (occurrences ptn) (children term)
              modify' (IntMap.insertWith (++) (hashExpression term) [((term, ptn), count)])
              pure count
    children :: Expression -> [Expression]
    children (ExFormation bds) = [inner | BiTau _ inner <- bds]
    children (ExDispatch inner _) = [inner]
    children (ExApplication inner (ArTau _ arg)) = [inner, arg]
    children (ExPhiMeet _ _ inner) = [inner]
    children (ExPhiAgain _ _ inner) = [inner]
    children _ = []

replaceExpression :: ReplaceExpressionFunc
replaceExpression state =
  let (expr, _, _) = replaceExpression' state
   in expr

replaceExpressionFast :: ReplaceExpressionFunc
replaceExpressionFast state =
  let (expr, _, _) = replaceExpressionFast' state
   in expr
