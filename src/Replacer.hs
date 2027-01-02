{-# LANGUAGE LambdaCase #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module Replacer
  ( replaceEverywhere
  , replaceExpression
  , replaceExpressionFast
  , ReplaceExpressionFunc
  )
where

import AST
import Control.Monad (zipWithM)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict
  ( State
  , StateT
  , evalState
  , evalStateT
  , gets
  , modify'
  , runState
  )
import qualified Data.IntMap.Strict as IntMap
import Data.List (isInfixOf, isPrefixOf, sortOn)
import Pointer (identical)
import System.IO.Unsafe (unsafePerformIO)
import System.Mem.StableName (StableName, hashStableName, makeStableName)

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

data Walk = Walk
  { _replaced :: !Int
  , _patterns :: [Expression]
  , _replacements :: [Expression -> Expression]
  , _barren :: !(IntMap.IntMap [(Expression, Expression)])
  }

type Replacing = State Walk

replaceExpression' :: ReplaceExpressionFunc'
replaceExpression' (whole, patterns, replacements) =
  let (whole', walk) = runState (go whole whole) (Walk 0 patterns replacements IntMap.empty)
   in (whole', _patterns walk, _replacements walk)
  where
    go :: Expression -> Expression -> Replacing Expression
    go expr target =
      gets (\walk -> (_patterns walk, _replacements walk)) >>= \case
        (ptn : ptns, repl : repls) -> visit ptn ptns repl repls expr target
        _ -> pure target
    visit ::
      Expression ->
      [Expression] ->
      (Expression -> Expression) ->
      [Expression -> Expression] ->
      Expression ->
      Expression ->
      Replacing Expression
    visit ptn ptns repl repls expr target
      | inert expr && not (inert ptn) = pure target
      | expr == ptn = do
          let result = repl target
              unchanged = result == expr
              (ptns', repls') = if unchanged then (ptns, repls) else swallowed expr (ptns, repls)
          modify' (\walk -> walk{_replaced = _replaced walk + 1, _patterns = ptns', _replacements = repls'})
          if unchanged then descend expr result else go result result
      | otherwise = do
          barren <-
            gets
              ( any (\(term, pattern) -> term == expr && pattern == ptn)
                  . IntMap.findWithDefault [] (hashExpression expr)
                  . _barren
              )
          if barren
            then pure target
            else do
              before <- gets _replaced
              expr' <- descend expr target
              after <- gets _replaced
              if after == before
                then
                  target
                    <$ modify'
                      (\walk -> walk{_barren = IntMap.insertWith (++) (hashExpression expr) [(expr, ptn)] (_barren walk)})
                else pure expr'
    descend :: Expression -> Expression -> Replacing Expression
    descend (ExDispatch inner _) (ExDispatch target attr) = (`ExDispatch` attr) <$> go inner target
    descend (ExApplication inner (ArTau _ arg)) (ExApplication target (ArTau attr arg')) = do
      head' <- go inner target
      ExApplication head' . ArTau attr <$> go arg arg'
    descend (ExFormation bds) (ExFormation targets)
      | identical bds targets || bds == targets = ExFormation <$> zipWithM binding bds targets
      | otherwise = do
          let indexed = sortOn snd . zip [0 :: Int ..]
              paired = zip (indexed bds) (indexed targets)
          visited <-
            mapM (\((_, bd), (idx, target)) -> (,) idx <$> binding bd target) (sortOn (fst . fst) paired)
          pure (ExFormation (map snd (sortOn fst visited)))
    descend _ target = pure target
    binding :: Binding -> Binding -> Replacing Binding
    binding (BiTau _ expr) (BiTau attr target) = BiTau attr <$> go expr target
    binding _ target = pure target

type Memo = StateT (IntMap.IntMap [(StableName Expression, (Expression, Bool))]) IO

replaceEverywhere :: ReplaceExpressionFunc
replaceEverywhere (whole, patterns, replacements) = fst (unsafePerformIO (evalStateT (go whole) IntMap.empty))
  where
    wanted :: IntMap.IntMap [(Expression, Expression -> Expression)]
    wanted =
      IntMap.fromListWith
        (flip (++))
        [(hashExpression ptn, [(ptn, repl)]) | (ptn, repl) <- zip patterns replacements]
    quiet :: Bool
    quiet = not (any inert patterns)
    go :: Expression -> Memo (Expression, Bool)
    go expr = do
      name <- lift (makeStableName $! expr)
      gets (lookup name . IntMap.findWithDefault [] (hashStableName name)) >>= \case
        Just done -> pure done
        Nothing -> do
          done <- case lookup expr (IntMap.findWithDefault [] (hashExpression expr) wanted) of
            Just repl -> do
              let result = repl expr
              if result /= expr
                then pure (result, True)
                else (\(nested, _) -> (nested, True)) <$> descend result
            Nothing
              | quiet && inert expr -> pure (expr, False)
              | otherwise -> descend expr
          modify' (IntMap.insertWith (++) (hashStableName name) [(name, done)])
          pure done
    descend :: Expression -> Memo (Expression, Bool)
    descend expr@(ExDispatch inner attr) =
      (\(inner', changed) -> if changed then (ExDispatch inner' attr, True) else (expr, False))
        <$> go inner
    descend expr@(ExApplication inner (ArTau attr arg)) = do
      (inner', head') <- go inner
      (arg', tail') <- go arg
      pure (if head' || tail' then (ExApplication inner' (ArTau attr arg'), True) else (expr, False))
    descend expr@(ExFormation bds) = do
      bds' <- mapM binding bds
      pure (if any snd bds' then (ExFormation (map fst bds'), True) else (expr, False))
    descend expr = pure (expr, False)
    binding :: Binding -> Memo (Binding, Bool)
    binding (BiTau attr expr) = (\(expr', changed) -> (BiTau attr expr', changed)) <$> go expr
    binding bd = pure (bd, False)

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

swallowed ::
  Expression ->
  ([Expression], [Expression -> Expression]) ->
  ([Expression], [Expression -> Expression])
swallowed replaced pending = evalState (go [] pending) IntMap.empty
  where
    go ::
      [Expression] ->
      ([Expression], [Expression -> Expression]) ->
      State
        (IntMap.IntMap [((Expression, Expression), Integer)])
        ([Expression], [Expression -> Expression])
    go dropped state@(ptn : ptns, _ : repls) = do
      held <- sum <$> mapM (occurrences ptn) (children replaced)
      if fromIntegral (length (filter (== ptn) dropped)) < held
        then go (ptn : dropped) (ptns, repls)
        else pure state
    go _ state = pure state
    occurrences ::
      Expression -> Expression -> State (IntMap.IntMap [((Expression, Expression), Integer)]) Integer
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
