{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module Voids (Voids, version, holders, kept, novel, overlaid, revived, blamed, bottomed, doubted, vacated, voids) where

import AST
import Control.Applicative ((<|>))
import Control.Monad (unless, when)
import Control.Monad.Trans.State.Strict (State, evalState, execState, gets, modify', runState)
import Data.Bifunctor (first, second)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import qualified Data.IntMap.Strict as IntMap
import Data.List (find, nub)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Text as T
import Deps (substituted)

type Table = IntMap.IntMap [(Expression, Expression)]

data Store = Store
  { _versions :: !Table
  , _firsts :: !Table
  , _doubts :: !Table
  , _count :: !Int
  }

newtype Voids = Voids (IORef Store)

data Vacating = Vacating
  { _done :: !Table
  , _next :: !Int
  , _reads :: ![(Expression, Expression)]
  }

type Overlay = IntMap.IntMap [(([Expression], Expression), Expression)]

data Chain = Chain Expression [Argument] [Argument] Bool

anonymous :: Expression
anonymous = ExMeta "n·⊥"

voids :: IO Voids
voids = Voids <$> newIORef (Store IntMap.empty IntMap.empty IntMap.empty 0)

seek :: Expression -> Table -> Maybe Expression
seek term = lookup term . IntMap.findWithDefault [] (hashExpression term)

put :: Expression -> Expression -> Table -> Table
put term made = IntMap.alter (Just . ((term, made) :) . filter ((/= term) . fst) . fromMaybe []) (hashExpression term)

emptying :: Expression -> Bool
emptying (ExDispatch (ExFormation bds) attr) = BiVoid attr `elem` bds
emptying _ = False

version :: Voids -> (Expression -> Expression) -> Expression -> IO (Maybe Argument)
version (Voids store) naming term = given naming term . _versions <$> readIORef store

given :: (Expression -> Expression) -> Expression -> Table -> Maybe Argument
given naming term table = case seek term table <|> seek (named term) table of
  Just (ExApplication _ arg@(ArTau _ body)) | unfilled body -> Just arg
  _ -> Nothing
  where
    named :: Expression -> Expression
    named (ExApplication inner arg) = ExApplication (named inner) arg
    named inner = naming inner

kept :: Voids -> Expression -> Expression -> IO Bool
kept (Voids store) holder shape = atomicModifyIORef' store $ \known ->
  let witnessed = witness known
   in if fromMaybe holder (seek holder known._versions) == shape
        then (witnessed, False)
        else (witnessed{_versions = put holder shape known._versions}, True)
  where
    witness :: Store -> Store
    witness known = case seek holder known._firsts of
      Nothing -> known{_firsts = put holder shape known._firsts}
      Just original
        | original == shape -> known
        | otherwise -> known{_doubts = put holder holder known._doubts}

doubted :: Voids -> (Expression -> Expression) -> [Expression] -> IO Bool
doubted (Voids store) naming wholes = do
  Store _ _ doubts _ <- readIORef store
  pure (not (IntMap.null doubts) && evalState (or <$> mapM (go doubts) wholes) IntMap.empty)
  where
    go :: Table -> Expression -> State Table Bool
    go doubts term = do
      seen <- gets (isJust . seek term)
      if seen then pure False else modify' (put term term) >> ((suspect doubts term ||) <$> nested doubts term)
    nested :: Table -> Expression -> State Table Bool
    nested doubts (ExFormation bds) = or <$> mapM (go doubts) [body | BiTau _ body <- bds]
    nested doubts (ExApplication inner (ArTau _ body)) = (||) <$> go doubts inner <*> go doubts body
    nested doubts (ExDispatch inner _) = go doubts inner
    nested _ _ = pure False
    suspect :: Table -> Expression -> Bool
    suspect doubts term = isJust (seek term doubts) || isJust (seek (named term) doubts)
    named :: Expression -> Expression
    named (ExApplication inner arg) = ExApplication (named inner) arg
    named inner = naming inner

vacated :: Voids -> [Expression] -> Expression -> IO (Expression, [(Expression, Expression)])
vacated (Voids store) redexes whole = atomicModifyIORef' store $ \known ->
  let (made, Vacating _ next found) = runState (go whole) (Vacating IntMap.empty known._count [])
   in (known{_count = next}, (made, reverse found))
  where
    go :: Expression -> State Vacating Expression
    go term
      | mute term && (null redexes || inert term) = pure term
      | otherwise = gets (seek term . _done) >>= maybe (changed term) pure
    changed :: Expression -> State Vacating Expression
    changed term = do
      made <- maybe (inside term) named (chain term)
      made <$ modify' (\state -> state{_done = put term made state._done})
    named :: Chain -> State Vacating Expression
    named (Chain redex args rest _) = do
      source <- foldl ExApplication redex <$> mapM argument (reverse args)
      mapM_ argument rest
      if emptying redex || (unfilled redex && redex /= anonymous && not (null args))
        then gets (find ((== source) . snd) . _reads) >>= maybe (fresh source) (pure . fst)
        else pure (if unfilled redex then redex else anonymous)
    fresh :: Expression -> State Vacating Expression
    fresh source = do
      name <- gets (ExMeta . T.pack . ("n·⊥" ++) . show . _next)
      name <$ modify' (\state -> state{_next = state._next + 1, _reads = (name, source) : state._reads})
    chain :: Expression -> Maybe Chain
    chain term
      | unfilled term = Just (Chain term [] [] True)
      | akin term && bottomed term `elem` redexes = Just (Chain term [] [] True)
    chain (ExDispatch inner _) = (\(Chain redex args rest _) -> Chain redex args rest False) <$> chain inner
    chain (ExApplication inner arg@(ArTau attr _)) = (\(Chain redex args rest open) -> if open && attr /= AtRho then Chain redex (arg : args) rest open else Chain redex args (arg : rest) open) <$> chain inner
    chain _ = Nothing
    akin :: Expression -> Bool
    akin term = or [shape term == shape redex | redex <- redexes]
    shape :: Expression -> Maybe (Bool, Attribute)
    shape (ExDispatch _ attr) = Just (True, attr)
    shape (ExApplication _ (ArTau attr _)) = Just (False, attr)
    shape _ = Nothing
    inside :: Expression -> State Vacating Expression
    inside term@(ExFormation bds) = intact bds term ExFormation <$> mapM binding bds
    inside term@(ExApplication inner arg) = intact (inner, arg) term (uncurry ExApplication) <$> ((,) <$> go inner <*> argument arg)
    inside term@(ExDispatch inner attr) = intact inner term (`ExDispatch` attr) <$> go inner
    inside term = pure term
    binding :: Binding -> State Vacating Binding
    binding bd@(BiTau attr body) = intact body bd (BiTau attr) <$> go body
    binding bd = pure bd
    argument :: Argument -> State Vacating Argument
    argument arg@(ArTau attr body) = intact body arg (ArTau attr) <$> go body

bottomed :: Expression -> Expression
bottomed whole = case whole of
  ExApplication inner (ArTau attr body) | headed inner -> ExApplication (if unfilled inner then inner else bottomed inner) (ArTau attr (bottomed body))
  _ -> substituted chosen whole
  where
    headed :: Expression -> Bool
    headed (ExApplication inner _) = headed inner
    headed term = unfilled term
    chosen :: Expression -> Maybe Expression
    chosen term
      | mute term = Just term
      | unfilled term = Just ExTermination
      | otherwise = Nothing

holders :: Expression -> [(Expression, Expression)]
holders shadow = concat (IntMap.elems (snd (execState (go shadow) (IntMap.empty, IntMap.empty))))
  where
    go :: Expression -> State (Table, Table) ()
    go term
      | mute term = pure ()
      | otherwise = do
          seen <- gets (isJust . seek term . fst)
          unless seen (modify' (first (put term term)) >> walk term)
    walk :: Expression -> State (Table, Table) ()
    walk term@(ExFormation bds) = do
      mapM_ go [body | BiTau _ body <- bds]
      when (or [unfilled body | BiTau _ body <- bds]) (holding (bottomed term) (ExFormation (map shallow bds)))
    walk term@(ExApplication inner (ArTau attr body)) = do
      go inner
      go body
      when (unfilled body) (holding (bottomed term) (ExApplication (bottomed inner) (ArTau attr (nominal body))))
    walk (ExDispatch inner _) = go inner
    walk _ = pure ()
    shallow :: Binding -> Binding
    shallow (BiTau attr body)
      | unfilled body = BiTau attr (nominal body)
      | otherwise = BiTau attr (bottomed body)
    shallow bd = bd
    nominal :: Expression -> Expression
    nominal body
      | body == anonymous = ExTermination
      | otherwise = body
    holding :: Expression -> Expression -> State (Table, Table) ()
    holding holder shape = modify' (second (\table -> put holder (if maybe True (== shape) (seek holder table) then shape else holder) table))

revived :: Voids -> (Expression -> Expression) -> Expression -> IO (Maybe Expression)
revived (Voids store) naming whole = do
  Store table _ _ _ <- readIORef store
  let made = evalState (go table whole) IntMap.empty
  pure (if IntMap.null table || made == whole then Nothing else Just made)
  where
    go :: Table -> Expression -> State Table Expression
    go table term = gets (seek term) >>= maybe (nested table term >>= \made -> made <$ modify' (put term made)) pure
    nested :: Table -> Expression -> State Table Expression
    nested table term@(ExApplication inner arg@(ArTau attr body)) = intact (inner, arg) term (uncurry ExApplication) <$> ((,) <$> go table inner <*> passed)
      where
        passed :: State Table Argument
        passed
          | body == ExTermination = pure (fromMaybe (ArTau attr anonymous) (given naming term table))
          | otherwise = intact body arg (ArTau attr) <$> go table body
    nested table term@(ExDispatch inner attr) = intact inner term (`ExDispatch` attr) <$> go table inner
    nested table term@(ExFormation _) = pure (nameless (fromMaybe term (seek term table)))
    nested _ term = pure term
    nameless :: Expression -> Expression
    nameless (ExFormation bds)
      | or [body == ExTermination | BiTau _ body <- bds] = ExFormation (map hidden bds)
    nameless term = term
    hidden :: Binding -> Binding
    hidden (BiTau attr ExTermination) = BiTau attr anonymous
    hidden bd = bd

blamed :: Expression -> Expression -> Maybe Expression
blamed left right = case nub (evalState (go left right) IntMap.empty) of
  [name] | unfilled name && name /= anonymous -> Just name
  _ -> Nothing
  where
    go :: Expression -> Expression -> State Table [Expression]
    go one two
      | one == two || (vacant one && vacant two) = pure []
      | vacant one = pure [one]
      | vacant two = pure [two]
      | otherwise = do
          seen <- gets (elem (one, two) . IntMap.findWithDefault [] (keyed one two))
          if seen then pure [] else modify' (IntMap.insertWith (++) (keyed one two) [(one, two)]) >> nested one two
    nested :: Expression -> Expression -> State Table [Expression]
    nested (ExFormation ones) (ExFormation twos) = concat <$> sequence [go body body' | BiTau attr body <- ones, Just body' <- [Map.lookup attr bodies]]
      where
        bodies :: Map.Map Attribute Expression
        bodies = Map.fromList [(attr, body) | BiTau attr body <- twos]
    nested (ExApplication one (ArTau attr body)) (ExApplication two (ArTau attr' body'))
      | attr == attr' = (++) <$> go one two <*> go body body'
    nested (ExDispatch one attr) (ExDispatch two attr')
      | attr == attr' = go one two
    nested (ExPhiMeet prefix idx one) (ExPhiMeet prefix' idx' two)
      | prefix == prefix' && idx == idx' = go one two
    nested (ExPhiAgain prefix idx one) (ExPhiAgain prefix' idx' two)
      | prefix == prefix' && idx == idx' = go one two
    nested _ _ = pure []
    vacant :: Expression -> Bool
    vacant term = term == ExTermination || unfilled term
    keyed :: Expression -> Expression -> Int
    keyed one two = hashExpression one * 1099511628211 + hashExpression two

novel :: Voids -> [Expression] -> Expression -> IO Bool
novel (Voids store) sources whole = do
  Store table _ _ _ <- readIORef store
  pure (not (IntMap.null table) && laid True id IntMap.empty sources whole /= whole)

overlaid :: Voids -> (Expression -> Expression) -> [Expression] -> Expression -> IO Expression
overlaid (Voids store) naming sources whole = do
  Store table _ _ _ <- readIORef store
  pure (laid False naming table sources whole)

laid :: Bool -> (Expression -> Expression) -> Table -> [Expression] -> Expression -> Expression
laid brief naming table sources whole = evalState (go sources whole) IntMap.empty
  where
    go :: [Expression] -> Expression -> State Overlay Expression
    go olds term
      | brief && term `elem` olds = pure term
      | otherwise =
          gets (lookup (olds, term) . IntMap.findWithDefault [] (hashExpression term))
            >>= maybe (nested olds term >>= \made -> made <$ modify' (IntMap.insertWith (++) (hashExpression term) [((olds, term), made)])) pure
    nested :: [Expression] -> Expression -> State Overlay Expression
    nested olds term@(ExFormation bds) = intact bds term ExFormation <$> mapM binding bds
      where
        binding :: Binding -> State Overlay Binding
        binding bd@(BiTau attr body) = intact body bd (BiTau attr) <$> placed (Map.findWithDefault [] attr bodies) body
        binding bd = pure bd
        bodies :: Map.Map Attribute [Expression]
        bodies = Map.fromListWith (++) [(attr, [body]) | old@(ExFormation _) <- olds, ExFormation shape <- [fromMaybe old (seek old table)], BiTau attr body <- shape]
    nested olds term@(ExApplication inner arg@(ArTau attr body)) = intact (inner, arg) term (uncurry ExApplication) <$> ((,) <$> go (map fst calls) inner <*> (intact body arg (ArTau attr) <$> placed (map snd calls) body))
      where
        calls :: [(Expression, Expression)]
        calls = [(inner', body') | old@(ExApplication inner' arg') <- olds, let ArTau attr' body' = if body == ExTermination then fromMaybe arg' (given naming old table) else arg', attr' == attr]
    nested olds term@(ExDispatch inner attr) = intact inner term (`ExDispatch` attr) <$> go [inner' | ExDispatch inner' attr' <- olds, attr' == attr] inner
    nested _ term = pure term
    placed :: [Expression] -> Expression -> State Overlay Expression
    placed olds ExTermination = pure (case nub olds of [name] | unfilled name -> name; _ -> anonymous)
    placed olds body = go olds body
