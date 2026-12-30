{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module Sides (Sides, behind, late, minted, opened, named, postponed, resolver, ripe, sides, spelled, spelledBy, told) where

import AST
import Control.Monad (forM_, unless, (>=>))
import Control.Monad.Trans.State.Strict (State, execState, gets, modify')
import Data.Bifunctor (first, second)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Matcher (subterms)

data Store = Store
  { _terms :: !(Map.Map Text Expression)
  , _names :: !(IntMap.IntMap [(Expression, Text)])
  , _count :: !Int
  , _spelt :: !(Set.Set Text)
  , _told :: !(Map.Map Text Expression)
  , _late :: !(Set.Set Text)
  }

newtype Sides = Sides (IORef Store)

sides :: IO Sides
sides = Sides <$> newIORef (Store Map.empty IntMap.empty 0 Set.empty Map.empty Set.empty)

named :: Sides -> Expression -> IO Expression
named = given False

minted :: Sides -> Expression -> IO Expression
minted = given True

given :: Bool -> Sides -> Expression -> IO Expression
given _ _ term@(ExMeta meta) | isName meta = pure term
given spelt (Sides store) term = atomicModifyIORef' store found
  where
    digest :: Int
    digest = hashExpression term
    found :: Store -> (Store, Expression)
    found known@(Store terms names count kept said waiting) = case lookup term (IntMap.findWithDefault [] digest names) of
      Just name -> (known, ExMeta name)
      Nothing ->
        let name = T.pack ("n·" ++ show (succ count))
         in (Store (Map.insert name term terms) (IntMap.insertWith (++) digest [(term, name)] names) (succ count) (if spelt then Set.insert name kept else kept) said waiting, ExMeta name)

postponed :: Sides -> Expression -> IO Expression
postponed (Sides store) term = do
  before <- _count <$> readIORef store
  name <- minted (Sides store) term
  name <$ modifyIORef' store (\known -> if known._count == before then known else known{_late = Set.union (Set.fromList [meta | ExMeta meta <- [name]]) known._late})

late :: Sides -> Expression -> IO (Maybe Expression)
late (Sides store) (ExMeta name) = (\known -> if Set.member name known._late then Map.lookup name known._terms else Nothing) <$> readIORef store
late _ _ = pure Nothing

ripe :: Sides -> Expression -> Expression -> IO ()
ripe (Sides store) (ExMeta name) term = modifyIORef' store (\known -> known{_terms = Map.insert name term known._terms, _late = Set.delete name known._late})
ripe _ _ _ = pure ()

spelled :: Sides -> Expression -> IO Expression
spelled = spelledBy pure

spelledBy :: (Expression -> IO Expression) -> Sides -> Expression -> IO Expression
spelledBy revealing (Sides store) whole = do
  Store terms _ _ kept _ _ <- readIORef store
  if Set.null kept
    then pure whole
    else do
      cache <- newIORef IntMap.empty
      goExpr terms kept cache whole
  where
    goExpr :: Map.Map Text Expression -> Set.Set Text -> IORef (IntMap.IntMap [(Expression, Maybe Expression)]) -> Expression -> IO Expression
    goExpr terms kept cache term = do
      done <- readIORef cache
      case lookup term (IntMap.findWithDefault [] digest done) of
        Just again -> pure (fromMaybe term again)
        Nothing -> do
          made <- nested term
          let change = if made == term then Nothing else Just made
          made <$ modifyIORef' cache (IntMap.insertWith (++) digest [(term, change)])
      where
        digest :: Int
        digest = hashExpression term
        walk :: Expression -> IO Expression
        walk = goExpr terms kept cache
        nested :: Expression -> IO Expression
        nested meta@(ExMeta name)
          | Set.member name kept = maybe (pure meta) (revealing >=> walk) (Map.lookup name terms)
        nested form@(ExFormation bds) = intact bds form ExFormation <$> mapM goBinding bds
        nested app@(ExApplication inner arg) = intact (inner, arg) app (uncurry ExApplication) <$> ((,) <$> walk inner <*> goArgument arg)
        nested disp@(ExDispatch inner attr) = intact inner disp (`ExDispatch` attr) <$> walk inner
        nested other = pure other
        goBinding :: Binding -> IO Binding
        goBinding bd@(BiTau attr expr) = intact expr bd (BiTau attr) <$> walk expr
        goBinding bd = pure bd
        goArgument :: Argument -> IO Argument
        goArgument arg@(ArTau attr expr) = intact expr arg (ArTau attr) <$> walk expr

opened :: Sides -> Expression -> IO Expression
opened store term = do
  look <- resolver store
  pure (fromMaybe term (look =<< meta term))
  where
    meta :: Expression -> Maybe Text
    meta (ExMeta name) = Just name
    meta _ = Nothing

resolver :: Sides -> IO (Text -> Maybe Expression)
resolver (Sides store) = do
  Store terms _ _ _ _ _ <- readIORef store
  pure (`Map.lookup` terms)

told :: (Expression -> Expression -> Bool) -> Sides -> Expression -> Expression -> IO Bool
told faded (Sides store) (ExMeta name) shadow = atomicModifyIORef' store announced
  where
    announced :: Store -> (Store, Bool)
    announced known = case Map.lookup name known._told of
      Just said | not (faded said shadow) -> (known, False)
      _ -> (known{_told = Map.insert name shadow known._told}, True)
told _ _ _ _ = pure False

behind :: (Expression -> Expression) -> Sides -> [Expression] -> IO [(Expression, Expression, Expression)]
behind bare (Sides store) whole = (\known -> reverse (snd (execState (mapM_ (go known) whole) (IntMap.empty, [])))) <$> readIORef store
  where
    go :: Store -> Expression -> State (IntMap.IntMap [Expression], [(Expression, Expression, Expression)]) ()
    go known term
      | mute term = pure ()
      | otherwise = do
          seen <- gets (elem term . IntMap.findWithDefault [] (hashExpression term) . fst)
          unless seen $ do
            modify' (first (IntMap.insertWith (++) (hashExpression term) [term]))
            nested known term
    nested :: Store -> Expression -> State (IntMap.IntMap [Expression], [(Expression, Expression, Expression)]) ()
    nested known name@(ExMeta meta) = forM_ (Map.lookup meta known._terms) $ \term -> do
      let said = maybe term bare (Map.lookup meta known._told)
      mapM_ (go known) [said, term]
      modify' (second ((name, said, term) :))
    nested known term = mapM_ (go known) (subterms term)
