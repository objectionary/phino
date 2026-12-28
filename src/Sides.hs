{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module Sides (Sides, late, minted, opened, named, postponed, resolver, ripe, sides, spelled, spelledBy, told, wasPostponed) where

import AST
import Control.Monad ((>=>))
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

data Delay = Waiting | Forced

data Store = Store
  { _terms :: !(Map.Map Text Expression)
  , _names :: !(IntMap.IntMap [(Expression, Text)])
  , _count :: !Int
  , _spelt :: !(Set.Set Text)
  , _told :: !(Set.Set Text)
  , _delays :: !(Map.Map Text Delay)
  }

newtype Sides = Sides (IORef Store)

sides :: IO Sides
sides = Sides <$> newIORef (Store Map.empty IntMap.empty 0 Set.empty Set.empty Map.empty)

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
  case name of
    ExMeta meta -> name <$ modifyIORef' store (\known -> if known._count == before then known else known{_delays = Map.insert meta Waiting known._delays})
    _ -> pure name

wasPostponed :: Sides -> Expression -> IO Bool
wasPostponed (Sides store) (ExMeta name) = Map.member name . _delays <$> readIORef store
wasPostponed _ _ = pure False

late :: Sides -> Expression -> IO (Maybe Expression)
late (Sides store) (ExMeta name) = do
  known <- readIORef store
  pure $ case Map.lookup name known._delays of
    Just Waiting -> Map.lookup name known._terms
    _ -> Nothing
late _ _ = pure Nothing

ripe :: Sides -> Expression -> Expression -> IO ()
ripe (Sides store) (ExMeta name) term = modifyIORef' store (\known -> known{_terms = Map.insert name term known._terms, _delays = Map.adjust (const Forced) name known._delays})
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

told :: Sides -> Expression -> IO Bool
told (Sides store) (ExMeta name) = atomicModifyIORef' store (\known@(Store _ _ _ _ said _) -> (known{_told = Set.insert name said}, Set.notMember name said))
told _ _ = pure False
