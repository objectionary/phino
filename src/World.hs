{-# LANGUAGE OverloadedRecordDot #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module World (World, barren, holds, spells, world) where

import AST
import Control.Monad (unless)
import Control.Monad.Trans.State.Strict (State, execState, gets, modify')
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import Data.IntSet (IntSet)
import qualified Data.IntSet as IntSet
import Data.List (inits)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, listToMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)

type Path = [Attribute]

type Scope = [Maybe Path]

data Found = Found
  { _symbols :: !IntSet
  , _paths :: !(Set Path)
  }

instance Semigroup Found where
  one <> two = Found (IntSet.union one._symbols two._symbols) (Set.union one._paths two._paths)

instance Monoid Found where
  mempty = Found IntSet.empty Set.empty

data Walk = Walk !(IntMap [(Scope, Scope, Expression)]) !(Set (Text, Scope)) !Found

data Place = Place
  { _found :: Found
  , _open :: Bool
  , _inner :: Map Attribute (Maybe Place)
  }

data World = World (Text -> [Expression]) IntSet Place

barren :: World
barren = World (const []) IntSet.empty (Place mempty False Map.empty)

world :: (Text -> [Expression]) -> Expression -> World
world written whole = World written (IntSet.fromList (symbols whole)) (place [] whole)
  where
    place :: Path -> Expression -> Place
    place path expr =
      Place
        (scanned written (const Nothing) (map Just (drop 1 (reverse (inits path)))) expr)
        (opened expr)
        (inside path expr)
    opened :: Expression -> Bool
    opened (ExFormation bds) = any ((`elem` [Just AtPhi, Just AtLambda]) . attributeFromBinding) bds
    opened _ = True
    inside :: Path -> Expression -> Map Attribute (Maybe Place)
    inside path (ExFormation bds) =
      Map.fromList
        ( [(attr, Nothing) | BiVoid attr <- bds]
            ++ [(attr, Just (place (path ++ [attr]) expr)) | BiTau attr expr <- bds]
        )
    inside _ _ = Map.empty

holds :: World -> Int -> Bool
holds (World _ spelled _) idx = IntSet.member idx spelled

spells :: (Text -> Maybe Expression) -> World -> [Expression] -> [Int] -> Bool
spells look whole@(World written _ root) terms idxs = not (null (foldl narrowed (filter (holds whole) idxs) terms))
  where
    narrowed :: [Int] -> Expression -> [Int]
    narrowed [] _ = []
    narrowed left term =
      filter
        (`IntSet.member` gathered Set.empty IntSet.empty (Set.toList (scanned written look [] term)._paths))
        left
    gathered :: Set Path -> IntSet -> [Path] -> IntSet
    gathered _ held [] = held
    gathered seen held (path : rest)
      | Set.member path seen = gathered seen held rest
      | otherwise =
          gathered (Set.insert path seen) (IntSet.union held found._symbols) (Set.toList found._paths ++ rest)
      where
        found :: Found
        found = walked root path
    walked :: Place -> Path -> Found
    walked spot [] = spot._found
    walked spot (attr : rest) = case Map.lookup attr spot._inner of
      Just inner -> foldMap (`walked` rest) inner
      Nothing | spot._open -> spot._found
      Nothing -> mempty

scanned :: (Text -> [Expression]) -> (Text -> Maybe Expression) -> Scope -> Expression -> Found
scanned written look outer whole = case execState (goExpr outer outer whole) (Walk IntMap.empty Set.empty mempty) of
  Walk _ _ found -> found
  where
    goExpr :: Scope -> Scope -> Expression -> State Walk ()
    goExpr scope home term = do
      seen <-
        gets
          (\(Walk met _ _) -> (scope, home, term) `elem` IntMap.findWithDefault [] (hashExpression term) met)
      unless seen $ do
        modify'
          ( \(Walk met fired found) -> Walk (IntMap.insertWith (++) (hashExpression term) [(scope, home, term)] met) fired found
          )
        nested scope home term
    nested :: Scope -> Scope -> Expression -> State Walk ()
    nested scope home term = case (around scope home term, term) of
      (Just path : _, _) -> noted mempty{_paths = Set.singleton path}
      (scope', ExFormation bds) -> mapM_ (goBinding scope') bds
      (_, ExApplication expr (ArTau AtRho arg)) -> goExpr scope (around scope scope arg) expr >> goValue AtRho scope scope arg
      (_, ExApplication expr (ArTau attr arg)) -> goExpr scope home expr >> goValue attr scope (around scope home term) arg
      (_, ExDispatch expr _) -> goExpr scope home expr
      (_, ExPhiMeet _ _ expr) -> goExpr scope home expr
      (_, ExPhiAgain _ _ expr) -> goExpr scope home expr
      (_, ExMeta name) -> mapM_ (goExpr [] []) (look name)
      _ -> pure ()
    goBinding :: Scope -> Binding -> State Walk ()
    goBinding scope (BiTau attr expr) = goValue attr scope scope expr
    goBinding _ (BiLambda (FnSymbol idx)) = noted mempty{_symbols = IntSet.singleton idx}
    goBinding scope (BiLambda (Function name)) = do
      fired <- gets (\(Walk _ names _) -> Set.member (name, filter isJust scope) names)
      unless fired $ do
        modify' (\(Walk met names found) -> Walk met (Set.insert (name, filter isJust scope) names) found)
        mapM_ (goExpr scope []) (written name)
    goBinding _ _ = pure ()
    goValue :: Attribute -> Scope -> Scope -> Expression -> State Walk ()
    goValue AtRho scope home expr | take 1 (around scope home expr) == [Just []] = pure ()
    goValue _ scope home expr = goExpr scope home expr
    noted :: Found -> State Walk ()
    noted found = modify' (\(Walk met fired known) -> Walk met fired (found <> known))
    around :: Scope -> Scope -> Expression -> Scope
    around _ _ ExRoot = [Just []]
    around scope _ ExXi = scope
    around _ home (ExFormation bds) = Nothing : maybe home (around [] []) (listToMaybe [expr | BiTau AtRho expr <- bds])
    around scope home (ExDispatch expr AtRho) = drop 1 (around scope home expr)
    around scope home (ExDispatch expr attr) = case around scope home expr of
      above@(Just path : _) -> Just (path ++ [attr]) : above
      [] -> [Just [attr], Just []]
      _ -> [Nothing]
    around scope _ (ExApplication expr@(ExFormation _) (ArTau AtRho arg)) = around scope (around scope scope arg) expr
    around scope home (ExApplication expr _) = Nothing : drop 1 (around scope home expr)
    around _ _ (ExMeta name) = maybe [] (around [] []) (look name)
    around _ _ _ = []
