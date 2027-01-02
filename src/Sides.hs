{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module Sides
  ( Sides
  , Worth (..)
  , barren
  , behind
  , hopeless
  , late
  , minted
  , opened
  , named
  , postponed
  , preview
  , redubbed
  , resolver
  , ripe
  , separate
  , shelved
  , sides
  , spelled
  , spelledBy
  , told
  , veiled
  , worths
  ) where

import AST
import Control.Monad (forM_, unless, (>=>))
import Control.Monad.Trans.State.Strict (State, execState, gets, modify')
import Data.Bifunctor (first, second)
import Data.Foldable (find)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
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
  , _barren :: !(Set.Set Text)
  , _shelved :: !(Set.Set Text)
  }

data Worth
  = Waiting
  | Known Expression
  deriving (Eq, Show)

newtype Sides = Sides (IORef Store)

sides :: IO Sides
sides =
  Sides
    <$> newIORef (Store Map.empty IntMap.empty 0 Set.empty Map.empty Set.empty Set.empty Set.empty)

preview :: Sides -> IO (Sides, IO ())
preview (Sides store) = do
  trial <- newIORef =<< readIORef store
  pure (Sides trial, readIORef trial >>= writeIORef store)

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
    found known@(Store terms names count kept said waiting fruitless idle) = case lookup term (IntMap.findWithDefault [] digest names) of
      Just name -> (if spelt then known{_spelt = Set.insert name kept} else known, ExMeta name)
      Nothing ->
        let name = T.pack ("n·" ++ show (succ count))
         in ( Store
                (Map.insert name term terms)
                (IntMap.insertWith (++) digest [(term, name)] names)
                (succ count)
                (if spelt then Set.insert name kept else kept)
                said
                waiting
                fruitless
                idle
            , ExMeta name
            )

postponed :: Sides -> Expression -> IO Expression
postponed (Sides store) term = do
  before <- _count <$> readIORef store
  name <- minted (Sides store) term
  name
    <$ modifyIORef'
      store
      ( \known ->
          if known._count == before
            then known
            else known{_late = Set.union (Set.fromList [meta | ExMeta meta <- [name]]) known._late}
      )

separate :: Sides -> Expression -> IO Expression
separate (Sides store) term = atomicModifyIORef' store $ \known ->
  let next = succ known._count
      name = T.pack ("n·" ++ show next)
   in ( known
          { _count = next
          , _terms = Map.insert name term known._terms
          , _spelt = Set.insert name known._spelt
          , _late = Set.insert name known._late
          }
      , ExMeta name
      )

redubbed :: Sides -> Expression -> Expression -> IO Expression
redubbed (Sides store) (ExMeta name) term = do
  known <- readIORef store
  renamed known (Sides store) term
  where
    renamed :: Store -> Sides -> Expression -> IO Expression
    renamed known
      | Map.lookup name known._terms == Just term = \_ _ -> pure (ExMeta name)
      | Set.member name known._late = postponed
      | Set.member name known._spelt = minted
      | otherwise = named
redubbed store _ term = named store term

late :: Sides -> Expression -> IO (Maybe Expression)
late (Sides store) (ExMeta name) =
  (\known -> if Set.member name known._late then Map.lookup name known._terms else Nothing)
    <$> readIORef store
late _ _ = pure Nothing

ripe :: Sides -> Expression -> Expression -> IO ()
ripe (Sides store) (ExMeta name) term =
  modifyIORef'
    store
    (\known -> known{_terms = Map.insert name term known._terms, _late = Set.delete name known._late})
ripe _ _ _ = pure ()

spelled :: Sides -> Expression -> IO Expression
spelled = spelledBy pure

spelledBy :: (Expression -> IO Expression) -> Sides -> Expression -> IO Expression
spelledBy revealing (Sides store) whole = do
  Store terms _ _ kept _ _ _ _ <- readIORef store
  if Set.null kept
    then pure whole
    else do
      cache <- newIORef IntMap.empty
      goExpr terms kept cache whole
  where
    goExpr ::
      Map.Map Text Expression ->
      Set.Set Text ->
      IORef (IntMap.IntMap [(Expression, Maybe Expression)]) ->
      Expression ->
      IO Expression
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
  Store terms _ _ _ _ _ _ _ <- readIORef store
  pure (`Map.lookup` terms)

worths :: (Expression -> Bool) -> Sides -> IO (Text -> Maybe Worth)
worths normal (Sides store) = do
  known <- readIORef store
  pure (worth known)
  where
    worth :: Store -> Text -> Maybe Worth
    worth known name
      | Set.member name known._barren || Set.member name known._shelved || Set.notMember name known._spelt =
          Nothing
      | Set.member name known._late = Just Waiting
      | otherwise = Known <$> find normal (Map.lookup name known._terms)

veiled :: Sides -> [Expression] -> Expression -> IO (Expression, [(Expression, Expression)])
veiled _ [] whole = pure (whole, [])
veiled store shown whole = do
  cache <- newIORef IntMap.empty
  given' <- newIORef []
  made <- fst <$> goExpr cache given' whole
  (made,) . reverse <$> readIORef given'
  where
    digests :: IntMap.IntMap [Expression]
    digests = IntMap.fromListWith (++) [(hashExpression term, [term]) | term <- shown]
    goExpr ::
      IORef (IntMap.IntMap [(Expression, (Expression, Bool))]) ->
      IORef [(Expression, Expression)] ->
      Expression ->
      IO (Expression, Bool)
    goExpr cache given' term
      | mute term = pure (term, False)
      | otherwise = do
          done <- readIORef cache
          case lookup term (IntMap.findWithDefault [] digest done) of
            Just again -> pure again
            Nothing -> do
              made <- nested term >>= christened
              made <$ modifyIORef' cache (IntMap.insertWith (++) digest [(term, made)])
      where
        digest :: Int
        digest = hashExpression term
        christened :: (Expression, Bool) -> IO (Expression, Bool)
        christened (made, deep)
          | term `notElem` IntMap.findWithDefault [] digest digests = pure (made, deep)
          | deep = do
              name <- minted store made
              (name, True) <$ modifyIORef' given' ((name, made) :)
          | otherwise = pure (made, True)
        walk :: Expression -> IO (Expression, Bool)
        walk = goExpr cache given'
        nested :: Expression -> IO (Expression, Bool)
        nested form@(ExFormation bds) = (\parts -> (intact bds form ExFormation (map fst parts), any snd parts)) <$> mapM goBinding bds
        nested app@(ExApplication inner arg@(ArTau attr expr)) = do
          (inner', deep) <- walk inner
          (expr', deep') <- walk expr
          pure
            ( intact (inner, arg) app (uncurry ExApplication) (inner', intact expr arg (ArTau attr) expr')
            , deep || deep'
            )
        nested disp@(ExDispatch inner attr) = first (intact inner disp (`ExDispatch` attr)) <$> walk inner
        nested other = pure (other, False)
        goBinding :: Binding -> IO (Binding, Bool)
        goBinding bd@(BiTau attr expr) = first (intact expr bd (BiTau attr)) <$> walk expr
        goBinding bd = pure (bd, False)

barren :: Sides -> Text -> IO ()
barren (Sides store) name = modifyIORef' store (\known -> known{_barren = Set.insert name known._barren})

shelved :: Sides -> Text -> IO ()
shelved (Sides store) name = modifyIORef' store (\known -> known{_shelved = Set.insert name known._shelved})

hopeless :: Sides -> Expression -> IO Bool
hopeless (Sides store) (ExMeta name) = Set.member name . _barren <$> readIORef store
hopeless _ _ = pure False

told :: (Expression -> Expression -> Bool) -> Sides -> Expression -> Expression -> IO Bool
told faded (Sides store) (ExMeta name) shadow = atomicModifyIORef' store announced
  where
    announced :: Store -> (Store, Bool)
    announced known = case Map.lookup name known._told of
      Just said | not (faded said shadow) -> (known, False)
      _ -> (known{_told = Map.insert name shadow known._told}, True)
told _ _ _ _ = pure False

behind ::
  (Expression -> Expression) -> Sides -> [Expression] -> IO [(Expression, Expression, Expression)]
behind bare (Sides store) whole =
  (\known -> reverse (snd (execState (mapM_ (go known) whole) (IntMap.empty, []))))
    <$> readIORef store
  where
    go ::
      Store -> Expression -> State (IntMap.IntMap [Expression], [(Expression, Expression, Expression)]) ()
    go known term
      | mute term = pure ()
      | otherwise = do
          seen <- gets (elem term . IntMap.findWithDefault [] (hashExpression term) . fst)
          unless seen $ do
            modify' (first (IntMap.insertWith (++) (hashExpression term) [term]))
            nested known term
    nested ::
      Store -> Expression -> State (IntMap.IntMap [Expression], [(Expression, Expression, Expression)]) ()
    nested known name@(ExMeta meta) = forM_ (Map.lookup meta known._terms) $ \term -> do
      let said = maybe term bare (Map.lookup meta known._told)
      mapM_ (go known) [said, term]
      modify' (second ((name, said, term) :))
    nested known term = mapM_ (go known) (subterms term)
