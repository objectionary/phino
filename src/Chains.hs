{-# LANGUAGE OverloadedStrings #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module Chains (Chains, chained, copying, dotted, follow, planted, renamed, rounds, started, unfired) where

import AST
import Control.Applicative ((<|>))
import Control.Monad (forM_, unless)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, maybeToList)
import qualified Data.Set as Set
import qualified Data.Text as T

type Store answer = Map.Map Int [(Expression, answer)]

type Place = T.Text

data Origin = Origin (Maybe Expression) Place
  deriving (Eq, Ord)

data Code = Code Place (Set.Set Attribute) Expression

data Chains = Chains (IORef (Store (Set.Set Origin))) (IORef (Store Code))

chained :: IO Chains
chained = Chains <$> newIORef Map.empty <*> newIORef Map.empty

found :: Expression -> Store answer -> Maybe answer
found term = lookup term . Map.findWithDefault [] (hashExpression term)

stored :: Expression -> answer -> Store answer -> Store answer
stored term answer =
  Map.insertWith
    (\_ old -> (term, answer) : filter ((/= term) . fst) old)
    (hashExpression term)
    [(term, answer)]

origins :: Chains -> Expression -> IO (Set.Set Origin)
origins (Chains table _) term = fromMaybe Set.empty . found term <$> readIORef table

code :: Chains -> Expression -> IO (Maybe Code)
code (Chains _ table) term = found term <$> readIORef table

add :: Chains -> Expression -> Set.Set Origin -> IO ()
add chains@(Chains table _) term fresh = do
  held <- origins chains term
  unless (fresh `Set.isSubsetOf` held) (modifyIORef' table (stored term (Set.union held fresh)))

define :: Chains -> Expression -> Code -> IO ()
define chains@(Chains _ table) term made = do
  known <- code chains term
  unless (isJust known) (modifyIORef' table (stored term made))

owner :: Chains -> Expression -> IO Expression
owner chains term = maybe term (\(Code _ _ whole) -> whole) <$> code chains term

woven :: Place -> Bool
woven = T.isPrefixOf "*"

seed :: Chains -> Bool -> Place -> Maybe Expression -> Expression -> Expression -> IO ()
seed chains fresh spot maker template whole = newIORef Set.empty >>= \seen -> go seen spot template whole
  where
    go :: IORef (Set.Set (Int, Int)) -> Place -> Expression -> Expression -> IO ()
    go seen place form@(ExApplication inner (ArTau attr arg)) term@(ExApplication inner' (ArTau _ arg')) = do
      put place term
      once seen form term $ do
        go seen (place <> "^") inner inner'
        go seen (place <> "/" <> named attr) arg arg'
    go seen place form@(ExDispatch inner _) term@(ExDispatch inner' _) = do
      put place term
      once seen form term (go seen (place <> "<") inner inner')
    go _ place (ExFormation _) term@(ExFormation _) = do
      put place term
      define chains term (Code place Set.empty term)
    go _ _ _ _ = pure ()
    once :: IORef (Set.Set (Int, Int)) -> Expression -> Expression -> IO () -> IO ()
    once seen form term action = do
      met <- Set.member (hashExpression form, hashExpression term) <$> readIORef seen
      unless met (modifyIORef' seen (Set.insert (hashExpression form, hashExpression term)) >> action)
    put :: Place -> Expression -> IO ()
    put place term = do
      held <- if fresh then pure Set.empty else origins chains term
      add chains term (if Set.null held then Set.singleton (Origin maker place) else held)

named :: Attribute -> T.Text
named = T.pack . show

started :: Chains -> Expression -> Expression -> IO ()
started chains locator term = seed chains False (T.pack (show (hashExpression locator))) Nothing term term

planted :: Chains -> Place -> Expression -> Expression -> Expression -> IO ()
planted chains place maker template term = do
  whole <- owner chains maker
  if woven place
    then do
      origins chains whole >>= add chains term
      define chains term (Code place Set.empty term)
    else seed chains False place (Just whole) template term

unfired :: Chains -> Expression -> Expression -> IO ()
unfired chains whole inner = code chains whole >>= define chains inner . fromMaybe (Code "?" Set.empty whole)

dotted :: Chains -> Bool -> Expression -> Expression -> IO ()
dotted chains worldly redex@(ExDispatch target@(ExFormation bds) attr) object = do
  known <- if worldly then pure (Just (Code "Q" Set.empty target)) else code chains target
  forM_ (listToMaybe [body | BiTau attr' body <- bds, attr' == attr]) $ \body -> do
    let Code spot filled whole = fromMaybe (Code orphaned Set.empty target) known
        place = spot <> "." <> named attr
        maker = if worldly then Nothing else Just whole
    unless
      worldly
      ( define
          chains
          (ExFormation [bd | bd <- bds, attributeFromBinding bd /= Just attr])
          (Code spot filled whole)
      )
    unless (attr == AtRho || attr `Set.member` filled) $ case body of
      ExFormation _ -> do
        held <- origins chains (if woven spot then whole else redex)
        add chains object (if Set.null held then Set.singleton (Origin maker place) else held)
        define chains object (Code place Set.empty object)
      _ -> seed chains True place maker body (bare object)
  where
    orphaned :: Place
    orphaned =
      "?"
        <> T.pack
          (show (hashExpression (ExFormation [BiVoid name | Just name <- map attributeFromBinding bds])))
    bare :: Expression -> Expression
    bare (ExApplication term (ArTau AtRho _)) = term
    bare term = term
dotted _ _ _ _ = pure ()

copying :: Chains -> Expression -> Expression -> IO ()
copying chains redex@(ExApplication callee (ArTau attr _)) object@(ExFormation _) = do
  held <- origins chains redex
  below <- origins chains callee
  own <- code chains redex
  base <- code chains callee
  add
    chains
    object
    ( if maybe False fabricated base && not (Set.null below) || Set.null held && attr == AtRho
        then below
        else held
    )
  forM_ (own <|> base) $ \(Code spot filled _) ->
    define chains object (Code spot (if attr == AtRho then filled else Set.insert attr filled) object)
copying _ _ _ = pure ()

fabricated :: Code -> Bool
fabricated (Code spot _ _) = woven spot

follow :: (T.Text -> Maybe Expression) -> Chains -> Expression -> Expression -> IO ()
follow = follow' id const

renamed :: (T.Text -> Maybe Expression) -> Chains -> Expression -> Expression -> Expression -> IO ()
renamed look chains maker before after = do
  whole <- owner chains maker
  follow'
    (Set.map (\(Origin _ place) -> Origin (Just whole) place))
    (\_ after' -> after')
    look
    chains
    before
    after

follow' ::
  (Set.Set Origin -> Set.Set Origin) ->
  (Expression -> Expression -> Expression) ->
  (T.Text -> Maybe Expression) ->
  Chains ->
  Expression ->
  Expression ->
  IO ()
follow' change same look chains start end = do
  seen <- newIORef Set.empty
  go seen start end
  where
    go :: IORef (Set.Set (Int, Int)) -> Expression -> Expression -> IO ()
    go seen before after = do
      met <- Set.member (hashExpression before, hashExpression after) <$> readIORef seen
      unless (met || before == after) $ do
        modifyIORef' seen (Set.insert (hashExpression before, hashExpression after))
        case (before, after) of
          (ExApplication (ExFormation _) (ArTau AtRho _), _) -> plain seen before after
          (ExApplication inner (ArTau AtRho _), _) -> go seen inner after
          (_, ExApplication inner (ArTau AtRho _)) -> go seen before inner
          _ -> plain seen before after
    moved :: Expression -> Expression -> IO ()
    moved before after = origins chains before >>= add chains after . change
    plain :: IORef (Set.Set (Int, Int)) -> Expression -> Expression -> IO ()
    plain seen before@(ExApplication inner (ArTau attr arg)) after@(ExApplication inner' (ArTau attr' arg'))
      | attr == attr' = do
          moved before after
          go seen inner inner'
          go seen arg arg'
    plain _ (ExDispatch (ExFormation _) _) _ = pure ()
    plain seen before@(ExDispatch inner attr) after@(ExDispatch inner' attr')
      | attr == attr' = do
          moved before after
          go seen inner inner'
    plain seen before@(ExMeta one) after@(ExMeta two) = do
      moved before after
      sequence_ (go seen <$> look one <*> look two)
    plain seen before after@(ExMeta name) = do
      moved before after
      code chains before >>= mapM_ (define chains after)
      mapM_ (go seen before) (look name)
    plain seen before@(ExMeta name) after = do
      moved before after
      mapM_ (\term -> go seen term after) (look name)
    plain seen before@(ExFormation bds) after@(ExFormation bds')
      | map attributeFromBinding bds == map attributeFromBinding bds' = do
          moved before after
          code chains before
            >>= mapM_ (\(Code spot filled whole) -> define chains after (Code spot filled (same whole after)))
          sequence_ [go seen body body' | (BiTau attr body, BiTau _ body') <- zip bds bds', attr /= AtRho]
    plain _ _ _ = pure ()

rounds :: Chains -> Int -> [Expression] -> Expression -> IO (Maybe Expression)
rounds chains@(Chains table codes) limit stack form = do
  whole <- owner chains form
  known <- readIORef table
  shapes <- readIORef codes
  selves <- mapM (owner chains) stack
  let frames :: [(Expression, Expression)]
      frames = zip stack selves
      made :: Expression -> [Origin]
      made term = maybe [] Set.toList (found term known)
      spot :: Expression -> Maybe Place
      spot term = (\(Code place _ _) -> place) <$> found term shapes
      again :: Maybe Expression
      again = listToMaybe (drop limit [frame | (frame, self) <- frames, frame == form || self == whole])
      placed :: Maybe Expression
      placed = case made whole of
        places | null places || isNothing (spot form) -> Nothing
        places -> mapM (listToMaybe . drop (pred (max 1 limit)) . twins) places >>= listToMaybe
      twins :: Origin -> [Expression]
      twins (Origin maker place) =
        [ frame
        | (frame, self) <- frames
        , spot self == spot form
        , or
            [ Set.member (hashExpression above) elders
            | Origin (Just above) place' <- made self
            , place' == place
            , Just above /= maker
            ]
        ]
        where
          elders :: Set.Set Int
          elders = Set.fromList (climb Set.empty (maybeToList maker))
      climb :: Set.Set Int -> [Expression] -> [Int]
      climb _ [] = []
      climb seen (term : rest)
        | Set.member (hashExpression term) seen = climb seen rest
        | otherwise =
            hashExpression term
              : climb (Set.insert (hashExpression term) seen) (rest ++ [maker | Origin (Just maker) _ <- made term])
  pure $! again <|> placed
