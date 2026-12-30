{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module Forks (Fabric (..), Refusal (..), Side (..), bared, fabric, forked, joined, joined', pending) where

import AST (Argument (..), Attribute (AtDelta, AtLabel, AtLambda, AtRho), Binding (..), Bytes, Expression (ExApplication, ExDispatch, ExFormation, ExMeta, ExPhiAgain, ExPhiMeet, ExTermination, ExXi), Function (FnSymbol), aligned, attributeFromBinding, hashExpression, isName, mute, symbols)
import Control.Monad.Trans.State.Strict (State, evalState, gets, modify', state)
import Data.Bifunctor (bimap, first, second)
import qualified Data.IntMap.Strict as IntMap
import Data.List (nub)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe, maybeToList)
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.Text as T
import Matcher (subterms)
import Sides (Worth (..))

type Facing = (Joining, IntMap.IntMap [(Expression, Expression)])

data Joining = Joining
  { _spent :: !Int
  , _bottom :: !(Maybe Int)
  , _names :: !(Map (Int, Int) Int)
  , _made :: [(Int, (Int, Int))]
  , _joints :: !(IntMap.IntMap [((Expression, Expression), Expression)])
  , _waiting :: !(Set T.Text)
  , _revealed :: [Expression]
  }

data Fabric = Fabric
  { _fallback :: Function
  , _weighing :: Attribute
  , _leftward :: Attribute
  , _rightward :: Attribute
  }
  deriving (Eq, Show)

data Side = Lefthand | Righthand
  deriving (Eq, Show)

data Refusal
  = Unnamed
  | Unformed Side
  | Holding Side Attribute
  | Unripe Side [Attribute]
  deriving (Eq, Show)

joined :: Expression -> Expression -> Int -> Either [Attribute] (Expression, [(Int, (Int, Int))], Maybe Int, Int)
joined left right spent = (\(result, _, _) -> result) <$> joined' (const Nothing) left right spent

joined' :: (T.Text -> Maybe Worth) -> Expression -> Expression -> Int -> Either [Attribute] ((Expression, [(Int, (Int, Int))], Maybe Int, Int), [T.Text], [Expression])
joined' _ ExTermination right spent
  | null (symbols right) = Right ((right, [], Nothing, spent), [], [])
joined' _ left ExTermination spent
  | null (symbols left) = Right ((left, [], Nothing, spent), [], [])
joined' _ left right spent
  | Just Lefthand <- bared left right = Right ((right, [], Nothing, spent), [], [])
  | Just Righthand <- bared left right = Right ((left, [], Nothing, spent), [], [])
joined' worth left right spent = (\(term, joining) -> ((term, reverse (_made joining), _bottom joining, _spent joining), Set.toList (_waiting joining), _revealed joining)) <$> goExpr left right (Joining spent Nothing Map.empty [] IntMap.empty Set.empty [])
  where
    goExpr :: Expression -> Expression -> Joining -> Either [Attribute] (Expression, Joining)
    goExpr one two joining
      | one == two = Right (one, joining)
      | Just term <- lookup (one, two) (IntMap.findWithDefault [] (keyed one two) (_joints joining)) = Right (term, joining)
      | otherwise = (\(term, joining') -> (term, joining'{_joints = IntMap.insertWith (++) (keyed one two) [((one, two), term)] (_joints joining')})) <$> goNames (named one) (named two) one two joining
    keyed :: Expression -> Expression -> Int
    keyed one two = hashExpression one * 1099511628211 + hashExpression two
    named :: Expression -> Maybe Worth
    named (ExMeta name) = worth name
    named _ = Nothing
    goNames :: Maybe Worth -> Maybe Worth -> Expression -> Expression -> Joining -> Either [Attribute] (Expression, Joining)
    goNames Nothing Nothing one two joining = goParts one two joining
    goNames before after one two joining
      | waiting@(_ : _) <- [name | (Just Waiting, ExMeta name) <- [(before, one), (after, two)]] = Right (one, joining{_waiting = Set.union (Set.fromList waiting) (_waiting joining)})
      | otherwise = within (uncurry (kept one (opened before one)) <$> goExpr (opened before one) (opened after two) joining)
    kept :: Expression -> Expression -> Expression -> Joining -> (Expression, Joining)
    kept name body term joining
      | term == body = (name, joining)
      | otherwise = (term, joining{_revealed = term : _revealed joining})
    opened :: Maybe Worth -> Expression -> Expression
    opened (Just (Known term)) _ = term
    opened _ term = term
    goParts :: Expression -> Expression -> Joining -> Either [Attribute] (Expression, Joining)
    goParts (ExFormation one) (ExFormation two) joining = first ExFormation <$> goBindings one two joining
    goParts (ExApplication one arg) (ExApplication two arg') joining = within $ do
      (target, joining') <- goExpr one two joining
      first (ExApplication target) <$> goArgument arg arg' joining'
    goParts (ExDispatch one attr) (ExDispatch two attr') joining
      | attr == attr' = within (first (`ExDispatch` attr) <$> goExpr one two joining)
    goParts (ExPhiMeet prefix idx one) (ExPhiMeet prefix' idx' two) joining
      | prefix == prefix' && idx == idx' = within (first (ExPhiMeet prefix idx) <$> goExpr one two joining)
    goParts (ExPhiAgain prefix idx one) (ExPhiAgain prefix' idx' two) joining
      | prefix == prefix' && idx == idx' = within (first (ExPhiAgain prefix idx) <$> goExpr one two joining)
    goParts ExTermination ExTermination joining = Right (ExTermination, joining)
    goParts ExTermination two joining = faced (,) two joining
    goParts one ExTermination joining = faced (flip (,)) one joining
    goParts one two joining = same one two joining
    goBinding :: Binding -> Binding -> Joining -> Either [Attribute] (Binding, Joining)
    goBinding (BiTau attr one) (BiTau attr' two) joining
      | attr == attr' = bimap (attr :) (first (BiTau attr)) (goExpr one two joining)
    goBinding (BiLambda (FnSymbol one)) (BiLambda (FnSymbol two)) joining
      | one /= two = Right (first (BiLambda . FnSymbol) (picked (one, two) joining))
    goBinding one two joining = first (const (maybe [] pure (attributeFromBinding one))) (same one two joining)
    goArgument :: Argument -> Argument -> Joining -> Either [Attribute] (Argument, Joining)
    goArgument (ArTau attr one) (ArTau attr' two) joining
      | attr == attr' = first (ArTau attr) <$> goExpr one two joining
    goArgument one two joining = same one two joining
    goBindings :: [Binding] -> [Binding] -> Joining -> Either [Attribute] ([Binding], Joining)
    goBindings ones twos joining = case absent ones twos ++ absent twos ones of
      [] | length ones == length twos -> uncurry paired (aligned ones twos) joining
      missing -> Left (take 1 (missing ++ mapMaybe attributeFromBinding ones))
      where
        paired :: [Binding] -> [Binding] -> Joining -> Either [Attribute] ([Binding], Joining)
        paired (one : rest) (two : others) joining' = do
          (item, joining'') <- goBinding one two joining'
          first (item :) <$> paired rest others joining''
        paired _ _ joining' = Right ([], joining')
    absent :: [Binding] -> [Binding] -> [Attribute]
    absent bds others = filter (`Set.notMember` Set.fromList (mapMaybe attributeFromBinding others)) (mapMaybe attributeFromBinding bds)
    within :: Either [Attribute] (Expression, Joining) -> Either [Attribute] (Expression, Joining)
    within = first (const [])
    same :: (Eq item) => item -> item -> Joining -> Either [Attribute] (item, Joining)
    same one two joining
      | one == two = Right (one, joining)
      | otherwise = Left []
    faced :: (Int -> Int -> (Int, Int)) -> Expression -> Joining -> Either [Attribute] (Expression, Joining)
    faced pair side joining
      | hidden, waiting@(_ : _) <- snd veils = Right (side, joining{_waiting = Set.union (Set.fromList waiting) (_waiting joining)})
      | hidden, not (fst veils) = Left []
      | otherwise = Right (evalState ((,) <$> goFaced side <*> gets fst) (joining', IntMap.empty))
      where
        hidden :: Bool
        hidden = null (symbols side)
        veils :: (Bool, [T.Text])
        veils = veiled worth side
        (termination, joining') = maybe (succ (_spent joining), joining{_spent = succ (_spent joining), _bottom = Just (succ (_spent joining))}) (,joining) (_bottom joining)
        goFaced :: Expression -> State Facing Expression
        goFaced expr = gets (lookup expr . IntMap.findWithDefault [] (hashExpression expr) . snd) >>= maybe (goFacedParts expr >>= \term -> term <$ modify' (second (IntMap.insertWith (++) (hashExpression expr) [(expr, term)]))) pure
        goFacedParts :: Expression -> State Facing Expression
        goFacedParts (ExFormation bds) = ExFormation <$> mapM goFacedBinding bds
        goFacedParts (ExApplication expr arg) = ExApplication <$> goFaced expr <*> goFacedArgument arg
        goFacedParts (ExDispatch expr attr) = (`ExDispatch` attr) <$> goFaced expr
        goFacedParts (ExPhiMeet prefix idx expr) = ExPhiMeet prefix idx <$> goFaced expr
        goFacedParts (ExPhiAgain prefix idx expr) = ExPhiAgain prefix idx <$> goFaced expr
        goFacedParts name@(ExMeta _)
          | hidden, Just (Known term) <- named name = goFaced term >>= \made -> state (\(current, memo) -> second (,memo) (kept name term made current))
        goFacedParts expr = pure expr
        goFacedBinding :: Binding -> State Facing Binding
        goFacedBinding (BiTau attr expr) = BiTau attr <$> goFaced expr
        goFacedBinding (BiLambda (FnSymbol idx)) = BiLambda . FnSymbol <$> state (\(current, memo) -> (,memo) <$> picked (pair termination idx) current)
        goFacedBinding bd = pure bd
        goFacedArgument :: Argument -> State Facing Argument
        goFacedArgument (ArTau attr expr) = ArTau attr <$> goFaced expr
    picked :: (Int, Int) -> Joining -> (Int, Joining)
    picked pair joining = case Map.lookup pair (_names joining) of
      Just name -> (name, joining)
      Nothing -> (succ (_spent joining), joining{_spent = succ (_spent joining), _names = Map.insert pair (succ (_spent joining)) (_names joining), _made = (succ (_spent joining), pair) : _made joining})

veiled :: (T.Text -> Maybe Worth) -> Expression -> (Bool, [T.Text])
veiled worth whole = go [whole] IntMap.empty (False, [])
  where
    go :: [Expression] -> IntMap.IntMap [Expression] -> (Bool, [T.Text]) -> (Bool, [T.Text])
    go [] _ found = found
    go (term : rest) seen found@(symbolic, waiting)
      | mute term || term `elem` IntMap.findWithDefault [] (hashExpression term) seen = go rest seen found
      | otherwise = case term of
          ExFormation bds -> next (subterms term) (symbolic || or [True | BiLambda (FnSymbol _) <- bds], waiting)
          ExMeta name | Just (Known body) <- worth name -> next [body] found
          ExMeta name | Just Waiting <- worth name -> next [] (symbolic, name : waiting)
          _ -> next (subterms term) found
      where
        next :: [Expression] -> (Bool, [T.Text]) -> (Bool, [T.Text])
        next inner = go (inner ++ rest) (IntMap.insertWith (++) (hashExpression term) [term] seen)

bared :: Expression -> Expression -> Maybe Side
bared left right
  | bare left && taken right = Just Lefthand
  | bare right && taken left = Just Righthand
  | otherwise = Nothing
  where
    bare :: Expression -> Bool
    bare (ExFormation [BiLambda (FnSymbol _)]) = True
    bare _ = False
    taken :: Expression -> Bool
    taken ExTermination = False
    taken side = not (bare side)

fabric :: Function -> Fabric
fabric func = Fabric func (AtLabel "on🌵") (AtLabel "left🌵") (AtLabel "right🌵")

pending :: [Binding] -> Bool
pending bds =
  any (/= AtRho) [attr | BiVoid attr <- bds]
    && Just AtLambda `elem` map attributeFromBinding bds
    && or [fabricated parent | BiTau AtRho (ExFormation parent) <- bds]
  where
    fabricated :: [Binding] -> Bool
    fabricated parent =
      length [label | BiTau (AtLabel label) side <- parent, "🌵" `T.isSuffixOf` label, shared side] == 2
        && or [branch == template | BiTau _ (ExFormation branch) <- parent]
    template :: [Binding]
    template = BiVoid AtRho : [bd | bd <- bds, attributeFromBinding bd /= Just AtRho]
    shared :: Expression -> Bool
    shared (ExMeta name) = isName name
    shared (ExApplication term _) = shared term
    shared _ = False

forked :: (T.Text -> Maybe Expression) -> Fabric -> Maybe Binding -> Either Int Bytes -> (Expression, Expression) -> (Expression, Expression) -> Either Refusal Expression
forked known (Fabric func onward lefty righty) site condition (leftName, left) (rightName, right) = do
  one <- inlined <$> formed Lefthand left
  two <- inlined <$> formed Righthand right
  maybe (Right (fabricated one two)) Left (listToMaybe (unripe Lefthand one two ++ unripe Righthand two one ++ nested one two))
  where
    formed :: Side -> Expression -> Either Refusal [Binding]
    formed _ (ExFormation bds) | pending bds = Right bds
    formed side (ExFormation bds) = maybe (Right bds) (Left . Holding side) (listToMaybe [attr | Just attr <- map attributeFromBinding bds, attr == AtDelta || attr == AtLambda])
    formed side _ = Left (Unformed side)
    fabricated :: [Binding] -> [Binding] -> Expression
    fabricated one two = ExFormation (map BiVoid voids ++ [copy lefty leftName one, copy righty rightName two] ++ map branch (filter (`Set.notMember` vacated) (distinct (attributes one ++ attributes two))))
      where
        voids :: [Attribute]
        voids = distinct (vacant one ++ vacant two)
        vacated :: Set Attribute
        vacated = Set.fromList voids
        heldOne :: Map Attribute [Attribute]
        heldOne = held one
        heldTwo :: Map Attribute [Attribute]
        heldTwo = held two
        branch :: Attribute -> Binding
        branch attr = BiTau attr (ExFormation ([BiVoid AtRho, BiLambda func] ++ map BiVoid (inner attr) ++ [bd | siting `notElem` map Just (inner attr), bd <- maybeToList site] ++ [weighing, ask lefty leftward heldOne attr, ask righty rightward heldTwo attr]))
        weighing :: Binding
        weighing = BiTau onward (ExFormation [either (BiLambda . FnSymbol) BiDelta condition])
        leftward :: Expression
        leftward = ExDispatch (ExDispatch ExXi AtRho) lefty
        rightward :: Expression
        rightward = ExDispatch (ExDispatch ExXi AtRho) righty
        inner :: Attribute -> [Attribute]
        inner attr = nub (concat (mapMaybe (Map.lookup attr) [heldOne, heldTwo]))
        ask :: Attribute -> Expression -> Map Attribute [Attribute] -> Attribute -> Binding
        ask name side holding attr = BiTau name (applied (ExDispatch side attr) (fromMaybe (inner attr) (Map.lookup attr holding)))
    inlined :: [Binding] -> [Binding]
    inlined bds = map goBinding bds
      where
        bodies :: Map Attribute Expression
        bodies = firsts [(label, bound) | BiTau label bound <- bds]
        goBinding :: Binding -> Binding
        goBinding (BiTau attr term) = BiTau attr (fromMaybe term (goTerm [attr] term))
        goBinding bd = bd
        goTerm :: [Attribute] -> Expression -> Maybe Expression
        goTerm seen term@(ExDispatch ExXi name)
          | name `elem` seen = Nothing
          | otherwise = maybe (Just term) (goTerm (name : seen)) (Map.lookup name bodies)
        goTerm _ term = Just term
    nested :: [Binding] -> [Binding] -> [Refusal]
    nested one two = [Unripe side (attr : path) | BiTau attr (ExFormation mine) <- one, own attr, Just theirs <- [Map.lookup attr formations], Unripe side path <- unripe Lefthand (mine `without` theirs) (reached attr two theirs) ++ unripe Righthand (theirs `without` mine) (reached attr one mine)]
      where
        formations :: Map Attribute [Binding]
        formations = firsts [(label, inside) | BiTau label (ExFormation inside) <- two]
        without :: [Binding] -> [Binding] -> [Binding]
        without bds others = [bd | bd@(BiVoid _) <- bds, bd `notElem` others]
    reached :: Attribute -> [Binding] -> [Binding] -> [Binding]
    reached attr whole inside = inside ++ go Set.empty (asked whole inside)
      where
        go :: Set Expression -> [Expression] -> [Binding]
        go _ [] = []
        go seen (side : rest)
          | side `Set.member` seen = go seen rest
          | ExFormation bds <- unwrapped side
          , (ExFormation inner : _) <- [unwrapped term | BiTau label term <- inlined bds, label == attr] =
              inner ++ go (Set.insert side seen) (asked bds inner ++ rest)
          | otherwise = go (Set.insert side seen) rest
        asked :: [Binding] -> [Binding] -> [Expression]
        asked bds branch = [term | BiLambda _ <- branch, BiTau part@(AtLabel _) path <- branch, not (own part), unwrapped path == ExDispatch (ExDispatch (ExDispatch ExXi AtRho) part) attr, BiTau label term <- bds, label == part]
        unwrapped :: Expression -> Expression
        unwrapped (ExApplication term _) = unwrapped term
        unwrapped (ExMeta name) | Just term <- known name = unwrapped term
        unwrapped term = term
    unripe :: Side -> [Binding] -> [Binding] -> [Refusal]
    unripe side bds others = [Unripe side [attr] | attr <- vacant bds, attr `Set.member` bound]
      where
        bound :: Set Attribute
        bound = Set.fromList [label | BiTau label _ <- others]
    vacant :: [Binding] -> [Attribute]
    vacant bds = [attr | BiVoid attr <- bds, own attr]
    attributes :: [Binding] -> [Attribute]
    attributes bds = [attr | Just attr <- map attributeFromBinding bds, own attr]
    own :: Attribute -> Bool
    own (AtLabel label) = not ("🌵" `T.isSuffixOf` label)
    own attr = attr `notElem` [AtRho, AtLambda, AtDelta]
    copy :: Attribute -> Expression -> [Binding] -> Binding
    copy name side bds = BiTau name (applied side (vacant bds))
    applied :: Expression -> [Attribute] -> Expression
    applied = foldl (\term attr -> ExApplication term (ArTau attr (ExDispatch ExXi attr)))
    held :: [Binding] -> Map Attribute [Attribute]
    held bds = firsts [(label, vacant inside ++ [name | Just name <- [siting], BiVoid name `elem` inside]) | BiTau label (ExFormation inside) <- bds]
    siting :: Maybe Attribute
    siting = site >>= attributeFromBinding
    firsts :: [(Attribute, value)] -> Map Attribute value
    firsts = Map.fromListWith (\_ earlier -> earlier)
    distinct :: [Attribute] -> [Attribute]
    distinct = go Set.empty
      where
        go :: Set Attribute -> [Attribute] -> [Attribute]
        go _ [] = []
        go seen (attr : rest)
          | attr `Set.member` seen = go seen rest
          | otherwise = attr : go (Set.insert attr seen) rest
