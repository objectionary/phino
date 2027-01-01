{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module Forks (Fabric (..), Refusal (..), Side (..), asked, bared, fabric, forked, joined, joined', pending, stayed) where

import AST (Argument (..), Attribute (AtDelta, AtLabel, AtLambda, AtPhi, AtRho), Binding (..), Bytes, Expression (ExApplication, ExDispatch, ExFormation, ExMeta, ExPhiAgain, ExPhiMeet, ExRoot, ExTermination, ExXi), Function (FnSymbol), aligned, attributeFromBinding, hashExpression, intact, isName, mute, symbols)
import Control.Monad.Trans.State.Strict (State, evalState, gets, modify', state)
import Data.Bifunctor (bimap, first, second)
import Data.Bool (bool)
import qualified Data.IntMap.Strict as IntMap
import Data.List (nub)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe, maybeToList)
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
  | Torn Side [Attribute]
  deriving (Eq, Show)

joined :: Expression -> Expression -> Int -> Either [Attribute] (Expression, [(Int, (Int, Int))], Maybe Int, Int)
joined left right spent = (\(result, _, _) -> result) <$> joined' (const Nothing) left right spent

joined' :: (T.Text -> Maybe Worth) -> Expression -> Expression -> Int -> Either [Attribute] ((Expression, [(Int, (Int, Int))], Maybe Int, Int), [T.Text], [Expression])
joined' _ ExTermination right spent
  | not (visibleSymbol right) = Right ((right, [], Nothing, spent), [], [])
joined' _ left ExTermination spent
  | not (visibleSymbol left) = Right ((left, [], Nothing, spent), [], [])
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
        hidden = null (symbols seen)
        seen :: Expression
        seen = stayed side
        veils :: (Bool, [T.Text])
        veils = veiled worth seen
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
          ExMeta name | Just (Known body) <- worth name -> next [stayed body] found
          ExMeta name | Just Waiting <- worth name -> next [] (symbolic, name : waiting)
          _ -> next (subterms term) found
      where
        next :: [Expression] -> (Bool, [T.Text]) -> (Bool, [T.Text])
        next inner = go (inner ++ rest) (IntMap.insertWith (++) (hashExpression term) [term] seen)

visibleSymbol :: Expression -> Bool
visibleSymbol term = not (null (symbols term)) && not (null (symbols (stayed term)))

type Staying = State (IntMap.IntMap [(Expression, Expression)])

stayed :: Expression -> Expression
stayed whole = evalState (goExpr whole) IntMap.empty
  where
    goExpr :: Expression -> Staying Expression
    goExpr term@(ExFormation _) = kept term
    goExpr term@(ExApplication _ _) = kept term
    goExpr term@(ExDispatch _ _) = kept term
    goExpr term@(ExPhiMeet{}) = kept term
    goExpr term@(ExPhiAgain{}) = kept term
    goExpr expr = pure expr
    kept :: Expression -> Staying Expression
    kept term =
      gets (lookup term . IntMap.findWithDefault [] (hashExpression term))
        >>= maybe (walked term >>= \made -> made <$ modify' (IntMap.insertWith (++) (hashExpression term) [(term, made)])) pure
    walked :: Expression -> Staying Expression
    walked term@(ExFormation bds) = intact bds term ExFormation <$> mapM goBinding bds
    walked term@(ExApplication expr arg) = do
      target <- goExpr expr
      case arg of
        ArTau AtRho _ | dispatched target -> pure target
        _ -> intact (expr, arg) term (uncurry ExApplication) . (,) target <$> goArgument arg
    walked term@(ExDispatch expr attr) = intact expr term (`ExDispatch` attr) <$> goExpr expr
    walked (ExPhiMeet prefix idx expr) = ExPhiMeet prefix idx <$> goExpr expr
    walked (ExPhiAgain prefix idx expr) = ExPhiAgain prefix idx <$> goExpr expr
    walked expr = pure expr
    goBinding :: Binding -> Staying Binding
    goBinding bd@(BiTau attr expr) = intact expr bd (BiTau attr) <$> goExpr expr
    goBinding bd = pure bd
    goArgument :: Argument -> Staying Argument
    goArgument arg@(ArTau attr expr) = intact expr arg (ArTau attr) <$> goExpr expr
    dispatched :: Expression -> Bool
    dispatched (ExDispatch _ _) = True
    dispatched (ExApplication expr _) = dispatched expr
    dispatched _ = False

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
      or
        [ matched attr == 2 && BiVoid AtRho `elem` branch && applied branch
        | BiTau attr (ExFormation branch) <- parent
        , own attr
        ]
      where
        sides :: Set Attribute
        sides = Set.fromList [part | BiTau part@(AtLabel _) side <- parent, shared side]
        matched :: Attribute -> Int
        matched attr = Set.size (Set.fromList [part | (part, target) <- paths, target == attr, part `Set.member` sides])
    paths :: [(Attribute, Attribute)]
    paths = forwarded bds
    applied :: [Binding] -> Bool
    applied branch = length branch == length bds && and (uncurry (zipWith preserved) (aligned branch bds))
    preserved :: Binding -> Binding -> Bool
    preserved (BiVoid attr) (BiTau label _) = attr == label
    preserved before after = before == after
    shared :: Expression -> Bool
    shared (ExMeta name) = isName name
    shared (ExApplication term _) = shared term
    shared _ = False

asked :: [Binding] -> [Expression]
asked bds = [ExDispatch (ExFormation (filter (not . isLambda) bds)) part | null [attr | BiTau attr _ <- bds, own attr], (part, _) <- forwarded bds]

forwarded :: [Binding] -> [(Attribute, Attribute)]
forwarded bds = [(part, target) | BiTau part path <- bds, not (own part), ExDispatch (ExDispatch (ExDispatch ExXi AtRho) part') target <- [unwrapped path], part == part']
  where
    unwrapped :: Expression -> Expression
    unwrapped (ExApplication term _) = unwrapped term
    unwrapped term = term

own :: Attribute -> Bool
own (AtLabel label) = not ("🌵" `T.isSuffixOf` label)
own attr = attr `notElem` [AtRho, AtLambda, AtDelta]

isLambda :: Binding -> Bool
isLambda (BiLambda _) = True
isLambda _ = False

forked :: forall monad. (Monad monad) => ((Expression -> Bool) -> Expression -> monad [Expression]) -> Fabric -> Maybe Binding -> Either Int Bytes -> (Expression, Expression) -> (Expression, Expression) -> monad (Either Refusal Expression)
forked leading (Fabric func onward lefty righty) site condition (leftName, left) (rightName, right) = either (pure . Left) (uncurry weighed) ((,) <$> formed Lefthand left <*> formed Righthand right)
  where
    formed :: Side -> Expression -> Either Refusal [Binding]
    formed _ (ExFormation bds) | pending bds = Right (inlined bds)
    formed side (ExFormation bds) = maybe (Right (inlined bds)) (Left . Holding side) (listToMaybe [attr | Just attr <- map attributeFromBinding bds, attr == AtDelta || attr == AtLambda])
    formed side _ = Left (Unformed side)
    weighed :: [Binding] -> [Binding] -> monad (Either Refusal Expression)
    weighed one two = disputed [] [left] [right] >>= maybe (goAttributes [] split) (pure . Left)
      where
        voids :: [Attribute]
        voids = distinct (vacant one ++ vacant two)
        shared :: [Attribute]
        shared = filter (`Set.notMember` Set.fromList voids) (distinct (attributes one ++ attributes two))
        split :: [(Attribute, Maybe Expression, Maybe Expression)]
        split = [(attr, Map.lookup attr (bodies one), Map.lookup attr (bodies two)) | attr <- shared]
        goAttributes :: [Binding] -> [(Attribute, Maybe Expression, Maybe Expression)] -> monad (Either Refusal Expression)
        goAttributes made [] = pure (Right (ExFormation (map BiVoid voids ++ [copy lefty leftName one, copy righty rightName two] ++ reverse made)))
        goAttributes made ((attr, Just term, Just term') : rest)
          | rooted term && term == term' = goAttributes (BiTau attr term : made) rest
        goAttributes made ((attr, mine, theirs) : rest) = do
          ones <- inside left one attr mine
          twos <- inside right two attr theirs
          disputed [attr] ones twos >>= maybe (goAttributes (branch attr ones twos : made) rest) (pure . Left)
        branch :: Attribute -> [Expression] -> [Expression] -> Binding
        branch attr ones twos = BiTau attr (ExFormation ([BiVoid AtRho, BiLambda func] ++ map BiVoid inner ++ [bd | siting `notElem` map Just inner, bd <- maybeToList site] ++ [weighing, ask lefty ones, ask righty twos]))
          where
            inner :: [Attribute]
            inner = held (ones ++ twos)
            ask :: Attribute -> [Expression] -> Binding
            ask name forms = BiTau name (applied (ExDispatch (ExDispatch (ExDispatch ExXi AtRho) name) attr) (if null forms then inner else held forms))
        weighing :: Binding
        weighing = BiTau onward (ExFormation [either (BiLambda . FnSymbol) BiDelta condition])
    rooted :: Expression -> Bool
    rooted (ExDispatch term _) = rooted term
    rooted term = term == ExRoot
    inside :: Expression -> [Binding] -> Attribute -> Maybe Expression -> monad [Expression]
    inside whole _ _ (Just (ExFormation bds)) = pure [ExFormation (map (anchored whole) bds)]
    inside whole bds attr body
      | isJust body || Map.member AtPhi (bodies bds) = leading (const True) (ExDispatch whole attr)
      | otherwise = pure []
    anchored :: Expression -> Binding -> Binding
    anchored whole (BiVoid AtRho) = BiTau AtRho whole
    anchored _ bd = bd
    disputed :: [Attribute] -> [Expression] -> [Expression] -> monad (Maybe Refusal)
    disputed path ones twos = go ([(Unripe Lefthand, attr, twos) | attr <- empties ones] ++ [(Unripe Righthand, attr, ones) | attr <- empties twos] ++ [(Torn side, attr, forms) | (side, forms@(_ : _ : _)) <- [(Lefthand, ones), (Righthand, twos)], attr <- empties forms])
      where
        go :: [([Attribute] -> Refusal, Attribute, [Expression])] -> monad (Maybe Refusal)
        go [] = pure Nothing
        go ((refusal, attr, forms) : rest) = attached attr Set.empty forms >>= bool (go rest) (pure (Just (refusal (path ++ [attr]))))
    empties :: [Expression] -> [Attribute]
    empties forms = nub (concat [vacant bds | ExFormation bds <- forms])
    attached :: Attribute -> Set Expression -> [Expression] -> monad Bool
    attached attr seen (term@(ExFormation bds) : rest)
      | term `Set.member` seen || attr `elem` vacant bds = attached attr seen rest
      | attr `Map.member` bodies bds = pure True
      | any isLambda bds = mapM (leading (const True)) (asked bds) >>= further . concat
      | Map.member AtPhi (bodies bds) = leading telling (ExDispatch term AtPhi) >>= further
      | otherwise = further []
      where
        further :: [Expression] -> monad Bool
        further found = attached attr (Set.insert term seen) (found ++ rest)
        telling :: Expression -> Bool
        telling (ExFormation inner) = attr `elem` mapMaybe attributeFromBinding inner || any isLambda inner
        telling _ = False
    attached _ _ _ = pure False
    bodies :: [Binding] -> Map Attribute Expression
    bodies bds = firsts [(label, bound) | BiTau label bound <- bds]
    inlined :: [Binding] -> [Binding]
    inlined bds = map goBinding bds
      where
        goBinding :: Binding -> Binding
        goBinding (BiTau attr term) = BiTau attr (fromMaybe term (goTerm [attr] term))
        goBinding bd = bd
        goTerm :: [Attribute] -> Expression -> Maybe Expression
        goTerm seen term@(ExDispatch ExXi name)
          | name `elem` seen = Nothing
          | otherwise = maybe (Just term) (goTerm (name : seen)) (Map.lookup name (bodies bds))
        goTerm _ term = Just term
    vacant :: [Binding] -> [Attribute]
    vacant bds = [attr | BiVoid attr <- bds, own attr]
    attributes :: [Binding] -> [Attribute]
    attributes bds = [attr | Just attr <- map attributeFromBinding bds, own attr]
    copy :: Attribute -> Expression -> [Binding] -> Binding
    copy name side bds = BiTau name (applied side (vacant bds))
    applied :: Expression -> [Attribute] -> Expression
    applied = foldl (\term attr -> ExApplication term (ArTau attr (ExDispatch ExXi attr)))
    held :: [Expression] -> [Attribute]
    held forms = nub (concat [vacant bds ++ [name | Just name <- [siting], BiVoid name `elem` bds] | ExFormation bds <- forms])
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
