{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE ViewPatterns #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module AST
  ( Slot (..)
  , Expression (ExFormation, ExXi, ExRoot, ExTermination, ExApplication, ExDispatch, ExMeta, ExAny, ExPhiMeet, ExPhiAgain, ExBytes, BaseObject, DataString, DataNumber, DataObject)
  , Argument (..)
  , Binding (..)
  , Bytes (..)
  , Attribute (..)
  , Function (..)
  , hashExpression
  , hashShape
  , hashSkeleton
  , inert
  , xiFree
  , ground
  , distinct
  , repeated
  , attributeFromBinding
  , aligned
  , arranged
  , alike
  , alike'
  , bijection
  , bijection'
  , placewise
  , akin
  , akin'
  , akin''
  , deepness
  , reaches
  , boxed
  , intact
  , suffixed
  , within
  , within'
  , within''
  , Searched
  , isName
  , symbols
  , lifted
  , denoted
  , countNodes
  , matchBaseObject
  , matchDataObject
  , dataBytes
  )
where

import Control.Monad (foldM, unless)
import Control.Monad.Trans.State.Strict (State, evalState, gets, modify')
import Data.Bits (shiftR, xor)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word64)
import GHC.Generics (Generic)
import Pointer (identical)

data Slot = Slot Text Int
  deriving (Eq, Ord, Show)

data Expression
  = Formed Facts [Binding]
  | ExXi
  | ExRoot
  | ExTermination
  | Applied Facts Expression Argument
  | Dispatched Facts Expression Attribute
  | ExMeta Text
  | ExAny Slot
  | ExPhiMeet (Maybe String) Int Expression
  | ExPhiAgain (Maybe String) Int Expression
  | ExBytes Bytes

data Facts = Facts !Int !Int Int !Int !Bool !Bool !Bool !Bool (Maybe Int)

{-# COMPLETE ExFormation, ExXi, ExRoot, ExTermination, ExApplication, ExDispatch, ExMeta, ExAny, ExPhiMeet, ExPhiAgain, ExBytes #-}

pattern ExFormation :: [Binding] -> Expression
pattern ExFormation bds <- Formed _ bds
  where
    ExFormation bds = cached (`Formed` bds)

pattern ExApplication :: Expression -> Argument -> Expression
pattern ExApplication expr arg <- Applied _ expr arg
  where
    ExApplication expr arg = cached (\facts -> Applied facts expr arg)

pattern ExDispatch :: Expression -> Attribute -> Expression
pattern ExDispatch expr attr <- Dispatched _ expr attr
  where
    ExDispatch expr attr = cached (\facts -> Dispatched facts expr attr)

intact :: (Eq part) => part -> whole -> (part -> whole) -> part -> whole
intact old whole make new
  | new == old = whole
  | otherwise = make new

suffixed :: (Monad walk, Eq item) => (item -> walk item) -> [item] -> walk [item]
suffixed change items = snd <$> go change items
  where
    go :: (Monad walk, Eq item) => (item -> walk item) -> [item] -> walk (Bool, [item])
    go _ [] = pure (True, [])
    go turn whole@(item : rest) = do
      item' <- turn item
      (same, rest') <- go turn rest
      pure (if same && item' == item then (True, whole) else (False, item' : rest'))

cached :: (Facts -> Expression) -> Expression
cached node = let term = node (established term) in term

known :: Expression -> Facts
known (Formed facts _) = facts
known (Applied facts _ _) = facts
known (Dispatched facts _ _) = facts
known term = established term

established :: Expression -> Facts
established term = Facts (layer quick id hashExpression term) (layer sturdy id hashSeal term) (layer quick (const 0) hashShape term) (tally term) (calm term) (unrepeated term) (absolute term) (concrete term) (height term)

instance Eq Expression where
  left == right
    | identical left right = True
    | otherwise = case (left, right) of
        (Formed facts _, Formed facts' _) -> sealed facts facts'
        (Applied facts _ _, Applied facts' _ _) -> sealed facts facts'
        (Dispatched facts _ _, Dispatched facts' _ _) -> sealed facts facts'
        (ExPhiMeet prefix idx expr, ExPhiMeet prefix' idx' expr') -> prefix == prefix' && idx == idx' && expr == expr'
        (ExPhiAgain prefix idx expr, ExPhiAgain prefix' idx' expr') -> prefix == prefix' && idx == idx' && expr == expr'
        (ExXi, ExXi) -> True
        (ExRoot, ExRoot) -> True
        (ExTermination, ExTermination) -> True
        (ExMeta meta, ExMeta meta') -> meta == meta'
        (ExAny slot, ExAny slot') -> slot == slot'
        (ExBytes bts, ExBytes bts') -> bts == bts'
        _ -> False
    where
      sealed :: Facts -> Facts -> Bool
      sealed (Facts digest seal _ _ _ _ _ _ _) (Facts digest' seal' _ _ _ _ _ _ _) = digest == digest' && seal == seal'

instance Ord Expression where
  compare left right
    | identical left right = EQ
    | otherwise = ordered left right
    where
      ordered :: Expression -> Expression -> Ordering
      ordered one@(ExFormation bds) two@(ExFormation bds')
        | one == two = EQ
        | otherwise = compare (hashExpression one) (hashExpression two) <> compare (arranged bds) (arranged bds')
      ordered (ExApplication expr arg) (ExApplication expr' arg') = compare expr expr' <> compare arg arg'
      ordered (ExDispatch expr attr) (ExDispatch expr' attr') = compare expr expr' <> compare attr attr'
      ordered (ExMeta meta) (ExMeta meta') = compare meta meta'
      ordered (ExAny slot) (ExAny slot') = compare slot slot'
      ordered (ExPhiMeet prefix idx expr) (ExPhiMeet prefix' idx' expr') = compare prefix prefix' <> compare idx idx' <> compare expr expr'
      ordered (ExPhiAgain prefix idx expr) (ExPhiAgain prefix' idx' expr') = compare prefix prefix' <> compare idx idx' <> compare expr expr'
      ordered (ExBytes bts) (ExBytes bts') = compare bts bts'
      ordered one two = compare (rank one) (rank two)
      rank :: Expression -> Int
      rank = \case
        ExFormation _ -> 0
        ExXi -> 1
        ExRoot -> 2
        ExTermination -> 3
        ExApplication _ _ -> 4
        ExDispatch _ _ -> 5
        ExMeta _ -> 6
        ExAny _ -> 7
        ExPhiMeet{} -> 8
        ExPhiAgain{} -> 9
        ExBytes _ -> 10

instance Show Expression where
  showsPrec prec = \case
    ExFormation bds -> showParen (prec > 10) (showString "ExFormation " . showsPrec 11 bds)
    ExXi -> showString "ExXi"
    ExRoot -> showString "ExRoot"
    ExTermination -> showString "ExTermination"
    ExApplication expr arg -> showParen (prec > 10) (showString "ExApplication " . showsPrec 11 expr . showChar ' ' . showsPrec 11 arg)
    ExDispatch expr attr -> showParen (prec > 10) (showString "ExDispatch " . showsPrec 11 expr . showChar ' ' . showsPrec 11 attr)
    ExMeta meta -> showParen (prec > 10) (showString "ExMeta " . showsPrec 11 meta)
    ExAny slot -> showParen (prec > 10) (showString "ExAny " . showsPrec 11 slot)
    ExPhiMeet prefix idx expr -> showParen (prec > 10) (showString "ExPhiMeet " . showsPrec 11 prefix . showChar ' ' . showsPrec 11 idx . showChar ' ' . showsPrec 11 expr)
    ExPhiAgain prefix idx expr -> showParen (prec > 10) (showString "ExPhiAgain " . showsPrec 11 prefix . showChar ' ' . showsPrec 11 idx . showChar ' ' . showsPrec 11 expr)
    ExBytes bts -> showParen (prec > 10) (showString "ExBytes " . showsPrec 11 bts)

data Argument
  = ArTau Attribute Expression
  deriving (Eq, Ord, Show, Generic)

data Binding
  = BiTau Attribute Expression
  | BiVoid Attribute
  | BiDelta Bytes
  | BiLambda Function
  | BiMeta Text
  | BiAny Slot
  deriving (Eq, Ord, Show, Generic)

data Bytes
  = BtEmpty
  | BtOne String
  | BtMany [String]
  | BtMeta Text
  | BtAny Slot
  deriving (Eq, Ord, Show, Generic)

data Attribute
  = AtLabel Text
  | AtPhi
  | AtRho
  | AtLambda
  | AtDelta
  | AtMeta Text
  | AtAny Slot
  deriving (Eq, Generic, Ord)

data Function
  = Function Text
  | FnMeta Text
  | FnAny Slot
  | FnSymbol Int
  | FnFresh Slot
  deriving (Eq, Generic, Show, Ord)

instance Show Attribute where
  show (AtLabel label) = T.unpack label
  show AtRho = "ρ"
  show AtPhi = "φ"
  show AtDelta = "Δ"
  show AtLambda = "λ"
  show (AtMeta meta) = '!' : T.unpack meta
  show (AtAny (Slot kind _)) = '!' : T.unpack kind

hashExpression :: Expression -> Int
hashExpression term = case known term of
  Facts digest _ _ _ _ _ _ _ _ -> digest

hashSeal :: Expression -> Int
hashSeal term = case known term of
  Facts _ seal _ _ _ _ _ _ _ -> seal

hashShape :: Expression -> Int
hashShape term = case known term of
  Facts _ _ shape _ _ _ _ _ _ -> shape

isName :: Text -> Bool
isName = T.isPrefixOf "n·"

hashSkeleton :: Expression -> Int
hashSkeleton =
  hashShape . \case
    ExFormation bds -> ExFormation (map bare bds)
    ExApplication _ (ArTau attr _) -> ExApplication ExXi (ArTau attr ExXi)
    ExDispatch _ attr -> ExDispatch ExXi attr
    ExPhiMeet prefix idx _ -> ExPhiMeet prefix idx ExXi
    ExPhiAgain prefix idx _ -> ExPhiAgain prefix idx ExXi
    term -> term
  where
    bare :: Binding -> Binding
    bare (BiTau attr _) = BiTau attr ExXi
    bare binding = binding

data Lane = Lane (Int -> Int -> Int) (Int -> Int -> Int) (Int -> Int)

quick :: Lane
quick = Lane (\hash word -> (hash `xor` word) * 1099511628211) const id

sturdy :: Lane
sturdy = Lane stir stir mixed
  where
    stir :: Int -> Int -> Int
    stir hash word = mixed (hash `xor` word)
    mixed :: Int -> Int
    mixed = fromIntegral . avalanche . (fromIntegral :: Int -> Word64)
    avalanche :: Word64 -> Word64
    avalanche word =
      let once = (word `xor` (word `shiftR` 33)) * 0xff51afd7ed558ccd
          twice = (once `xor` (once `shiftR` 33)) * 0xc4ceb9fe1a85ec53
       in twice `xor` (twice `shiftR` 33)

{-# INLINE layer #-}
layer :: Lane -> (Int -> Int) -> (Expression -> Int) -> Expression -> Int
layer (Lane step close seal) symbol child = seal . goExpr offset
  where
    offset :: Int
    offset = 14695981039
    hashText :: Int -> Text -> Int
    hashText hash text = close (T.foldl' (\hash' char -> step hash' (fromEnum char)) hash text) (T.length text)
    hashString :: Int -> String -> Int
    hashString hash chars = close (List.foldl' (\hash' char -> step hash' (fromEnum char)) hash chars) (length chars)
    goSlot :: Int -> Slot -> Int
    goSlot hash (Slot kind idx) = step (hashText hash kind) idx
    hashMaybeString :: Int -> Maybe String -> Int
    hashMaybeString hash Nothing = step hash 0
    hashMaybeString hash (Just chars) = hashString (step hash 1) chars
    goExpr :: Int -> Expression -> Int
    goExpr hash = \case
      ExFormation bds -> close (step (step hash 1) (List.foldl' (\total bd -> total + seal (goBinding offset bd)) 0 bds)) (length bds)
      ExXi -> step hash 2
      ExRoot -> step hash 3
      ExTermination -> step hash 4
      ExApplication expr arg -> goArgument (step (step hash 5) (child expr)) arg
      ExDispatch expr attr -> goAttribute (step (step hash 6) (child expr)) attr
      ExMeta text
        | isName text -> step (step hash 40) (symbol (hashText offset text))
        | otherwise -> hashText (step hash 7) text
      ExAny slot -> goSlot (step hash 32) slot
      ExPhiMeet prefix idx expr -> step (hashMaybeString (step (step hash 9) idx) prefix) (child expr)
      ExPhiAgain prefix idx expr -> step (hashMaybeString (step (step hash 10) idx) prefix) (child expr)
      ExBytes bts -> goBytes (step hash 8) bts
    goBinding :: Int -> Binding -> Int
    goBinding hash = \case
      BiTau attr expr -> step (goAttribute (step hash 11) attr) (child expr)
      BiDelta bts -> goBytes (step hash 12) bts
      BiVoid attr -> goAttribute (step hash 13) attr
      BiLambda func -> goFunction (step hash 14) func
      BiMeta text -> hashText (step hash 15) text
      BiAny slot -> goSlot (step hash 33) slot
    goBytes :: Int -> Bytes -> Int
    goBytes hash = \case
      BtEmpty -> step hash 17
      BtOne chars -> hashString (step hash 18) chars
      BtMany parts -> close (List.foldl' hashString (step hash 19) parts) (length parts)
      BtMeta text -> hashText (step hash 20) text
      BtAny slot -> goSlot (step hash 34) slot
    goAttribute :: Int -> Attribute -> Int
    goAttribute hash = \case
      AtLabel text -> hashText (step hash 21) text
      AtPhi -> step hash 23
      AtRho -> step hash 24
      AtLambda -> step hash 25
      AtDelta -> step hash 26
      AtMeta text -> hashText (step hash 27) text
      AtAny slot -> goSlot (step hash 35) slot
    goArgument :: Int -> Argument -> Int
    goArgument hash = \case
      ArTau attr expr -> step (goAttribute (step hash 22) attr) (child expr)
    goFunction :: Int -> Function -> Int
    goFunction hash = \case
      Function text -> hashText (step hash 16) text
      FnMeta text -> hashText (step hash 29) text
      FnAny slot -> goSlot (step hash 37) slot
      FnSymbol idx -> step (step hash 38) (symbol idx)
      FnFresh slot -> goSlot (step hash 39) slot

alike :: Expression -> Expression -> Bool
alike = alike' (const Nothing)

alike' :: (Text -> Maybe Expression) -> Expression -> Expression -> Bool
alike' = likened

akin :: Expression -> Expression -> Bool
akin = akin' (const Nothing) (const Nothing)

akin' :: (Text -> Maybe Expression) -> (Text -> Maybe Int) -> Expression -> Expression -> Bool
akin' look depth before after = fst (akin'' look depth Map.empty before after)

akin'' :: (Text -> Maybe Expression) -> (Text -> Maybe Int) -> Searched -> Expression -> Expression -> (Bool, Searched)
akin'' look depth searched one two = case matching look grown searched one two of
  (found, searched') -> (isJust found, searched')
  where
    grown :: Expression -> Expression -> Searched -> (Maybe Bool, Searched)
    grown before@(ExFormation left) after@(ExFormation right) kept
      | boxed left && boxed right = decided (within'' look kept before after)
    grown before after kept
      | pending before && pending after && deeper before after = decided (within'' look kept before after)
    grown _ _ kept = (Nothing, kept)
    decided :: (Bool, Searched) -> (Maybe Bool, Searched)
    decided (found, kept) = (Just found, kept)
    deeper :: Expression -> Expression -> Bool
    deeper before after = not (reaches look depth (deepness look depth after) before)
    pending :: Expression -> Bool
    pending (ExMeta name) = maybe False pending (look name)
    pending (ExApplication _ _) = True
    pending (ExDispatch inner _) = pending inner
    pending _ = False

fixed :: Expression -> Maybe Int
fixed term = case known term of
  Facts _ _ _ _ _ _ _ _ depth -> depth

height :: Expression -> Maybe Int
height (ExApplication callee (ArTau _ arg)) = succ <$> (max <$> fixed callee <*> fixed arg)
height (ExDispatch inner _) = succ <$> fixed inner
height (ExFormation bds) = succ <$> foldM (\most body -> max most <$> fixed body) 0 [body | BiTau _ body <- bds]
height (ExMeta _) = Nothing
height _ = Just 0

deepness :: (Text -> Maybe Expression) -> (Text -> Maybe Int) -> Expression -> Int
deepness look depth whole = evalState (go whole) IntMap.empty
  where
    go :: Expression -> Gauged Int
    go term | Just found <- fixed term = pure found
    go term = kept term
    kept :: Expression -> Gauged Int
    kept term =
      gets (lookup term . IntMap.findWithDefault [] (hashExpression term))
        >>= maybe (measured term >>= \found -> found <$ modify' (IntMap.insertWith (++) (hashExpression term) [(term, found)])) pure
    measured :: Expression -> Gauged Int
    measured (ExMeta name) = maybe (maybe (pure 0) go (look name)) pure (depth name)
    measured (ExApplication callee (ArTau _ arg)) = deepest [callee, arg]
    measured (ExDispatch inner _) = deepest [inner]
    measured (ExFormation bds) = deepest [body | BiTau _ body <- bds]
    measured _ = pure 0
    deepest :: [Expression] -> Gauged Int
    deepest = foldM (\most part -> max most . succ <$> go part) 1

reaches :: (Text -> Maybe Expression) -> (Text -> Maybe Int) -> Int -> Expression -> Bool
reaches look depth limit whole = evalState (go limit whole) IntMap.empty
  where
    go :: Int -> Expression -> Gauged Bool
    go most _ | most <= 0 = pure True
    go most term | Just found <- fixed term = pure (found >= most)
    go most term = kept most term
    kept :: Int -> Expression -> Gauged Bool
    kept most term = do
      failed <- gets (lookup term . IntMap.findWithDefault [] (hashExpression term))
      if maybe False (<= most) failed
        then pure False
        else do
          found <- walked most term
          found <$ unless found (modify' (IntMap.insertWith (++) (hashExpression term) [(term, most)]))
    walked :: Int -> Expression -> Gauged Bool
    walked most (ExMeta name) = maybe (maybe (pure False) (go most) (look name)) (pure . (>= most)) (depth name)
    walked most (ExApplication callee (ArTau _ arg)) = below most [callee, arg]
    walked most (ExDispatch inner _) = below most [inner]
    walked most (ExFormation bds) = below most [body | BiTau _ body <- bds]
    walked _ _ = pure False
    below :: Int -> [Expression] -> Gauged Bool
    below most parts
      | most <= 1 = pure True
      | otherwise = foldM (\found part -> if found then pure True else go (pred most) part) False parts

boxed :: [Binding] -> Bool
boxed bds = any phi bds && not (any lambda bds) && not (any delta bds)
  where
    phi :: Binding -> Bool
    phi (BiTau AtPhi _) = True
    phi _ = False
    lambda :: Binding -> Bool
    lambda (BiLambda _) = True
    lambda _ = False
    delta :: Binding -> Bool
    delta (BiDelta _) = True
    delta _ = False

bijection :: Expression -> Expression -> Maybe (Map.Map Int Int)
bijection = bijection' (const Nothing)

bijection' :: (Text -> Maybe Expression) -> Expression -> Expression -> Maybe (Map.Map Int Int)
bijection' look one two = fst <$> fst (matching look strict () one two)

placewise :: (Text -> Maybe Expression) -> (Expression -> Expression -> Bool) -> Expression -> Expression -> Maybe (Map.Map Int [(Expression, Expression)])
placewise look place one two = case matching look loose Map.empty one two of
  (Just _, swaps) -> Just swaps
  (Nothing, _) -> Nothing
  where
    loose :: Expression -> Expression -> Map.Map Int [(Expression, Expression)] -> (Maybe Bool, Map.Map Int [(Expression, Expression)])
    loose left right swaps
      | bare left /= bare right = (Just False, swaps)
      | place left right = case lookup left (Map.findWithDefault [] (hashExpression left) swaps) of
          Nothing -> (Just True, Map.insertWith (++) (hashExpression left) [(left, right)] swaps)
          Just right' -> (Just (right' == right), swaps)
      | otherwise = (Nothing, swaps)
    bare :: Expression -> Bool
    bare (ExFormation [BiLambda (FnSymbol _)]) = True
    bare (ExMeta name) = maybe False bare (look name)
    bare _ = False

likened :: (Text -> Maybe Expression) -> Expression -> Expression -> Bool
likened look one two = isJust (fst (matching look strict () one two))

strict :: Expression -> Expression -> () -> (Maybe Bool, ())
strict _ _ kept = (Nothing, kept)

type Pairing = (Map.Map Int Int, Map.Map Int Int, Map.Map (Text, Text) ())

matching :: forall state. (Text -> Maybe Expression) -> (Expression -> Expression -> state -> (Maybe Bool, state)) -> state -> Expression -> Expression -> (Maybe (Map.Map Int Int, Map.Map Int Int), state)
matching look loose initial one two = case goExpr (Map.empty, Map.empty, Map.empty) one two initial of
  (found, final) -> ((\(forward, backward, _) -> (forward, backward)) <$> found, final)
  where
    goExpr :: Pairing -> Expression -> Expression -> state -> (Maybe Pairing, state)
    goExpr pairing left right kept = case loose left right kept of
      (Just True, kept') -> (Just pairing, kept')
      (Just False, kept') -> (Nothing, kept')
      (Nothing, kept') -> goStrict pairing left right kept'
    goStrict :: Pairing -> Expression -> Expression -> state -> (Maybe Pairing, state)
    goStrict pairing@(forward, backward, met) (ExMeta left) (ExMeta right) kept
      | Map.member (left, right) met = (Just pairing, kept)
      | Just left' <- look left
      , Just right' <- look right =
          goExpr (forward, backward, Map.insert (left, right) () met) left' right' kept
    goStrict pairing (ExMeta left) right kept
      | Just left' <- look left = goExpr pairing left' right kept
    goStrict pairing left (ExMeta right) kept
      | Just right' <- look right = goExpr pairing left right' kept
    goStrict pairing (ExFormation left) (ExFormation right) kept = uncurry (goList goBinding pairing) (aligned left right) kept
    goStrict pairing (ExApplication left arg) (ExApplication right arg') kept = chained (goExpr pairing left right kept) (\next -> goArgument next arg arg')
    goStrict pairing (ExDispatch left attr) (ExDispatch right attr') kept
      | attr == attr' = goExpr pairing left right kept
    goStrict pairing (ExPhiMeet prefix idx left) (ExPhiMeet prefix' idx' right) kept
      | prefix == prefix' && idx == idx' = goExpr pairing left right kept
    goStrict pairing (ExPhiAgain prefix idx left) (ExPhiAgain prefix' idx' right) kept
      | prefix == prefix' && idx == idx' = goExpr pairing left right kept
    goStrict pairing left right kept = (same pairing left right, kept)
    goBinding :: Pairing -> Binding -> Binding -> state -> (Maybe Pairing, state)
    goBinding pairing (BiTau attr left) (BiTau attr' right) kept
      | attr == attr' = goExpr pairing left right kept
    goBinding pairing (BiLambda (FnSymbol left)) (BiLambda (FnSymbol right)) kept = (twinned pairing left right, kept)
    goBinding pairing left right kept = (same pairing left right, kept)
    goArgument :: Pairing -> Argument -> Argument -> state -> (Maybe Pairing, state)
    goArgument pairing (ArTau attr left) (ArTau attr' right) kept
      | attr == attr' = goExpr pairing left right kept
    goArgument pairing left right kept = (same pairing left right, kept)
    goList :: (Pairing -> item -> item -> state -> (Maybe Pairing, state)) -> Pairing -> [item] -> [item] -> state -> (Maybe Pairing, state)
    goList _ pairing [] [] kept = (Just pairing, kept)
    goList walk pairing (left : lefts) (right : rights) kept = chained (walk pairing left right kept) (\next -> goList walk next lefts rights)
    goList _ _ _ _ kept = (Nothing, kept)
    chained :: (Maybe Pairing, state) -> (Pairing -> state -> (Maybe Pairing, state)) -> (Maybe Pairing, state)
    chained (Just pairing, kept) next = next pairing kept
    chained (Nothing, kept) _ = (Nothing, kept)
    same :: (Eq item) => Pairing -> item -> item -> Maybe Pairing
    same pairing left right
      | left == right = Just pairing
      | otherwise = Nothing
    twinned :: Pairing -> Int -> Int -> Maybe Pairing
    twinned (forward, backward, met) left right = case (Map.lookup left forward, Map.lookup right backward) of
      (Nothing, Nothing) -> Just (Map.insert left right forward, Map.insert right left backward, met)
      (Just right', Just _) | right' == right -> Just (forward, backward, met)
      _ -> Nothing

type Gauged = State (IntMap.IntMap [(Expression, Int)])

type Searched = Map.Map (Int, Int) [(Expression, Expression, Bool)]

type Search = Searched -> (Bool, Searched)

within :: Expression -> Expression -> Bool
within = within' (const Nothing)

within' :: (Text -> Maybe Expression) -> Expression -> Expression -> Bool
within' look before after = fst (within'' look Map.empty before after)

within'' :: (Text -> Maybe Expression) -> Searched -> Expression -> Expression -> (Bool, Searched)
within'' look start before after = coupled (opened before) (opened after) start
  where
    opened :: Expression -> Expression
    opened term = maybe term opened (through term)
    through :: Expression -> Maybe Expression
    through (ExMeta name) = look name
    through _ = Nothing
    embedded :: Expression -> Expression -> Search
    embedded inner' outer' searched = case recalled inner outer searched of
      Just found -> (found, searched)
      Nothing -> remembered inner outer (some [answered (general inner outer), coupled inner outer, some (map (embedded inner) (children outer))] searched)
      where
        inner :: Expression
        inner = opened inner'
        outer :: Expression
        outer = opened outer'
    recalled :: Expression -> Expression -> Searched -> Maybe Bool
    recalled inner outer searched = listToMaybe [found | (inner', outer', found) <- Map.findWithDefault [] (digests inner outer) searched, inner' == inner, outer' == outer]
    remembered :: Expression -> Expression -> (Bool, Searched) -> (Bool, Searched)
    remembered inner outer (found, searched) = (found, Map.insertWith (++) (digests inner outer) [(inner, outer, found)] searched)
    digests :: Expression -> Expression -> (Int, Int)
    digests inner outer = (hashExpression inner, hashExpression outer)
    general :: Expression -> Expression -> Bool
    general inner (ExFormation [BiLambda (FnSymbol _)]) = plain inner && not (pending inner)
    general _ _ = False
    pending :: Expression -> Bool
    pending (ExMeta name) = maybe False pending (look name)
    pending (ExApplication expr (ArTau AtRho _)) = pending expr
    pending (ExApplication expr (ArTau _ arg)) = pending expr || pending arg
    pending (ExDispatch expr _) = not (rooted expr)
    pending (ExPhiMeet _ _ expr) = pending expr
    pending (ExPhiAgain _ _ expr) = pending expr
    pending _ = False
    rooted :: Expression -> Bool
    rooted (ExDispatch expr _) = rooted expr
    rooted ExRoot = True
    rooted _ = False
    plain :: Expression -> Bool
    plain (ExFormation bds) = all plainBinding bds
    plain (ExApplication expr (ArTau AtRho _)) = plain expr
    plain (ExApplication expr (ArTau _ arg)) = plain expr && plain arg
    plain (ExDispatch expr _) = plain expr
    plain (ExPhiMeet _ _ expr) = plain expr
    plain (ExPhiAgain _ _ expr) = plain expr
    plain _ = True
    plainBinding :: Binding -> Bool
    plainBinding (BiTau AtRho _) = True
    plainBinding (BiTau _ expr) = plain expr
    plainBinding (BiLambda (FnSymbol _)) = False
    plainBinding _ = True
    coupled :: Expression -> Expression -> Search
    coupled (ExFormation left) (ExFormation right) = every (answered (length left == length right) : uncurry (zipWith goBinding) (aligned left right))
    coupled (ExApplication left arg) (ExApplication right arg') = every [embedded left right, goArgument arg arg']
    coupled (ExDispatch left attr) (ExDispatch right attr') = every [answered (attr == attr'), embedded left right]
    coupled (ExPhiMeet prefix idx left) (ExPhiMeet prefix' idx' right) = every [answered (prefix == prefix' && idx == idx'), embedded left right]
    coupled (ExPhiAgain prefix idx left) (ExPhiAgain prefix' idx' right) = every [answered (prefix == prefix' && idx == idx'), embedded left right]
    coupled (ExMeta left) (ExMeta right) | left == right = answered True
    coupled left@(ExMeta _) right
      | Just left' <- through left = coupled left' right
    coupled left right@(ExMeta _)
      | Just right' <- through right = coupled left right'
    coupled left right = answered (left == right)
    goBinding :: Binding -> Binding -> Search
    goBinding (BiTau attr left) (BiTau attr' right) = every [answered (attr == attr'), embedded left right]
    goBinding (BiLambda (FnSymbol _)) (BiLambda (FnSymbol _)) = answered True
    goBinding left right = answered (left == right)
    goArgument :: Argument -> Argument -> Search
    goArgument (ArTau attr left) (ArTau attr' right) = every [answered (attr == attr'), embedded left right]
    answered :: Bool -> Search
    answered = (,)
    every :: [Search] -> Search
    every [] searched = (True, searched)
    every (search : rest) searched = case search searched of
      (True, searched') -> every rest searched'
      failed -> failed
    some :: [Search] -> Search
    some [] searched = (False, searched)
    some (search : rest) searched = case search searched of
      (False, searched') -> some rest searched'
      found -> found
    children :: Expression -> [Expression]
    children (ExFormation bds) = [expr | BiTau attr expr <- bds, attr /= AtRho]
    children (ExApplication expr (ArTau _ arg)) = [expr, arg]
    children (ExDispatch expr _) = [expr]
    children (ExPhiMeet _ _ expr) = [expr]
    children (ExPhiAgain _ _ expr) = [expr]
    children _ = []

symbols :: Expression -> [Int]
symbols whole = case goExpr (IntMap.empty, IntSet.empty, []) whole of
  (_, _, found) -> reverse found
  where
    goExpr :: (IntMap.IntMap [Expression], IntSet.IntSet, [Int]) -> Expression -> (IntMap.IntMap [Expression], IntSet.IntSet, [Int])
    goExpr walked@(seen, met, found) term
      | compound term && term `elem` IntMap.findWithDefault [] digest seen = walked
      | compound term = nested (IntMap.insertWith (++) digest [term] seen, met, found) term
      | otherwise = nested walked term
      where
        digest :: Int
        digest = hashExpression term
    compound :: Expression -> Bool
    compound (ExFormation _) = True
    compound (ExApplication _ _) = True
    compound (ExDispatch _ _) = True
    compound _ = False
    nested :: (IntMap.IntMap [Expression], IntSet.IntSet, [Int]) -> Expression -> (IntMap.IntMap [Expression], IntSet.IntSet, [Int])
    nested walked (ExFormation bds) = List.foldl' goBinding walked bds
    nested walked (ExApplication expr arg) = goArgument (goExpr walked expr) arg
    nested walked (ExDispatch expr _) = goExpr walked expr
    nested walked (ExPhiMeet _ _ expr) = goExpr walked expr
    nested walked (ExPhiAgain _ _ expr) = goExpr walked expr
    nested walked _ = walked
    goBinding :: (IntMap.IntMap [Expression], IntSet.IntSet, [Int]) -> Binding -> (IntMap.IntMap [Expression], IntSet.IntSet, [Int])
    goBinding walked (BiTau _ expr) = goExpr walked expr
    goBinding walked@(seen, met, found) (BiLambda (FnSymbol idx))
      | IntSet.member idx met = walked
      | otherwise = (seen, IntSet.insert idx met, idx : found)
    goBinding walked _ = walked
    goArgument :: (IntMap.IntMap [Expression], IntSet.IntSet, [Int]) -> Argument -> (IntMap.IntMap [Expression], IntSet.IntSet, [Int])
    goArgument walked (ArTau _ expr) = goExpr walked expr

lifted :: Int -> Int -> Expression -> Expression
lifted floor' offset = goExpr
  where
    goExpr :: Expression -> Expression
    goExpr (ExFormation bds) = ExFormation (map goBinding bds)
    goExpr (ExApplication expr arg) = ExApplication (goExpr expr) (goArgument arg)
    goExpr (ExDispatch expr attr) = ExDispatch (goExpr expr) attr
    goExpr (ExPhiMeet prefix idx expr) = ExPhiMeet prefix idx (goExpr expr)
    goExpr (ExPhiAgain prefix idx expr) = ExPhiAgain prefix idx (goExpr expr)
    goExpr expr = expr
    goBinding :: Binding -> Binding
    goBinding (BiTau attr expr) = BiTau attr (goExpr expr)
    goBinding (BiLambda (FnSymbol idx)) | idx > floor' = BiLambda (FnSymbol (idx + offset))
    goBinding bd = bd
    goArgument :: Argument -> Argument
    goArgument (ArTau attr expr) = ArTau attr (goExpr expr)

denoted :: Expression -> Maybe Int
denoted = goExpr
  where
    goExpr :: Expression -> Maybe Int
    goExpr (ExFormation bds) = listToMaybe (concatMap goBinding bds)
    goExpr (ExApplication _ (ArTau AtPhi expr)) = goExpr expr
    goExpr (ExApplication expr _) = goExpr expr
    goExpr (ExPhiMeet _ _ expr) = goExpr expr
    goExpr (ExPhiAgain _ _ expr) = goExpr expr
    goExpr _ = Nothing
    goBinding :: Binding -> [Int]
    goBinding (BiLambda (FnSymbol idx)) = [idx]
    goBinding (BiTau AtPhi expr) = maybe [] pure (goExpr expr)
    goBinding _ = []

countNodes :: Expression -> Int
countNodes term = case known term of
  Facts _ _ _ size _ _ _ _ _ -> size

tally :: Expression -> Int
tally (ExFormation bds) = 1 + sum (map nodesInBinding bds) + length bds
  where
    nodesInBinding :: Binding -> Int
    nodesInBinding (BiTau _ expr) = countNodes expr + 2
    nodesInBinding (BiMeta _) = 1
    nodesInBinding (BiAny _) = 1
    nodesInBinding _ = 3
tally (ExApplication expr (ArTau _ expr')) = 4 + countNodes expr + countNodes expr'
tally (ExDispatch expr' _) = 2 + countNodes expr'
tally (ExPhiMeet _ _ expr) = countNodes expr
tally (ExPhiAgain _ _ expr) = countNodes expr
tally _ = 1

inert :: Expression -> Bool
inert term = case known term of
  Facts _ _ _ _ still _ _ _ _ -> still

distinct :: Expression -> Bool
distinct term = case known term of
  Facts _ _ _ _ _ unique _ _ _ -> unique

xiFree :: Expression -> Bool
xiFree term = case known term of
  Facts _ _ _ _ _ _ free _ _ -> free

ground :: Expression -> Bool
ground term = case known term of
  Facts _ _ _ _ _ _ _ solid _ -> solid

unrepeated :: Expression -> Bool
unrepeated (ExFormation bds) = isNothing (repeated bds)
unrepeated _ = True

repeated :: [Binding] -> Maybe Attribute
repeated = go IntMap.empty
  where
    go :: IntMap.IntMap [Attribute] -> [Binding] -> Maybe Attribute
    go _ [] = Nothing
    go seen (bd : rest) = case attributeFromBinding bd of
      Just attr
        | attr `elem` IntMap.findWithDefault [] (key attr) seen -> Just attr
        | otherwise -> go (IntMap.insertWith (++) (key attr) [attr] seen) rest
      Nothing -> go seen rest
    key :: Attribute -> Int
    key (AtLabel label) = T.foldl' (\hash char -> (hash `xor` fromEnum char) * 1099511628211) 14695981039 label
    key (AtMeta meta) = T.length meta
    key _ = 0

attributeFromBinding :: Binding -> Maybe Attribute
attributeFromBinding (BiTau attr _) = Just attr
attributeFromBinding (BiVoid attr) = Just attr
attributeFromBinding (BiDelta _) = Just AtDelta
attributeFromBinding (BiLambda _) = Just AtLambda
attributeFromBinding (BiMeta _) = Nothing
attributeFromBinding (BiAny _) = Nothing

arranged :: [Binding] -> [Binding]
arranged = List.sortOn attributeFromBinding

aligned :: [Binding] -> [Binding] -> ([Binding], [Binding])
aligned left right
  | parallel left right = (left, right)
  | otherwise = (arranged left, arranged right)
  where
    parallel :: [Binding] -> [Binding] -> Bool
    parallel (one : ones) (two : twos) = attributeFromBinding one == attributeFromBinding two && parallel ones twos
    parallel [] [] = True
    parallel _ _ = False

calm :: Expression -> Bool
calm = \case
  ExFormation bds -> settled False False bds
  ExDispatch expr attr -> inert expr && headless expr && plain attr
  ExApplication expr (ArTau attr arg) -> inert expr && headless expr && plain attr && inert arg
  ExXi -> True
  ExRoot -> True
  ExTermination -> True
  ExMeta meta -> isName meta
  _ -> False
  where
    settled :: Bool -> Bool -> [Binding] -> Bool
    settled _ _ [] = True
    settled lambda delta (bd : rest) =
      quiet bd && case bd of
        BiLambda _ -> not delta && settled True delta rest
        BiDelta _ -> not lambda && settled lambda True rest
        _ -> settled lambda delta rest
    quiet :: Binding -> Bool
    quiet (BiTau attr expr) = plain attr && inert expr
    quiet (BiVoid attr) = plain attr
    quiet (BiDelta (BtMeta _)) = False
    quiet (BiDelta (BtAny _)) = False
    quiet (BiDelta _) = True
    quiet (BiLambda (Function _)) = True
    quiet (BiLambda (FnSymbol _)) = True
    quiet _ = False
    headless :: Expression -> Bool
    headless (ExFormation _) = False
    headless ExTermination = False
    headless _ = True
    plain :: Attribute -> Bool
    plain (AtMeta _) = False
    plain (AtAny _) = False
    plain _ = True

absolute :: Expression -> Bool
absolute = \case
  ExFormation _ -> True
  ExRoot -> True
  ExTermination -> True
  ExMeta meta -> isName meta
  ExApplication expr (ArTau _ arg) -> xiFree expr && xiFree arg
  ExDispatch expr _ -> xiFree expr
  _ -> False

concrete :: Expression -> Bool
concrete = \case
  ExFormation _ -> True
  ExRoot -> True
  ExTermination -> True
  ExApplication expr (ArTau _ arg) -> ground expr && ground arg
  ExDispatch expr _ -> ground expr
  _ -> False

matchBaseObject :: Expression -> Maybe T.Text
matchBaseObject (ExDispatch ExRoot (AtLabel label)) = Just label
matchBaseObject _ = Nothing

pattern BaseObject :: T.Text -> Expression
pattern BaseObject label <- (matchBaseObject -> Just label)
  where
    BaseObject label = ExDispatch ExRoot (AtLabel label)

matchDataObject :: Expression -> Maybe (T.Text, Bytes)
matchDataObject (ExApplication outer arg)
  | Just inner <- asBytesArg arg = case (matchOuter outer, matchInner inner) of
      (Just label, Just bts) -> Just (label, bts)
      _ -> Nothing
  where
    asBytesArg :: Argument -> Maybe Expression
    asBytesArg (ArTau AtPhi inner) = Just inner
    asBytesArg (ArTau (AtLabel "as-bytes") inner) = Just inner
    asBytesArg _ = Nothing
    dataArg :: Argument -> Maybe Expression
    dataArg (ArTau AtPhi formation) = Just formation
    dataArg (ArTau (AtLabel "data") formation) = Just formation
    dataArg _ = Nothing
    matchOuter :: Expression -> Maybe T.Text
    matchOuter (BaseObject label) = Just label
    matchOuter (ExPhiAgain _ _ (BaseObject label)) = Just label
    matchOuter _ = Nothing
    matchInner :: Expression -> Maybe Bytes
    matchInner (ExPhiAgain _ _ inner') = matchInner inner'
    matchInner inner' = matchInner' inner'
    matchInner' :: Expression -> Maybe Bytes
    matchInner' (ExApplication bytes arg')
      | Just formation <- dataArg arg' = case (matchesBytes bytes, matchFormation formation) of
          (True, Just bts) -> Just bts
          _ -> Nothing
    matchInner' _ = Nothing
    matchesBytes :: Expression -> Bool
    matchesBytes (BaseObject "bytes") = True
    matchesBytes (ExPhiAgain _ _ (BaseObject "bytes")) = True
    matchesBytes _ = False
    matchFormation :: Expression -> Maybe Bytes
    matchFormation (ExFormation [BiDelta bts]) = Just bts
    matchFormation (ExPhiAgain _ _ (ExFormation [BiDelta bts])) = Just bts
    matchFormation _ = Nothing
matchDataObject _ = Nothing

pattern DataString :: Bytes -> Expression
pattern DataString bts = DataObject "string" bts

pattern DataNumber :: Bytes -> Expression
pattern DataNumber bts = DataObject "number" bts

pattern DataObject :: T.Text -> Bytes -> Expression
pattern DataObject label bts <- (matchDataObject -> Just (label, bts))
  where
    DataObject label bts =
      ExApplication (BaseObject label) (ArTau AtPhi (dataBytes bts))

dataBytes :: Bytes -> Expression
dataBytes bts =
  ExApplication
    (BaseObject "bytes")
    (ArTau AtPhi (ExFormation [BiDelta bts]))
