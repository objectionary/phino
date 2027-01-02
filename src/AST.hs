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
  , Locator (..)
  , Expression
    ( ExFormation
    , ExLocator
    , ExXi
    , ExRoot
    , ExTermination
    , ExApplication
    , ExDispatch
    , ExMeta
    , ExAny
    , ExPhiMeet
    , ExPhiAgain
    , ExBytes
    , BaseObject
    , DataString
    , DataNumber
    , DataObject
    )
  , Argument (..)
  , Pair (..)
  , Binding (BiPair, BiTau, BiVoid, BiDelta, BiLambda, BiIncomplete, BiMeta, BiAny)
  , Bytes (..)
  , Attribute (..)
  , Function (..)
  , hashExpression
  , hashShape
  , inert
  , xiFree
  , ground
  , mute
  , bottomless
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
  , boxed
  , intact
  , relocated
  , suffixed
  , isName
  , unfilled
  , symbols
  , symbols'
  , lifted
  , denoted
  , NodeCount (..)
  , countNodes
  , matchBaseObject
  , matchDataObject
  , dataBytes
  )
where

import Control.Monad (guard)
import Data.Bits (shiftR, xor)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing, listToMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word64)
import GHC.Generics (Generic)
import Numeric.Natural (Natural)
import Pointer (identical)

data Slot = Slot Text Int
  deriving (Eq, Ord, Show)

data Locator = Root | Xi
  deriving (Eq, Show)

data Expression
  = Formed Facts [Binding]
  | ExLocator Locator
  | ExTermination
  | Applied Facts Expression Argument
  | Dispatched Facts Expression Attribute
  | ExMeta Text
  | ExAny Slot
  | ExPhiMeet (Maybe String) Int Expression
  | ExPhiAgain (Maybe String) Int Expression
  | ExBytes Bytes

newtype NodeCount = NodeCount {unNodeCount :: Natural}
  deriving (Eq, Ord, Show)

data Facts = Facts !Int !Int Int !NodeCount !Bool !Bool !Bool !Bool !Bool !Bool

{-# COMPLETE
  ExFormation
  , ExLocator
  , ExTermination
  , ExApplication
  , ExDispatch
  , ExMeta
  , ExAny
  , ExPhiMeet
  , ExPhiAgain
  , ExBytes
  #-}
{-# COMPLETE
  ExFormation
  , ExXi
  , ExRoot
  , ExTermination
  , ExApplication
  , ExDispatch
  , ExMeta
  , ExAny
  , ExPhiMeet
  , ExPhiAgain
  , ExBytes
  #-}

pattern ExRoot :: Expression
pattern ExRoot = ExLocator Root

pattern ExXi :: Expression
pattern ExXi = ExLocator Xi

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

relocated :: Expression -> Binding -> Expression
relocated whole@(Formed facts bds) chosen = case break (== chosen) bds of
  (before, found : after@(_ : _)) -> Formed facts (before ++ after ++ [found])
  _ -> whole
relocated whole _ = whole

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
established term =
  Facts
    (layer quick id hashExpression term)
    (layer sturdy id hashSeal term)
    (layer quick (const 0) hashShape term)
    (tally term)
    (calm term)
    (unrepeated term)
    (absolute term)
    (concrete term)
    (silent term)
    (unbroken term)

instance Eq Expression where
  left == right
    | identical left right = True
    | otherwise = case (left, right) of
        (Formed facts _, Formed facts' _) -> sealed facts facts'
        (Applied facts _ _, Applied facts' _ _) -> sealed facts facts'
        (Dispatched facts _ _, Dispatched facts' _ _) -> sealed facts facts'
        (ExPhiMeet prefix idx expr, ExPhiMeet prefix' idx' expr') -> prefix == prefix' && idx == idx' && expr == expr'
        (ExPhiAgain prefix idx expr, ExPhiAgain prefix' idx' expr') -> prefix == prefix' && idx == idx' && expr == expr'
        (ExLocator a, ExLocator b) -> a == b
        (ExTermination, ExTermination) -> True
        (ExMeta meta, ExMeta meta') -> meta == meta'
        (ExAny slot, ExAny slot') -> slot == slot'
        (ExBytes bts, ExBytes bts') -> bts == bts'
        _ -> False
    where
      sealed :: Facts -> Facts -> Bool
      sealed (Facts digest seal _ _ _ _ _ _ _ _) (Facts digest' seal' _ _ _ _ _ _ _ _) = digest == digest' && seal == seal'

instance Ord Expression where
  compare left right
    | identical left right = EQ
    | otherwise = ordered left right
    where
      ordered :: Expression -> Expression -> Ordering
      ordered one@(ExFormation bds) two@(ExFormation bds')
        | one == two = EQ
        | otherwise =
            compare (hashExpression one) (hashExpression two) <> compare (arranged bds) (arranged bds')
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
    ExApplication expr arg ->
      showParen
        (prec > 10)
        (showString "ExApplication " . showsPrec 11 expr . showChar ' ' . showsPrec 11 arg)
    ExDispatch expr attr ->
      showParen
        (prec > 10)
        (showString "ExDispatch " . showsPrec 11 expr . showChar ' ' . showsPrec 11 attr)
    ExMeta meta -> showParen (prec > 10) (showString "ExMeta " . showsPrec 11 meta)
    ExAny slot -> showParen (prec > 10) (showString "ExAny " . showsPrec 11 slot)
    ExPhiMeet prefix idx expr ->
      showParen
        (prec > 10)
        ( showString "ExPhiMeet "
            . showsPrec 11 prefix
            . showChar ' '
            . showsPrec 11 idx
            . showChar ' '
            . showsPrec 11 expr
        )
    ExPhiAgain prefix idx expr ->
      showParen
        (prec > 10)
        ( showString "ExPhiAgain "
            . showsPrec 11 prefix
            . showChar ' '
            . showsPrec 11 idx
            . showChar ' '
            . showsPrec 11 expr
        )
    ExBytes bts -> showParen (prec > 10) (showString "ExBytes " . showsPrec 11 bts)

data Argument
  = ArTau Attribute Expression
  deriving (Eq, Ord, Show, Generic)

data Pair
  = PaTau Argument
  | PaVoid Attribute
  | PaDelta Bytes
  | PaLambda Function
  | PaIncomplete Attribute Function
  deriving (Eq, Ord, Show, Generic)

data Binding
  = BiPair Pair
  | BiMeta Text
  | BiAny Slot
  deriving (Eq, Ord, Generic)

{-# COMPLETE BiTau, BiVoid, BiDelta, BiLambda, BiMeta, BiAny #-}

pattern BiTau :: Attribute -> Expression -> Binding
pattern BiTau attr expr = BiPair (PaTau (ArTau attr expr))

pattern BiVoid :: Attribute -> Binding
pattern BiVoid attr = BiPair (PaVoid attr)

pattern BiDelta :: Bytes -> Binding
pattern BiDelta bytes = BiPair (PaDelta bytes)

pattern BiLambda :: Function -> Binding
pattern BiLambda func <- BiPair (functionOf -> Just func)
  where
    BiLambda func = BiPair (PaLambda func)

functionOf :: Pair -> Maybe Function
functionOf (PaLambda func) = Just func
functionOf (PaIncomplete _ func) = Just func
functionOf _ = Nothing

pattern BiIncomplete :: Attribute -> Function -> Binding
pattern BiIncomplete attr func = BiPair (PaIncomplete attr func)

instance Show Binding where
  showsPrec prec bd = showParen (prec > 10) $ case bd of
    BiTau attr expr -> showString "BiTau " . showsPrec 11 attr . showChar ' ' . showsPrec 11 expr
    BiVoid attr -> showString "BiVoid " . showsPrec 11 attr
    BiDelta bytes -> showString "BiDelta " . showsPrec 11 bytes
    BiLambda func -> showString "BiLambda " . showsPrec 11 func
    BiMeta name -> showString "BiMeta " . showsPrec 11 name
    BiAny slot -> showString "BiAny " . showsPrec 11 slot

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
  Facts digest _ _ _ _ _ _ _ _ _ -> digest

hashSeal :: Expression -> Int
hashSeal term = case known term of
  Facts _ seal _ _ _ _ _ _ _ _ -> seal

hashShape :: Expression -> Int
hashShape term = case known term of
  Facts _ _ shape _ _ _ _ _ _ _ -> shape

isName :: Text -> Bool
isName = T.isPrefixOf "n·"

unfilled :: Expression -> Bool
unfilled (ExMeta name) = "n·⊥" `T.isPrefixOf` name
unfilled _ = False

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
      ExFormation bds ->
        close
          (step (step hash 1) (List.foldl' (\total bd -> total + seal (goBinding offset bd)) 0 bds))
          (length bds)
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
      BiIncomplete attr func -> goFunction (goAttribute (step hash 41) attr) func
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

placewise ::
  (Text -> Maybe Expression) ->
  (Expression -> Expression -> Bool) ->
  Expression ->
  Expression ->
  Maybe (Map.Map Int [(Expression, Expression)])
placewise look place one two = case matching look loose Map.empty one two of
  (Just _, swaps) -> Just swaps
  (Nothing, _) -> Nothing
  where
    loose ::
      Expression ->
      Expression ->
      Map.Map Int [(Expression, Expression)] ->
      (Maybe Bool, Map.Map Int [(Expression, Expression)])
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
strict left right kept = (True <$ guard (mute left && left == right), kept)

type Pairing = (Map.Map Int Int, Map.Map Int Int, Met)

data Met = Met !(Set.Set (Text, Text)) !(IntMap.IntMap [(Expression, Expression)])

matching ::
  forall state.
  (Text -> Maybe Expression) ->
  (Expression -> Expression -> state -> (Maybe Bool, state)) ->
  state ->
  Expression ->
  Expression ->
  (Maybe (Map.Map Int Int, Map.Map Int Int), state)
matching look loose initial one two = case goExpr (Map.empty, Map.empty, Met Set.empty IntMap.empty) one two initial of
  (found, final) -> ((\(forward, backward, _) -> (forward, backward)) <$> found, final)
  where
    goExpr :: Pairing -> Expression -> Expression -> state -> (Maybe Pairing, state)
    goExpr pairing left right kept = case loose left right kept of
      (Just True, kept') -> (Just pairing, kept')
      (Just False, kept') -> (Nothing, kept')
      (Nothing, kept')
        | faced pairing left right -> (Just pairing, kept')
        | otherwise -> goStrict (facing pairing left right) left right kept'
    faced :: Pairing -> Expression -> Expression -> Bool
    faced (_, _, Met _ parts) left right = compound left && (left, right) `elem` IntMap.findWithDefault [] (hashExpression left) parts
    facing :: Pairing -> Expression -> Expression -> Pairing
    facing pairing@(forward, backward, Met names parts) left right
      | compound left =
          (forward, backward, Met names (IntMap.insertWith (++) (hashExpression left) [(left, right)] parts))
      | otherwise = pairing
    goStrict :: Pairing -> Expression -> Expression -> state -> (Maybe Pairing, state)
    goStrict pairing@(forward, backward, Met names parts) (ExMeta left) (ExMeta right) kept
      | Set.member (left, right) names = (Just pairing, kept)
      | Just left' <- look left
      , Just right' <- look right =
          goExpr (forward, backward, Met (Set.insert (left, right) names) parts) left' right' kept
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
    goBinding pairing (BiPair (PaTau left)) (BiPair (PaTau right)) kept = goArgument pairing left right kept
    goBinding pairing (BiLambda (FnSymbol left)) (BiLambda (FnSymbol right)) kept = (twinned pairing left right, kept)
    goBinding pairing left right kept = (same pairing left right, kept)
    goArgument :: Pairing -> Argument -> Argument -> state -> (Maybe Pairing, state)
    goArgument pairing (ArTau attr left) (ArTau attr' right) kept
      | attr == attr' = goExpr pairing left right kept
    goArgument pairing left right kept = (same pairing left right, kept)
    goList ::
      (Pairing -> item -> item -> state -> (Maybe Pairing, state)) ->
      Pairing ->
      [item] ->
      [item] ->
      state ->
      (Maybe Pairing, state)
    goList _ pairing [] [] kept = (Just pairing, kept)
    goList walk pairing (left : lefts) (right : rights) kept = chained (walk pairing left right kept) (\next -> goList walk next lefts rights)
    goList _ _ _ _ kept = (Nothing, kept)
    chained ::
      (Maybe Pairing, state) -> (Pairing -> state -> (Maybe Pairing, state)) -> (Maybe Pairing, state)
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

compound :: Expression -> Bool
compound (ExFormation _) = True
compound (ExApplication _ _) = True
compound (ExDispatch _ _) = True
compound _ = False

symbols :: Expression -> [Int]
symbols = symbols' (const Nothing)

symbols' :: (T.Text -> Maybe Expression) -> Expression -> [Int]
symbols' look whole = case goExpr (IntMap.empty, IntSet.empty, []) whole of
  (_, _, found) -> reverse found
  where
    goExpr ::
      (IntMap.IntMap [Expression], IntSet.IntSet, [Int]) ->
      Expression ->
      (IntMap.IntMap [Expression], IntSet.IntSet, [Int])
    goExpr walked@(seen, met, found) term
      | mute term = walked
      | compound term && term `elem` IntMap.findWithDefault [] digest seen = walked
      | compound term = nested (IntMap.insertWith (++) digest [term] seen, met, found) term
      | otherwise = nested walked term
      where
        digest :: Int
        digest = hashExpression term
    nested ::
      (IntMap.IntMap [Expression], IntSet.IntSet, [Int]) ->
      Expression ->
      (IntMap.IntMap [Expression], IntSet.IntSet, [Int])
    nested walked (ExFormation bds) = List.foldl' goBinding walked bds
    nested walked (ExApplication expr arg) = goArgument (goExpr walked expr) arg
    nested walked (ExDispatch expr _) = goExpr walked expr
    nested walked (ExPhiMeet _ _ expr) = goExpr walked expr
    nested walked (ExPhiAgain _ _ expr) = goExpr walked expr
    nested walked (ExMeta name) = maybe walked (goExpr walked) (look name)
    nested walked _ = walked
    goBinding ::
      (IntMap.IntMap [Expression], IntSet.IntSet, [Int]) ->
      Binding ->
      (IntMap.IntMap [Expression], IntSet.IntSet, [Int])
    goBinding walked (BiPair (PaTau arg)) = goArgument walked arg
    goBinding walked@(seen, met, found) (BiLambda (FnSymbol idx))
      | IntSet.member idx met = walked
      | otherwise = (seen, IntSet.insert idx met, idx : found)
    goBinding walked _ = walked
    goArgument ::
      (IntMap.IntMap [Expression], IntSet.IntSet, [Int]) ->
      Argument ->
      (IntMap.IntMap [Expression], IntSet.IntSet, [Int])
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
    goBinding (BiPair (PaTau arg)) = BiPair (PaTau (goArgument arg))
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

countNodes :: Expression -> NodeCount
countNodes term = case known term of
  Facts _ _ _ size _ _ _ _ _ _ -> size

tally :: Expression -> NodeCount
tally (ExFormation bds) = NodeCount (1 + sum (map ((+ 1) . nodesInBinding) bds))
  where
    nodesInBinding :: Binding -> Natural
    nodesInBinding (BiTau _ expr) = unNodeCount (countNodes expr) + 2
    nodesInBinding (BiMeta _) = 1
    nodesInBinding (BiAny _) = 1
    nodesInBinding _ = 3
tally (ExApplication expr (ArTau _ expr')) = NodeCount (4 + unNodeCount (countNodes expr) + unNodeCount (countNodes expr'))
tally (ExDispatch expr' _) = NodeCount (2 + unNodeCount (countNodes expr'))
tally (ExPhiMeet _ _ expr) = countNodes expr
tally (ExPhiAgain _ _ expr) = countNodes expr
tally _ = NodeCount 1

inert :: Expression -> Bool
inert term = case known term of
  Facts _ _ _ _ still _ _ _ _ _ -> still

distinct :: Expression -> Bool
distinct term = case known term of
  Facts _ _ _ _ _ unique _ _ _ _ -> unique

xiFree :: Expression -> Bool
xiFree term = case known term of
  Facts _ _ _ _ _ _ free _ _ _ -> free

ground :: Expression -> Bool
ground term = case known term of
  Facts _ _ _ _ _ _ _ solid _ _ -> solid

mute :: Expression -> Bool
mute term = case known term of
  Facts _ _ _ _ _ _ _ _ quiet _ -> quiet

bottomless :: Expression -> Bool
bottomless term = case known term of
  Facts _ _ _ _ _ _ _ _ _ whole -> whole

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
  ExLocator _ -> True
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

silent :: Expression -> Bool
silent = \case
  ExFormation bds -> all still bds
  ExApplication expr (ArTau _ arg) -> mute expr && mute arg
  ExDispatch expr _ -> mute expr
  ExPhiMeet _ _ expr -> mute expr
  ExPhiAgain _ _ expr -> mute expr
  ExMeta meta -> not (isName meta)
  _ -> True
  where
    still :: Binding -> Bool
    still (BiTau _ expr) = mute expr
    still (BiLambda (FnSymbol _)) = False
    still _ = True

unbroken :: Expression -> Bool
unbroken = \case
  ExFormation bds -> all whole bds
  ExTermination -> False
  ExApplication expr (ArTau _ arg) -> bottomless expr && bottomless arg
  ExDispatch expr _ -> bottomless expr
  ExPhiMeet _ _ expr -> bottomless expr
  ExPhiAgain _ _ expr -> bottomless expr
  _ -> True
  where
    whole :: Binding -> Bool
    whole (BiTau _ expr) = bottomless expr
    whole _ = True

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
