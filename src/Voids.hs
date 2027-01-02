{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module Voids
  ( Voids
  , Marks
  , version
  , faded
  , holders
  , imprinted
  , kept
  , legible
  , marked
  , marks
  , origins
  , advanced
  , literal
  , originalName
  , delayed
  , delay
  , namedBottom
  , novel
  , overlaid
  , seeded
  , faceless
  , doubtful
  , dubbed
  , dubbedWith
  , doored
  , remade
  , revealed
  , revived
  , blamed
  , bottomed
  , brands
  , shed
  , shedding
  , silent
  , concealed
  , disclosed
  , surviving
  , swapped
  , exchanges
  , unprinted
  , vacated
  , trialVoids
  , voids
  , witnessed
  ) where

import AST
import Control.Monad (forM_, mfilter, unless, when)
import Control.Monad.Trans.State.Strict (State, evalState, execState, gets, modify', runState)
import Data.Bifunctor (first, second)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.IntMap.Strict as IntMap
import Data.List (find, mapAccumL, nub)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Traversable (mapAccumM)
import Deps (substituted, substitutedAll)
import Replacer (replaceEverywhere)

type Index value = IntMap.IntMap [(Expression, value)]

type Table = Index Expression

type Veil = Map.Map Expression (Int, Expression)

data Store = Store
  { _origins :: !(IORef Marks)
  , _delayed :: !Table
  , _versions :: !Table
  , _count :: !Int
  , _sources :: !(Index Int)
  , _shed :: !Shapes
  , _literals :: !Table
  , _prints :: !Table
  , _filed :: !Table
  , _settled :: !Table
  , _stale :: !Bool
  , _veiled :: !Veil
  , _concealed :: !(Map.Map Expression Expression)
  }

type Shapes = Map.Map (Set.Set Attribute) (Set.Set Attribute)

data Voids = Voids (IORef Store) Bool

data Vacating = Vacating
  { _done :: !Table
  , _next :: !Int
  , _reads :: ![(Int, Expression)]
  , _steady :: ![Expression]
  }

data Marks = Marks Table Int (Set.Set (Set.Set Attribute))

type Overlay = IntMap.IntMap [(([Expression], Expression), Expression)]

data Chain = Chain Expression [Argument] [Argument] Bool

anonymous :: Expression
anonymous = ExMeta "n·⊥"

namedBottom :: Expression -> Bool
namedBottom term = unfilled term && term /= anonymous

marks :: Marks
marks = Marks IntMap.empty 0 Set.empty

mark :: Attribute
mark = AtLabel "n·∅"

isMark :: Binding -> Bool
isMark bd = attributeFromBinding bd == Just mark

voids :: IO Voids
voids = do
  table <- newIORef marks
  (`Voids` False)
    <$> newIORef
      ( Store
          table
          IntMap.empty
          IntMap.empty
          0
          IntMap.empty
          Map.empty
          IntMap.empty
          IntMap.empty
          IntMap.empty
          IntMap.empty
          False
          Map.empty
          Map.empty
      )

trialVoids :: Voids -> IO (Voids, IO ())
trialVoids (Voids store quiet) = do
  before <- readIORef store
  table <- newIORef =<< readIORef before._origins
  trial <- newIORef before{_origins = table}
  let publish = do
        after <- readIORef trial
        readIORef table >>= writeIORef before._origins
        writeIORef store after{_origins = before._origins}
  pure (Voids trial quiet, publish)

origins :: Voids -> IO (IORef Marks)
origins (Voids store _) = _origins <$> readIORef store

delayed :: Voids -> Expression -> IO (Maybe Expression)
delayed (Voids store _) name = seek name . _delayed <$> readIORef store

delay :: Voids -> Expression -> Expression -> IO ()
delay (Voids store _) name body = atomicModifyIORef' store (\known -> (known{_delayed = put name body known._delayed}, ()))

literal :: Expression -> Expression
literal = go Set.empty
  where
    go :: Set.Set Attribute -> Expression -> Expression
    go filled term@(ExFormation bds) =
      ExFormation ([BiTau mark original | not (empties term `Set.isSubsetOf` filled)] ++ map binding bds)
    go _ (ExDispatch inner attr) = ExDispatch (literal inner) attr
    go filled (ExApplication inner (ArTau attr body)) = ExApplication (go (Set.insert attr filled) inner) (ArTau attr (literal body))
    go _ term = term
    binding :: Binding -> Binding
    binding (BiTau attr body) = BiTau attr (literal body)
    binding bd = bd

originalName :: T.Text
originalName = "n·∅whole"

original :: Expression
original = ExMeta originalName

witnessed :: Voids -> IO Bool
witnessed (Voids store _) = (\known -> known._count > 0) <$> readIORef store

silent :: Voids -> Voids
silent (Voids store _) = Voids store True

concealed :: Voids -> Expression -> Expression -> Maybe Expression -> IO ()
concealed (Voids _ False) _ _ _ = pure ()
concealed (Voids store True) name term shadow = atomicModifyIORef' store keep
  where
    keep known
      | not (Map.null known._veiled)
      , Just result <- case term of
          ExMeta _ -> Map.lookup term known._concealed
          _ -> mfilter ((== term) . bottomed) shadow
      , any (`Map.member` known._veiled) (gathered mute [result]) =
          (known{_concealed = Map.insert name result known._concealed}, ())
      | otherwise = (known, ())

disclosed :: Voids -> Expression -> IO (Maybe (Expression, [(Expression, Expression)]))
disclosed (Voids _ True) _ = pure Nothing
disclosed (Voids store False) name = atomicModifyIORef' store $ \known ->
  case Map.updateLookupWithKey (\_ _ -> Nothing) name known._concealed of
    (Nothing, _) -> (known, Nothing)
    (Just shadow, rest) ->
      let (remaining, found) =
            execState
              (unless (Map.null known._veiled) (mapM_ disclose (gathered mute [shadow])))
              (known._veiled, IntMap.empty)
       in ( known{_concealed = rest, _veiled = remaining, _stale = known._stale || not (IntMap.null found)}
          , if IntMap.null found then Nothing else Just (shadow, IntMap.elems found)
          )
  where
    disclose :: Expression -> State (Veil, IntMap.IntMap (Expression, Expression)) ()
    disclose term = do
      source <- gets (Map.lookup term . fst)
      forM_ source $ \(index, origin) -> do
        modify' (first (Map.delete term))
        mapM_ disclose (gathered mute [origin])
        modify' (second (IntMap.insert index (term, origin)))

seek :: Expression -> Index value -> Maybe value
seek term = lookup term . IntMap.findWithDefault [] (hashExpression term)

put :: Expression -> value -> Index value -> Index value
put term made =
  IntMap.alter
    (Just . ((term, made) :) . filter ((/= term) . fst) . fromMaybe [])
    (hashExpression term)

emptying :: Expression -> Bool
emptying (ExDispatch (ExFormation bds) attr) = BiVoid attr `elem` bds
emptying _ = False

version :: Voids -> (Expression -> Expression) -> Expression -> IO (Maybe Argument)
version (Voids store _) naming term = given naming term . _versions <$> readIORef store

given :: (Expression -> Expression) -> Expression -> Table -> Maybe Argument
given naming term table = case nub (map passed (mapMaybe (`seek` table) (nub [term, named term]))) of
  [Just arg] -> Just arg
  _ -> Nothing
  where
    passed :: Expression -> Maybe Argument
    passed (ExApplication _ arg@(ArTau _ body)) | unfilled body = Just arg
    passed _ = Nothing
    named :: Expression -> Expression
    named (ExApplication inner arg) = ExApplication (named inner) arg
    named inner = naming inner

kept :: Voids -> Expression -> Expression -> IO Expression
kept (Voids store quiet) holder shape = atomicModifyIORef' store $ \known ->
  let stored = maybe shape met (seek holder known._versions)
   in (known{_versions = put holder stored known._versions, _stale = known._stale || quiet}, stored)
  where
    met :: Expression -> Expression
    met found = meet holder found shape

meet :: Expression -> Expression -> Expression -> Expression
meet _ (ExFormation left) (ExFormation right) = ExFormation (map agreed left)
  where
    agreed :: Binding -> Binding
    agreed (BiTau attr body)
      | Just body == lookup attr [(attr', body') | BiTau attr' body' <- right] = BiTau attr body
      | otherwise = BiTau attr ExTermination
    agreed bd = bd
meet _ (ExApplication inner (ArTau attr body)) (ExApplication _ (ArTau _ body'))
  | body == body' = ExApplication inner (ArTau attr body)
  | otherwise = ExApplication inner (ArTau attr ExTermination)
meet holder left right
  | left == right = left
  | otherwise = holder

vacated ::
  Voids -> Marks -> [Expression] -> Expression -> IO (Expression, [(Expression, Expression)])
vacated (Voids store quiet) table redexes whole = atomicModifyIORef' store $ \known ->
  let (made, Vacating _ next found steady) =
        runState
          (go known whole)
          (Vacating (if null redexes then known._settled else known._prints) known._count [] [])
      veiled = foldr (hidden known) known._veiled found
   in ( known
          { _count = next
          , _veiled = veiled
          , _stale = known._stale || not (known._veiled `Map.isSubmapOf` veiled)
          , _sources = foldr filed known._sources found
          , _settled = foldr (\term -> put term term) known._settled steady
          }
      , (made, map (first title) (reverse found))
      )
  where
    title :: Int -> Expression
    title = ExMeta . T.pack . ("n·⊥" ++) . show
    hidden :: Store -> (Int, Expression) -> Veil -> Veil
    hidden known pair@(index, source) names
      | headed source `Map.member` names || (quiet && isNothing (seek source known._sources)) =
          Map.insert (title index) pair names
      | quiet = names
      | otherwise = Map.delete (title index) names
    filed :: (Int, Expression) -> Index Int -> Index Int
    filed (index, source) sources = maybe (put source index sources) (const sources) (seek source sources)
    headed :: Expression -> Expression
    headed (ExApplication inner _) = headed inner
    headed term = term
    go :: Store -> Expression -> State Vacating Expression
    go known term
      | mute term && (null redexes || inert term) = pure term
      | otherwise = gets (seek term . _done) >>= maybe (changed known term) pure
    changed :: Store -> Expression -> State Vacating Expression
    changed known term = do
      made <- maybe (inside known term) (named known) (chain term)
      made
        <$ modify'
          ( \state ->
              state
                { _done = put term made state._done
                , _steady = [term | null redexes, made == term] ++ state._steady
                }
          )
    named :: Store -> Chain -> State Vacating Expression
    named known (Chain redex args rest _) = do
      spelled <- foldl ExApplication redex <$> mapM (argument known) (reverse args)
      mapM_ (argument known) rest
      if emptying redex || (unfilled redex && redex /= anonymous && not (null args))
        then maybe (pure anonymous) (titled known) (owned known table spelled)
        else pure (if unfilled redex then redex else anonymous)
    titled :: Store -> Expression -> State Vacating Expression
    titled known source =
      fmap title $
        gets (find ((== source) . snd) . _reads)
          >>= maybe (maybe fresh reused (seek source known._sources)) (pure . fst)
      where
        reused :: Int -> State Vacating Int
        reused index = index <$ modify' (\state -> state{_reads = (index, source) : state._reads})
        fresh :: State Vacating Int
        fresh = do
          index <- gets _next
          index <$ modify' (\state -> state{_next = state._next + 1, _reads = (index, source) : state._reads})
    chain :: Expression -> Maybe Chain
    chain term
      | unfilled term = Just (Chain term [] [] True)
      | akin term && bottomed term `elem` redexes = Just (Chain term [] [] True)
    chain (ExDispatch inner _) = (\(Chain redex args rest _) -> Chain redex args rest False) <$> chain inner
    chain (ExApplication inner arg@(ArTau attr _)) =
      ( \(Chain redex args rest open) ->
          if open && attr /= AtRho
            then Chain redex (arg : args) rest open
            else Chain redex args (arg : rest) open
      )
        <$> chain inner
    chain _ = Nothing
    akin :: Expression -> Bool
    akin term = or [shape term == shape redex | redex <- redexes]
    shape :: Expression -> Maybe (Bool, Attribute)
    shape (ExDispatch _ attr) = Just (True, attr)
    shape (ExApplication _ (ArTau attr _)) = Just (False, attr)
    shape _ = Nothing
    inside :: Store -> Expression -> State Vacating Expression
    inside known term@(ExFormation bds) = intact bds term ExFormation <$> mapM (binding known) bds
    inside known term@(ExApplication inner arg) =
      intact (inner, arg) term (uncurry ExApplication) <$> ((,) <$> go known inner <*> argument known arg)
    inside known term@(ExDispatch inner attr) = intact inner term (`ExDispatch` attr) <$> go known inner
    inside _ term = pure term
    binding :: Store -> Binding -> State Vacating Binding
    binding known bd@(BiTau attr body) = intact body bd (BiTau attr) <$> go known body
    binding _ bd = pure bd
    argument :: Store -> Argument -> State Vacating Argument
    argument known arg@(ArTau attr body) = intact body arg (ArTau attr) <$> go known body

owned :: Store -> Marks -> Expression -> Maybe Expression
owned known table = fmap unmarked . go
  where
    go :: Expression -> Maybe Expression
    go (ExApplication inner arg) = (`ExApplication` arg) <$> go inner
    go (ExDispatch target attr) =
      (`ExDispatch` attr) <$> case markOf target of
        Just name | name == original -> Just target
        Just name -> widened table target name
        Nothing -> mfilter (not . handed known._shed) (Just target)
    go term = Just term

handed :: Shapes -> Expression -> Bool
handed shapes term = maybe False (empties term `Set.isSubsetOf`) (Map.lookup (labels term) shapes)

labels :: Expression -> Set.Set Attribute
labels (ExFormation bds) = Set.fromList (filter (`notElem` [AtDelta, AtLambda, mark]) (mapMaybe attributeFromBinding bds))
labels _ = Set.empty

empties :: Expression -> Set.Set Attribute
empties (ExFormation bds) = Set.fromList [attr | BiVoid attr <- bds]
empties _ = Set.empty

shaped :: [Expression] -> Shapes
shaped terms = Map.fromListWith Set.union [(labels term, empties term) | term <- terms, hollow term]

markOf :: Expression -> Maybe Expression
markOf (ExFormation bds) = listToMaybe [name | BiTau attr name <- bds, attr == mark]
markOf _ = Nothing

widened :: Marks -> Expression -> Expression -> Maybe Expression
widened (Marks table _ _) target name = case seek target table of
  Just wide -> Just wide
  Nothing -> seek name table >>= (\wide -> restored False wide target)

advanced :: Expression -> Marks -> Marks
advanced term (Marks table count doors) = Marks (foldr keep table (brands [term])) count doors
  where
    keep :: Expression -> Table -> Table
    keep part known = case markOf part >>= (`seek` table) >>= (\wide -> restored True wide part) of
      Just whole -> put part whole known
      Nothing -> known

restored :: Bool -> Expression -> Expression -> Maybe Expression
restored traced (ExFormation wide) (ExFormation bds)
  | all supported (Map.toList kept') =
      Just (ExFormation [fromMaybe bd (attributeFromBinding bd >>= (`Map.lookup` kept')) | bd <- wide])
  where
    kept' :: Map.Map Attribute Binding
    kept' = Map.fromList [(attr, bd) | bd <- bds, Just attr <- [attributeFromBinding bd], attr /= mark]
    previous :: Map.Map Attribute Binding
    previous = Map.fromList [(attr, bd) | bd <- wide, Just attr <- [attributeFromBinding bd]]
    supported :: (Attribute, Binding) -> Bool
    supported (attr, bd) = case (Map.lookup attr previous, bd) of
      (Just (BiVoid _), BiTau _ _) -> traced
      (Just (BiTau _ old), BiTau _ new) -> traced || bottomed old == bottomed new
      (old, _) -> old == Just bd
restored _ _ _ = Nothing

marked ::
  (Expression -> Expression -> IO Expression) ->
  Expression ->
  (Expression, [(Expression, Expression)]) ->
  Marks ->
  IO (Expression, Marks)
marked placing before (after, pairs) table = do
  (table', objects) <- mapAccumM step table pairs
  pure
    ( if objects == map snd pairs
        then after
        else replaceEverywhere (before, map fst pairs, map const objects)
    , table'
    )
  where
    step :: Marks -> (Expression, Expression) -> IO (Marks, Expression)
    step known (redex@(ExDispatch whole@(ExFormation bds) attr), object)
      | shedding redex
      , maybe True (== original) (markOf whole)
      , [body] <- [body | BiTau attr' body <- bds, attr' == attr] = do
          let rest = [bd | bd <- bds, attributeFromBinding bd /= Just attr]
              (name, known') = titled known (unmarked whole)
          plain <- placing body (ExFormation rest)
          made <- placing body (ExFormation (BiTau mark name : filter (not . isMark) rest))
          pure (known', replanted plain made object)
    step known (_, object) = pure (known, object)
    replanted :: Expression -> Expression -> Expression -> Expression
    replanted plain made object
      | object == plain = made
    replanted plain made (ExApplication inner arg)
      | inner == plain = ExApplication made arg
    replanted _ _ object = object
    titled :: Marks -> Expression -> (Expression, Marks)
    titled known@(Marks names count doors) whole =
      maybe
        (name, Marks (put name whole (put whole name names)) (count + 1) doors)
        (,known)
        (seek whole names)
      where
        name :: Expression
        name = ExMeta (T.pack ("n·∅" ++ show count))

shedding :: Expression -> Bool
shedding (ExDispatch (ExFormation bds) attr) = or [not (xiFree body) | BiTau attr' body <- bds, attr' == attr] && hollow (ExFormation bds)
shedding _ = False

shed :: Voids -> [Expression] -> IO ()
shed (Voids store _) terms =
  unless
    (Map.null found)
    (atomicModifyIORef' store (\known -> (known{_shed = Map.unionWith Set.union known._shed found}, ())))
  where
    found :: Shapes
    found = shaped terms

remade :: [Expression] -> [Expression] -> [Expression]
remade olds news = [new | new <- news, hollow new, any (\old -> hollow old && not (handed (shaped [old]) new)) olds]

hollow :: Expression -> Bool
hollow (ExFormation bds) = not (null [() | BiVoid _ <- bds])
hollow _ = False

brands :: [Expression] -> [Expression]
brands = filter (isJust . markOf) . gathered mute

doored :: (Expression -> Expression) -> [Expression] -> Marks -> (Marks, [Expression])
doored naming redexes (Marks names count rests) = (Marks names count (foldr Set.insert rests left), spelled)
  where
    left :: [Set.Set Attribute]
    left = [Set.delete attr (labels whole) | redex@(ExDispatch whole attr) <- redexes, shedding redex]
    spelled :: [Expression]
    spelled =
      [ whole
      | ExDispatch whole _ <- redexes
      , hollow whole
      , labels whole `Set.member` rests
      , naming whole /= whole
      ]

surviving :: Marks -> [Expression] -> Bool
surviving (Marks _ _ rests) terms =
  not (Set.null rests)
    && or [labels part `Set.member` rests | part <- gathered (const False) terms, hollow part]

gathered :: (Expression -> Bool) -> [Expression] -> [Expression]
gathered barren terms = concatMap (map fst) (IntMap.elems (execState (mapM_ go terms) IntMap.empty))
  where
    go :: Expression -> State Table ()
    go term
      | barren term = pure ()
      | otherwise = do
          seen <- gets (isJust . seek term)
          unless seen (modify' (put term term) >> mapM_ go (alive term))
    alive :: Expression -> [Expression]
    alive (ExApplication inner (ArTau AtRho _)) | parented inner = [inner]
    alive term = parts term
    parented :: Expression -> Bool
    parented (ExDispatch _ _) = True
    parented (ExApplication _ (ArTau AtRho _)) = True
    parented (ExApplication inner _) = parented inner
    parented (ExFormation bds) = AtRho `elem` [attr | BiTau attr _ <- bds]
    parented _ = False

parts :: Expression -> [Expression]
parts (ExFormation bds) = [body | BiTau _ body <- bds]
parts (ExApplication inner (ArTau _ body)) = [inner, body]
parts (ExDispatch inner _) = [inner]
parts _ = []

bottomed :: Expression -> Expression
bottomed whole = case whole of
  ExApplication inner (ArTau attr body)
    | headed inner ->
        ExApplication (if unfilled inner then inner else bottomed inner) (ArTau attr (bottomed body))
  _ -> scrubbed chosen whole
  where
    headed :: Expression -> Bool
    headed (ExApplication inner _) = headed inner
    headed term = unfilled term
    chosen :: Expression -> Maybe Expression
    chosen term
      | unfilled term = Just ExTermination
      | otherwise = Nothing

unmarked :: Expression -> Expression
unmarked = scrubbed (const Nothing)

scrubbed :: (Expression -> Maybe Expression) -> Expression -> Expression
scrubbed chosen whole = evalState (go whole) IntMap.empty
  where
    go :: Expression -> State Table Expression
    go term
      | mute term = pure term
      | otherwise =
          maybe
            (gets (seek term) >>= maybe (inside term >>= \made -> made <$ modify' (put term made)) pure)
            pure
            (chosen term)
    inside :: Expression -> State Table Expression
    inside term@(ExFormation bds) =
      intact bds term ExFormation
        <$> mapM binding (if any isMark bds then filter (not . isMark) bds else bds)
    inside term@(ExApplication inner arg@(ArTau attr body)) =
      intact (inner, arg) term (uncurry ExApplication)
        <$> ((,) <$> go inner <*> (intact body arg (ArTau attr) <$> go body))
    inside term@(ExDispatch inner attr) = intact inner term (`ExDispatch` attr) <$> go inner
    inside term = pure term
    binding :: Binding -> State Table Binding
    binding bd@(BiTau attr body) = intact body bd (BiTau attr) <$> go body
    binding bd = pure bd

holders :: Expression -> [(Expression, Expression)]
holders = housed . pure

housed :: [Expression] -> [(Expression, Expression)]
housed = concat . snd . mapAccumL lodged IntMap.empty

unprinted :: Voids -> Expression -> IO [(Expression, Expression)]
unprinted (Voids store quiet) shadow = atomicModifyIORef' store $ \known ->
  let (filed, found) = lodged (if known._stale && not quiet then known._prints else known._filed) shadow
   in (known{_filed = filed, _stale = known._stale && quiet}, found)

lodged :: Table -> Expression -> (Table, [(Expression, Expression)])
lodged filed shadow = second (concat . IntMap.elems) (execState (go shadow) (filed, IntMap.empty))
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
      when
        (or [unfilled body | BiTau _ body <- bds])
        (holding (bottomed term) (ExFormation (map shallow (filter (not . isMark) bds))))
    walk term@(ExApplication inner (ArTau attr body)) = do
      go inner
      go body
      when
        (unfilled body)
        (holding (bottomed term) (ExApplication (bottomed inner) (ArTau attr (nominal body))))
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
    holding holder shape =
      modify'
        ( second
            (\table -> put holder (maybe shape (\found -> meet holder found shape) (seek holder table)) table)
        )

revealed :: Voids -> (Expression -> Expression) -> Expression -> IO Expression
revealed store naming term
  | term == ExTermination = pure anonymous
  | otherwise = fromMaybe term <$> revived store naming term

revived :: Voids -> (Expression -> Expression) -> Expression -> IO (Maybe Expression)
revived (Voids store _) naming whole = do
  Store{_versions = table, _literals = literals} <- readIORef store
  let made = evalState (go table whole) literals
  pure (if IntMap.null table || made == whole then Nothing else Just made)
  where
    go :: Table -> Expression -> State Table Expression
    go table term
      | bottomless term = pure term
      | otherwise =
          gets (seek term) >>= maybe (nested table term >>= \made -> made <$ modify' (put term made)) pure
    nested :: Table -> Expression -> State Table Expression
    nested table term@(ExApplication inner arg@(ArTau attr body)) = intact (inner, arg) term (uncurry ExApplication) <$> ((,) <$> go table inner <*> passed)
      where
        passed :: State Table Argument
        passed
          | body == ExTermination = pure (fromMaybe (ArTau attr anonymous) (given naming term table))
          | otherwise = intact body arg (ArTau attr) <$> go table body
    nested table term@(ExDispatch inner attr) = intact inner term (`ExDispatch` attr) <$> go table inner
    nested table term@(ExFormation _) = inside table (nameless (fromMaybe term (seek term table)))
    nested _ term = pure term
    inside :: Table -> Expression -> State Table Expression
    inside table shape@(ExFormation bds) = intact bds shape ExFormation <$> mapM (binding table) bds
    inside _ shape = pure shape
    binding :: Table -> Binding -> State Table Binding
    binding table bd@(BiTau attr body) = intact body bd (BiTau attr) <$> go table body
    binding _ bd = pure bd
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
          if seen
            then pure []
            else modify' (IntMap.insertWith (++) (keyed one two) [(one, two)]) >> nested one two
    nested :: Expression -> Expression -> State Table [Expression]
    nested (ExFormation ones) (ExFormation twos) =
      concat
        <$> sequence [go body body' | BiTau attr body <- ones, Just body' <- [Map.lookup attr bodies]]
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

legible :: Voids -> Expression -> IO Expression
legible (Voids store _) shadow =
  (\known -> if Map.null known._veiled then shadow else substituted (bared known._veiled) shadow)
    <$> readIORef store
  where
    bared :: Veil -> Expression -> Maybe Expression
    bared names term
      | mute term = Just term
      | term `Map.member` names = Just anonymous
      | otherwise = Nothing

faded :: Expression -> Expression -> Bool
faded said shadow = evalState (go said shadow) IntMap.empty
  where
    go :: Expression -> Expression -> State Table Bool
    go old new
      | old == new = pure False
      | namedBottom old = pure True
      | otherwise = do
          seen <- gets (elem (old, new) . IntMap.findWithDefault [] digest)
          if seen then pure False else modify' (IntMap.insertWith (++) digest [(old, new)]) >> nested old new
      where
        digest :: Int
        digest = hashExpression old * 1099511628211 + hashExpression new
    nested :: Expression -> Expression -> State Table Bool
    nested (ExFormation olds) (ExFormation news) =
      or <$> sequence [go body body' | (BiTau _ body, BiTau _ body') <- uncurry zip (aligned olds news)]
    nested (ExApplication old (ArTau _ body)) (ExApplication new (ArTau _ body')) = (||) <$> go old new <*> go body body'
    nested (ExDispatch old _) (ExDispatch new _) = go old new
    nested (ExPhiMeet _ _ old) (ExPhiMeet _ _ new) = go old new
    nested (ExPhiAgain _ _ old) (ExPhiAgain _ _ new) = go old new
    nested _ _ = pure False

imprinted :: Voids -> Expression -> IO ()
imprinted (Voids store _) whole = atomicModifyIORef' store $ \known ->
  let literals = execState (go whole) IntMap.empty
      prints = foldr (\(_, shadow) -> put shadow shadow) IntMap.empty (concat (IntMap.elems literals))
   in (known{_literals = literals, _prints = prints, _filed = prints, _settled = prints}, ())
  where
    go :: Expression -> State Table Expression
    go ExTermination = pure anonymous
    go term
      | bottomless term = pure term
      | otherwise =
          gets (seek term) >>= maybe (inside term >>= \made -> made <$ modify' (put term made)) pure
    inside :: Expression -> State Table Expression
    inside (ExFormation bds) = ExFormation <$> mapM binding bds
    inside (ExApplication inner (ArTau attr body)) = ExApplication <$> go inner <*> (ArTau attr <$> go body)
    inside (ExDispatch inner attr) = (`ExDispatch` attr) <$> go inner
    inside term = pure term
    binding :: Binding -> State Table Binding
    binding (BiTau attr body) = BiTau attr <$> go body
    binding bd = pure bd

dubbed :: Expression -> Expression -> Expression -> Expression
dubbed = dubbedWith []

dubbedWith :: [(Expression, Expression)] -> Expression -> Expression -> Expression -> Expression
dubbedWith names old new shadow = evalState (go old new shadow) IntMap.empty
  where
    go :: Expression -> Expression -> Expression -> State Overlay Expression
    go before after term
      | before == after = pure term
      | otherwise =
          gets (lookup ([before, after], term) . IntMap.findWithDefault [] (hashExpression term))
            >>= maybe
              ( nested before after term >>= \made -> made <$ modify' (IntMap.insertWith (++) (hashExpression term) [(([before, after], term), made)])
              )
              pure
    nested :: Expression -> Expression -> Expression -> State Overlay Expression
    nested before (ExMeta name) term
      | isName name && bottomed term == before = pure (fromMaybe (ExMeta name) (lookup term names))
    nested (ExApplication inner (ArTau attr body)) (ExApplication inner' (ArTau attr' body')) (ExApplication inner'' (ArTau attr'' body''))
      | attr == attr' && attr == attr'' =
          ExApplication <$> go inner inner' inner'' <*> (ArTau attr <$> go body body' body'')
    nested (ExDispatch inner attr) (ExDispatch inner' attr') (ExDispatch inner'' attr'')
      | attr == attr' && attr == attr'' = (`ExDispatch` attr) <$> go inner inner' inner''
    nested _ _ term = pure term

swapped :: Expression -> Expression -> Expression -> [Expression]
swapped old new = map snd . exchanges old new

exchanges :: Expression -> Expression -> Expression -> [(Expression, Expression)]
exchanges old new shadow = snd (execState (go old new shadow) (IntMap.empty, []))
  where
    go :: Expression -> Expression -> Expression -> State (Overlay, [(Expression, Expression)]) ()
    go before after term
      | before == after = pure ()
      | otherwise = do
          seen <-
            gets
              (isJust . lookup ([before, after], term) . IntMap.findWithDefault [] (hashExpression term) . fst)
          unless
            seen
            ( modify' (first (IntMap.insertWith (++) (hashExpression term) [(([before, after], term), term)]))
                >> nested before after term
            )
    nested :: Expression -> Expression -> Expression -> State (Overlay, [(Expression, Expression)]) ()
    nested before (ExMeta name) term
      | isName name && bottomed term == before = modify' (second ((ExMeta name, term) :))
    nested (ExApplication inner (ArTau _ body)) (ExApplication inner' (ArTau _ body')) (ExApplication inner'' (ArTau _ body'')) = go inner inner' inner'' >> go body body' body''
    nested (ExDispatch inner _) (ExDispatch inner' _) (ExDispatch inner'' _) = go inner inner' inner''
    nested _ _ _ = pure ()

novel :: Voids -> [Expression] -> Expression -> IO Bool
novel (Voids store _) sources whole = do
  table <- _versions <$> readIORef store
  pure (not (IntMap.null table) && laid True id IntMap.empty [] sources whole /= whole)

overlaid :: Voids -> (Expression -> Expression) -> [Expression] -> Expression -> IO Expression
overlaid (Voids store _) naming sources whole = do
  table <- _versions <$> readIORef store
  pure (laid False naming table [] sources whole)

seeded :: Voids -> (Expression -> Expression) -> [Expression] -> Expression -> IO (Maybe Expression)
seeded (Voids store _) naming seeds whole = do
  table <- _versions <$> readIORef store
  pure
    ( if laid True id IntMap.empty seeds [] whole == whole
        then Nothing
        else Just (laid False naming table seeds [] whole)
    )

faceless :: [Expression] -> [Expression] -> [(Expression, Expression)]
faceless sources = housed . substitutedAll chosen
  where
    chosen :: Expression -> Maybe Expression
    chosen ExTermination = Just anonymous
    chosen term
      | bottomless term || isJust (seek term spared) = Just term
      | otherwise = Nothing
    spared :: Table
    spared = execState (mapM_ go sources) IntMap.empty
    go :: Expression -> State Table ()
    go term
      | bottomless term = pure ()
      | otherwise = do
          seen <- gets (isJust . seek term)
          unless seen (modify' (put term term) >> mapM_ go (parts term))

doubtful :: Voids -> [Expression] -> IO Bool
doubtful (Voids store _) terms = do
  table <- _versions <$> readIORef store
  pure (evalState (or <$> mapM (go table) terms) IntMap.empty)
  where
    go :: Table -> Expression -> State Table Bool
    go table term
      | bottomless term || term == ExTermination = pure False
      | otherwise =
          gets (seek term)
            >>= maybe
              (walked table term >>= \found -> found <$ modify' (put term (if found then ExTermination else term)))
              (pure . (== ExTermination))
    walked :: Table -> Expression -> State Table Bool
    walked table term@(ExFormation bds) =
      (holding table term [body | BiTau _ body <- bds] ||) . or
        <$> mapM (go table) [body | BiTau _ body <- bds]
    walked table term@(ExApplication inner (ArTau _ body)) = (holding table term [body] ||) . or <$> mapM (go table) [inner, body]
    walked table (ExDispatch inner _) = go table inner
    walked _ _ = pure False
    holding :: Table -> Expression -> [Expression] -> Bool
    holding table term bodies = ExTermination `elem` bodies && not (named table term)
    named :: Table -> Expression -> Bool
    named table term = case seek term table of
      Just (ExFormation bds) -> ExTermination `notElem` [body | BiTau _ body <- bds]
      Just (ExApplication _ (ArTau _ body)) -> unfilled body
      _ -> False

laid ::
  Bool ->
  (Expression -> Expression) ->
  Table ->
  [Expression] ->
  [Expression] ->
  Expression ->
  Expression
laid brief naming table seeds sources whole = evalState (go sources whole) IntMap.empty
  where
    go :: [Expression] -> Expression -> State Overlay Expression
    go olds term
      | brief && (term `elem` olds || term `elem` seeds) = pure term
      | term `elem` seeds && olds /= [term] = go [term] term
      | otherwise =
          gets (lookup (olds, term) . IntMap.findWithDefault [] (hashExpression term))
            >>= maybe
              ( nested olds term >>= \made -> made <$ modify' (IntMap.insertWith (++) (hashExpression term) [((olds, term), made)])
              )
              pure
    nested :: [Expression] -> Expression -> State Overlay Expression
    nested olds term@(ExFormation bds) = intact bds term ExFormation <$> mapM binding bds
      where
        binding :: Binding -> State Overlay Binding
        binding bd@(BiTau attr body) = intact body bd (BiTau attr) <$> placed (Map.findWithDefault [] attr bodies) body
        binding bd = pure bd
        bodies :: Map.Map Attribute [Expression]
        bodies =
          Map.fromListWith
            (++)
            [ (attr, [body])
            | old@(ExFormation _) <- olds
            , ExFormation shape <- [fromMaybe old (seek old table)]
            , BiTau attr body <- shape
            ]
    nested olds term@(ExApplication inner arg@(ArTau attr body)) =
      intact (inner, arg) term (uncurry ExApplication)
        <$> ((,) <$> go (map fst calls) inner <*> (intact body arg (ArTau attr) <$> placed (map snd calls) body))
      where
        calls :: [(Expression, Expression)]
        calls =
          [ (inner', body')
          | old@(ExApplication inner' arg') <- olds
          , let ArTau attr' body' = if body == ExTermination then fromMaybe arg' (given naming old table) else arg'
          , attr' == attr
          ]
    nested olds term@(ExDispatch inner attr) =
      intact inner term (`ExDispatch` attr)
        <$> go [inner' | ExDispatch inner' attr' <- olds, attr' == attr] inner
    nested _ term = pure term
    placed :: [Expression] -> Expression -> State Overlay Expression
    placed olds ExTermination = pure (case nub olds of [name] | unfilled name -> name; _ -> anonymous)
    placed olds body = go olds body
