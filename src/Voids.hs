{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module Voids (Voids, Trail (..), version, faded, holders, imprinted, kept, legible, namedBottom, novel, overlaid, seeded, faceless, doubtful, dubbed, revealed, revived, blamed, bottomed, silent, unprinted, vacated, voids, witnessed) where

import AST
import Control.Applicative ((<|>))
import Control.Monad (mfilter, unless, when)
import Control.Monad.Trans.State.Strict (State, evalState, execState, gets, modify', runState)
import Data.Bifunctor (first, second)
import Data.Function (on)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import qualified Data.IntMap.Strict as IntMap
import Data.List (find, mapAccumL, nub, nubBy, tails)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing, mapMaybe)
import qualified Data.Set as Set
import qualified Data.Text as T
import Deps (substituted, substitutedAll)
import Matcher (sites)

type Table = IntMap.IntMap [(Expression, Expression)]

data Store = Store
  { _versions :: !Table
  , _count :: !Int
  , _sources :: !Table
  , _aliases :: !Table
  , _literals :: !Table
  , _prints :: !Table
  , _filed :: !Table
  , _settled :: !Table
  , _stale :: !Bool
  , _veiled :: !(Set.Set Expression)
  }

data Voids = Voids (IORef Store) Bool

data Vacating = Vacating
  { _done :: !Table
  , _next :: !Int
  , _reads :: ![(Expression, Expression, Expression)]
  , _minted :: !Table
  , _borrowed :: !Table
  , _doubted :: ![Expression]
  , _steady :: ![Expression]
  }

data Trail = Trail
  { _moves :: ![[(Expression, Expression)]]
  , _origins :: ![Expression]
  }

type Overlay = IntMap.IntMap [(([Expression], Expression), Expression)]

data Chain = Chain Expression [Argument] [Argument] Bool

anonymous :: Expression
anonymous = ExMeta "n·⊥"

namedBottom :: Expression -> Bool
namedBottom term = unfilled term && term /= anonymous

voids :: IO Voids
voids = (`Voids` False) <$> newIORef (Store IntMap.empty 0 IntMap.empty IntMap.empty IntMap.empty IntMap.empty IntMap.empty IntMap.empty False Set.empty)

witnessed :: Voids -> IO Bool
witnessed (Voids store _) = (\known -> known._count > 0) <$> readIORef store

silent :: Voids -> Voids
silent (Voids store _) = Voids store True

seek :: Expression -> Table -> Maybe Expression
seek term = lookup term . IntMap.findWithDefault [] (hashExpression term)

put :: Expression -> Expression -> Table -> Table
put term made = IntMap.alter (Just . ((term, made) :) . filter ((/= term) . fst) . fromMaybe []) (hashExpression term)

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

vacated :: Voids -> Trail -> [Expression] -> Expression -> IO (Expression, [(Expression, Expression)])
vacated (Voids store quiet) trail redexes whole = atomicModifyIORef' store $ \known ->
  let (made, Vacating _ next found _ _ doubted steady) = runState (go whole) (Vacating (if null redexes then known._settled else known._prints) known._count [] known._sources known._aliases [] [])
      veiled = foldr hidden known._veiled found
      (sources, aliases) = foldr filed (foldr (`added` anonymous) known._sources doubted, known._aliases) found
      hidden :: (Expression, Expression, Expression) -> Set.Set Expression -> Set.Set Expression
      hidden (name, source, spelled) names
        | headed source `Set.member` names || (quiet && isNothing (titling source known._sources <|> (if source == spelled then seek source known._aliases else Nothing))) = Set.insert name names
        | quiet = names
        | otherwise = Set.delete name names
   in (known{_count = next, _veiled = veiled, _stale = known._stale || not (known._veiled `Set.isSubsetOf` veiled), _sources = sources, _aliases = aliases, _settled = foldr (\term -> put term term) known._settled steady}, (made, reverse [(name, source) | (name, source, _) <- found]))
  where
    filed :: (Expression, Expression, Expression) -> (Table, Table) -> (Table, Table)
    filed (name, source, spelled) (sources, aliases)
      | source /= spelled = (added source name sources, maybe (put spelled name aliases) (claimed spelled name aliases) (seek spelled aliases))
      | isJust (seek source aliases) = (sources, aliases)
      | otherwise = (added source name sources, aliases)
    added :: Expression -> Expression -> Table -> Table
    added term made table = maybe (put term made table) (const table) (if made == anonymous then seek term table else titling term table)
    titling :: Expression -> Table -> Maybe Expression
    titling term table = mfilter (/= anonymous) (seek term table)
    claimed :: Expression -> Expression -> Table -> Expression -> Table
    claimed term made table known
      | known `elem` [made, anonymous] = table
      | otherwise = put term anonymous table
    headed :: Expression -> Expression
    headed (ExApplication inner _) = headed inner
    headed term = term
    go :: Expression -> State Vacating Expression
    go term
      | mute term && (null redexes || inert term) = pure term
      | otherwise = gets (seek term . _done) >>= maybe (changed term) pure
    changed :: Expression -> State Vacating Expression
    changed term = do
      made <- maybe (inside term) named (chain term)
      made <$ modify' (\state -> state{_done = put term made state._done, _steady = [term | null redexes, made == term] ++ state._steady})
    named :: Chain -> State Vacating Expression
    named (Chain redex args rest _) = do
      spelled <- foldl ExApplication redex <$> mapM argument (reverse args)
      mapM_ argument rest
      if emptying redex || (unfilled redex && redex /= anonymous && not (null args))
        then gets (\state -> unpeeled (\term -> isJust (seek term state._minted <|> seek term state._borrowed)) trail spelled) >>= either (\sources -> anonymous <$ modify' (\state -> state{_doubted = sources ++ state._doubted})) (titled spelled)
        else pure (if unfilled redex then redex else anonymous)
    titled :: Expression -> Expression -> State Vacating Expression
    titled spelled source = gets (\state -> find (told state._borrowed) state._reads) >>= maybe (gets (\state -> titling source state._minted <|> (if source == spelled then seek spelled state._borrowed else Nothing)) >>= maybe (fresh spelled source) (reused spelled source)) (\(name, _, _) -> pure name)
      where
        told :: Table -> (Expression, Expression, Expression) -> Bool
        told borrowed (name, source', spelled') = source' == source && (spelled' /= source || seek source borrowed /= Just name)
    reused :: Expression -> Expression -> Expression -> State Vacating Expression
    reused spelled source name = name <$ unless (name == anonymous) (modify' (\state -> state{_reads = (name, source, spelled) : state._reads}))
    fresh :: Expression -> Expression -> State Vacating Expression
    fresh spelled source = do
      name <- gets (ExMeta . T.pack . ("n·⊥" ++) . show . _next)
      name <$ modify' (\state -> state{_next = state._next + 1, _reads = (name, source, spelled) : state._reads})
    chain :: Expression -> Maybe Chain
    chain term
      | unfilled term = Just (Chain term [] [] True)
      | akin term && bottomed term `elem` redexes = Just (Chain term [] [] True)
    chain (ExDispatch inner _) = (\(Chain redex args rest _) -> Chain redex args rest False) <$> chain inner
    chain (ExApplication inner arg@(ArTau attr _)) = (\(Chain redex args rest open) -> if open && attr /= AtRho then Chain redex (arg : args) rest open else Chain redex args (arg : rest) open) <$> chain inner
    chain _ = Nothing
    akin :: Expression -> Bool
    akin term = or [shape term == shape redex | redex <- redexes]
    shape :: Expression -> Maybe (Bool, Attribute)
    shape (ExDispatch _ attr) = Just (True, attr)
    shape (ExApplication _ (ArTau attr _)) = Just (False, attr)
    shape _ = Nothing
    inside :: Expression -> State Vacating Expression
    inside term@(ExFormation bds) = intact bds term ExFormation <$> mapM binding bds
    inside term@(ExApplication inner arg) = intact (inner, arg) term (uncurry ExApplication) <$> ((,) <$> go inner <*> argument arg)
    inside term@(ExDispatch inner attr) = intact inner term (`ExDispatch` attr) <$> go inner
    inside term = pure term
    binding :: Binding -> State Vacating Binding
    binding bd@(BiTau attr body) = intact body bd (BiTau attr) <$> go body
    binding bd = pure bd
    argument :: Argument -> State Vacating Argument
    argument arg@(ArTau attr body) = intact body arg (ArTau attr) <$> go body

unpeeled :: (Expression -> Bool) -> Trail -> Expression -> Either [Expression] Expression
unpeeled known (Trail moves origins) spelled = go id spelled
  where
    go :: (Expression -> Expression) -> Expression -> Either [Expression] Expression
    go around (ExApplication inner arg) = go (around . (`ExApplication` arg)) inner
    go around (ExDispatch target attr) = around . (`ExDispatch` attr) <$> whole (around . (`ExDispatch` attr)) attr moves target
    go around term = Right (around term)
    whole :: (Expression -> Expression) -> Attribute -> [[(Expression, Expression)]] -> Expression -> Either [Expression] Expression
    whole around attr pending target = case doors (==) of
      [] | null (doors becoming) -> Right target
      [((door, taken), older)] | not (known (around target) && beside || rivalled) -> first (own ++) (whole around taken older (widened target door taken))
      _ -> Left (own ++ [around (widened target door taken) | ((door, taken), _) <- doors becoming])
      where
        doors :: (Expression -> Expression -> Bool) -> [((Expression, Attribute), [[(Expression, Expression)]])]
        doors fits = nubBy ((==) `on` fst) [((door, taken), older) | (step, older) <- zip pending (drop 1 (tails pending)), (ExDispatch door taken, _) <- step, shortened fits (bottomed target) door taken]
        rivalled :: Bool
        rivalled = any known [spelled, around target] && length (doors becoming) > 1
        beside :: Bool
        beside = apart (bottomed target) attr
        own :: [Expression]
        own = [around target | beside]
    apart :: Expression -> Attribute -> Bool
    apart target attr = or [becoming target object && not (passing redex) && redex `notElem` passed | (redex, object) <- concat moves] || not (all (null . sites False dispatched) origins)
      where
        dispatched :: Expression -> [()]
        dispatched (ExDispatch part attr') = [() | attr' == attr, becoming target part]
        dispatched _ = []
    becoming :: Expression -> Expression -> Bool
    becoming (ExFormation bds) (ExFormation bds') = length bds == length bds' && and (uncurry (zipWith turned) (aligned bds bds'))
    becoming _ _ = False
    turned :: Binding -> Binding -> Bool
    turned (BiTau attr _) (BiVoid attr') = attr == attr'
    turned (BiTau attr body) (BiTau attr' body') = attr == attr' && (body == body' || not (inert body'))
    turned bd bd' = bd == bd'
    passed :: [Expression]
    passed = [object | (redex, object) <- concat moves, passing redex]
    passing :: Expression -> Bool
    passing (ExDispatch (ExFormation bds) attr) = or [not (xiFree body) | BiTau attr' body <- bds, attr' == attr]
    passing _ = False
    widened :: Expression -> Expression -> Attribute -> Expression
    widened (ExFormation bds) (ExFormation bds') attr = ExFormation (take (length before) bds ++ take 1 rest ++ drop (length before) bds)
      where
        (before, rest) = break ((== Just attr) . attributeFromBinding) bds'
    widened _ door _ = door
    shortened :: (Expression -> Expression -> Bool) -> Expression -> Expression -> Attribute -> Bool
    shortened fits target@(ExFormation bds) door@(ExFormation bds') attr = length bds' == length bds + 1 && Just attr `notElem` map attributeFromBinding bds && passing (ExDispatch door attr) && fits target (ExFormation [bd | bd <- bds', attributeFromBinding bd /= Just attr])
    shortened _ _ _ _ = False

bottomed :: Expression -> Expression
bottomed whole = case whole of
  ExApplication inner (ArTau attr body) | headed inner -> ExApplication (if unfilled inner then inner else bottomed inner) (ArTau attr (bottomed body))
  _ -> substituted chosen whole
  where
    headed :: Expression -> Bool
    headed (ExApplication inner _) = headed inner
    headed term = unfilled term
    chosen :: Expression -> Maybe Expression
    chosen term
      | mute term = Just term
      | unfilled term = Just ExTermination
      | otherwise = Nothing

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
      when (or [unfilled body | BiTau _ body <- bds]) (holding (bottomed term) (ExFormation (map shallow bds)))
    walk term@(ExApplication inner (ArTau attr body)) = do
      go inner
      go body
      when (unfilled body) (holding (bottomed term) (ExApplication (bottomed inner) (ArTau attr (nominal body))))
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
    holding holder shape = modify' (second (\table -> put holder (maybe shape (\found -> meet holder found shape) (seek holder table)) table))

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
      | otherwise = gets (seek term) >>= maybe (nested table term >>= \made -> made <$ modify' (put term made)) pure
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
          if seen then pure [] else modify' (IntMap.insertWith (++) (keyed one two) [(one, two)]) >> nested one two
    nested :: Expression -> Expression -> State Table [Expression]
    nested (ExFormation ones) (ExFormation twos) = concat <$> sequence [go body body' | BiTau attr body <- ones, Just body' <- [Map.lookup attr bodies]]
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
legible (Voids store _) shadow = (\known -> if Set.null known._veiled then shadow else substituted (bared known._veiled) shadow) <$> readIORef store
  where
    bared :: Set.Set Expression -> Expression -> Maybe Expression
    bared names term
      | mute term = Just term
      | term `Set.member` names = Just anonymous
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
    nested (ExFormation olds) (ExFormation news) = or <$> sequence [go body body' | (BiTau _ body, BiTau _ body') <- uncurry zip (aligned olds news)]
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
      | otherwise = gets (seek term) >>= maybe (inside term >>= \made -> made <$ modify' (put term made)) pure
    inside :: Expression -> State Table Expression
    inside (ExFormation bds) = ExFormation <$> mapM binding bds
    inside (ExApplication inner (ArTau attr body)) = ExApplication <$> go inner <*> (ArTau attr <$> go body)
    inside (ExDispatch inner attr) = (`ExDispatch` attr) <$> go inner
    inside term = pure term
    binding :: Binding -> State Table Binding
    binding (BiTau attr body) = BiTau attr <$> go body
    binding bd = pure bd

dubbed :: Expression -> Expression -> Expression -> Expression
dubbed old new shadow = evalState (go old new shadow) IntMap.empty
  where
    go :: Expression -> Expression -> Expression -> State Overlay Expression
    go before after term
      | before == after = pure term
      | otherwise =
          gets (lookup ([before, after], term) . IntMap.findWithDefault [] (hashExpression term))
            >>= maybe (nested before after term >>= \made -> made <$ modify' (IntMap.insertWith (++) (hashExpression term) [(([before, after], term), made)])) pure
    nested :: Expression -> Expression -> Expression -> State Overlay Expression
    nested before (ExMeta name) term
      | isName name && bottomed term == before = pure (ExMeta name)
    nested (ExApplication inner (ArTau attr body)) (ExApplication inner' (ArTau attr' body')) (ExApplication inner'' (ArTau attr'' body''))
      | attr == attr' && attr == attr'' = ExApplication <$> go inner inner' inner'' <*> (ArTau attr <$> go body body' body'')
    nested (ExDispatch inner attr) (ExDispatch inner' attr') (ExDispatch inner'' attr'')
      | attr == attr' && attr == attr'' = (`ExDispatch` attr) <$> go inner inner' inner''
    nested _ _ term = pure term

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
  pure (if laid True id IntMap.empty seeds [] whole == whole then Nothing else Just (laid False naming table seeds [] whole))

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
    parts :: Expression -> [Expression]
    parts (ExFormation bds) = [body | BiTau _ body <- bds]
    parts (ExApplication inner (ArTau _ body)) = [inner, body]
    parts (ExDispatch inner _) = [inner]
    parts _ = []

doubtful :: Voids -> [Expression] -> IO Bool
doubtful (Voids store _) terms = do
  table <- _versions <$> readIORef store
  pure (evalState (or <$> mapM (go table) terms) IntMap.empty)
  where
    go :: Table -> Expression -> State Table Bool
    go table term
      | bottomless term || term == ExTermination = pure False
      | otherwise = gets (seek term) >>= maybe (walked table term >>= \found -> found <$ modify' (put term (if found then ExTermination else term))) (pure . (== ExTermination))
    walked :: Table -> Expression -> State Table Bool
    walked table term@(ExFormation bds) = (holding table term [body | BiTau _ body <- bds] ||) . or <$> mapM (go table) [body | BiTau _ body <- bds]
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

laid :: Bool -> (Expression -> Expression) -> Table -> [Expression] -> [Expression] -> Expression -> Expression
laid brief naming table seeds sources whole = evalState (go sources whole) IntMap.empty
  where
    go :: [Expression] -> Expression -> State Overlay Expression
    go olds term
      | brief && (term `elem` olds || term `elem` seeds) = pure term
      | term `elem` seeds && olds /= [term] = go [term] term
      | otherwise =
          gets (lookup (olds, term) . IntMap.findWithDefault [] (hashExpression term))
            >>= maybe (nested olds term >>= \made -> made <$ modify' (IntMap.insertWith (++) (hashExpression term) [((olds, term), made)])) pure
    nested :: [Expression] -> Expression -> State Overlay Expression
    nested olds term@(ExFormation bds) = intact bds term ExFormation <$> mapM binding bds
      where
        binding :: Binding -> State Overlay Binding
        binding bd@(BiTau attr body) = intact body bd (BiTau attr) <$> placed (Map.findWithDefault [] attr bodies) body
        binding bd = pure bd
        bodies :: Map.Map Attribute [Expression]
        bodies = Map.fromListWith (++) [(attr, [body]) | old@(ExFormation _) <- olds, ExFormation shape <- [fromMaybe old (seek old table)], BiTau attr body <- shape]
    nested olds term@(ExApplication inner arg@(ArTau attr body)) = intact (inner, arg) term (uncurry ExApplication) <$> ((,) <$> go (map fst calls) inner <*> (intact body arg (ArTau attr) <$> placed (map snd calls) body))
      where
        calls :: [(Expression, Expression)]
        calls = [(inner', body') | old@(ExApplication inner' arg') <- olds, let ArTau attr' body' = if body == ExTermination then fromMaybe arg' (given naming old table) else arg', attr' == attr]
    nested olds term@(ExDispatch inner attr) = intact inner term (`ExDispatch` attr) <$> go [inner' | ExDispatch inner' attr' <- olds, attr' == attr] inner
    nested _ term = pure term
    placed :: [Expression] -> Expression -> State Overlay Expression
    placed olds ExTermination = pure (case nub olds of [name] | unfilled name -> name; _ -> anonymous)
    placed olds body = go olds body
