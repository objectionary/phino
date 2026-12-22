{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}
{-# OPTIONS_GHC -Wno-name-shadowing #-}
{-# OPTIONS_GHC -Wno-unused-record-wildcards #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module Morph (Answer (..), Budget (..), Deadline (..), Firing (..), Facts, Kept (..), ReduceContext (..), ReduceException (..), EvaluationFunc, Memo (..), Coin (..), Kindred, ReductionFunc, adopted, announced, kindle, kindred, minting, placed, struck, Morphed, Steps (..), Tally (..), admitting, argued, awaited, called, carried, charged, coined, counted, declared, declaring, deeper, emptyState, ended, enter, execBuildTerm, expired, fired, inferred, insideUniverse, isLambda, lambda, leadsTo, lending, factual, memoized, morph, noted, remembering, morph', morphing, normalized, onward, opening, parking, recalled, refused, remember, remembered, repeats, retained, settled, severing, shared, spell, starved, tallied, timed, universed, unparked, vetted, voided) where

import AST
import Builder (buildExpressionThrows, nameIn)
import Control.Applicative ((<|>))
import Control.Concurrent (ThreadId, forkIOWithUnmask, killThread, myThreadId, threadDelay, throwTo)
import Control.Exception (Exception, bracket, catch, evaluate, handleJust, throwIO, try, uninterruptibleMask_)
import Control.Monad (foldM, forM_, guard, unless, when)
import qualified Control.Monad.Trans.State.Strict as Strict
import Data.Bifunctor (first, second)
import Data.Either (lefts)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import Data.List (find, partition, sortOn)
import qualified Data.List as List
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, maybeToList)
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Unique (Unique, newUnique)
import Deps (Acyclic (..), BuildTermFunc, BuildTermMethod, Duration (..), Evaluation (..), Judgment (..), SaveEvalFunc, SaveStepFunc, State (..), Term (..), dispatched, dontSaveStep, sized)
import Engine (Engine (..))
import GHC.Clock (getMonotonicTime)
import GHC.Stats (GCDetails (..), RTSStats (..), getRTSStats, getRTSStatsEnabled)
import qualified Inference as In
import Lambdas (Lambdas, sited, sites, stayed, templates, thrown, unread)
import Locator (locatedExpression, withLocatedExpression)
import Matcher (substEmpty, subterms)
import Must (Must (..))
import Printer (printExpression)
import Random (shuffle)
import Rewriter (RewriteContext (RewriteContext), Rewritten, Seen, rewrite, seenInsert)
import Rule (RuleContext (RuleContext))
import Sides (Sides, gauge, minted, named, opened, resolver, spelled, told)
import System.Timeout (timeout)
import Text.Printf (printf)
import World (World, holds, spells, world)
import Yaml (ExtraArgument (..))

type Morphed = (Expression, NonEmpty Rewritten)

type ReductionFunc = Expression -> ReduceContext -> Expression -> State -> IO (Maybe Bytes, State)

type EvaluationFunc = ReduceContext -> State -> Expression -> Expression -> IO (Expression, State)

emptyState :: State
emptyState = State Nothing Nothing []

data Steps = Steps
  { _limit :: Int
  , _spent :: Int
  }

data Tally = Tally
  { _ceiling :: Int
  , _count :: IORef Int
  }

data Deadline = Deadline
  { _seconds :: Duration
  , _until :: Double
  }

data Memo = Memo (IORef (Store (Int, Kept))) (IORef Ledger) (IORef Int) (IORef Int) Kin (IORef Searched)

data Ledger = Ledger (Map.Map Firing [(Firing, (Expression, Answer))]) (Map.Map Int Bytes)

data Kin = Kin (IORef Places) (IORef (Map.Map Int [Kindred])) (IORef (Map.Map Int Firing)) (IORef (Map.Map Int Coin))

data Coin = Stamped | Joint Expression (Int, Int) (Maybe Int) (Maybe Expression)

data Places = Places !Spots !(Store Abstraction) !(IntMap.IntMap IntSet.IntSet)

data Spots = Spots (Store Int) (Store ())

data Kindred = Kindred Expression Expression Firing Answer Spots

data Renaming = Renaming (IORef (Map.Map Int Int)) (IORef (Set.Set Firing)) (IORef (Store Expression)) (Int -> IO Bool)

data Answer
  = Answer Expression Expression
  | Joined Expression
  | Fabricated Expression
  | Raised

ended :: Answer -> Expression
ended (Answer _ normal) = normal
ended (Joined normal) = normal
ended (Fabricated normal) = normal
ended Raised = ExTermination

data Firing = Firing T.Text [Either Int Bytes] [Expression] (Maybe Expression)
  deriving (Eq, Ord)

data Kept
  = Answered Answer
  | Looped Expression
  | Stalled T.Text Int

type Store answer = Map.Map Int [(Expression, answer)]

type Respelling = Strict.State (Store Expression)

type Seeking = Strict.State (Store ())

data Facts = Facts (IORef (Store Expression)) (IORef Lodgings) (IORef (Store Expression)) (IORef (Store Application))

data Application = Application {_call :: Expression, _passed :: Bool}

data Lodging = Lodging [(Expression, Attribute)] [(Attribute, Expression)]

data Lodgings = Lodgings !(Store Lodging) !(Map.Map Int [Expression])

data ReduceContext = ReduceContext
  { _locator :: Expression
  , _site :: Expression
  , _universe :: Maybe Expression
  , _world :: World
  , _maxDepth :: Int
  , _maxCycles :: Int
  , _maxNodes :: Maybe Int
  , _maxMemory :: Maybe Int
  , _steps :: Steps
  , _tally :: Maybe Tally
  , _minted :: IORef Int
  , _sides :: Sides
  , _deadline :: Maybe Deadline
  , _memo :: Maybe Memo
  , _nesting :: Int
  , _opened :: Maybe (Int, Judgment, Expression)
  , _depthSensitive :: Bool
  , _shuffle :: Bool
  , _partial :: Bool
  , _acyclic :: Maybe Acyclic
  , _maxLoops :: Int
  , _judgment :: Judgment
  , _parked :: [T.Text]
  , _entered :: Seen
  , _lent :: [Expression]
  , _facts :: Maybe Facts
  , _symbolic :: Lambdas
  , _raising :: [T.Text]
  , _reckoning :: Bool
  , _working :: Maybe Expression
  , _buildTerm :: BuildTermFunc
  , _reduce :: ReductionFunc
  , _evaluate :: EvaluationFunc
  , _saveStep :: SaveStepFunc
  , _saveEval :: SaveEvalFunc
  , _engine :: Engine
  }

data Budget
  = Depth Judgment Int
  | Firings Int
  | Cycles Int
  | Nodes Int
  | Memory Int
  | Seconds Duration

data ReduceException
  = OutOfSteps Budget
  | Stuck T.Text
  | StuckAt T.Text (NonEmpty Rewritten) State
  | OutOfStepsAt Budget (NonEmpty Rewritten) State
  | Diverged T.Text
  | Looping Expression
  | LoopingAt Expression (NonEmpty Rewritten) State
  | Undataizable Expression (NonEmpty Rewritten) State
  | Unmorphable Expression
  | Abnormal Judgment Expression
  deriving anyclass (Exception)

instance Show ReduceException where
  show (OutOfSteps (Depth judgment limit)) =
    printf "%s did not finish before reaching the limit of steps: --max-steps=%d" (show judgment) limit
  show (OutOfSteps (Firings limit)) =
    printf "Evaluation did not finish before reaching the limit of firings: --max-firings=%d" limit
  show (OutOfSteps (Cycles limit)) =
    printf "Normalization did not finish before reaching the limit of cycles: --max-cycles=%d" limit
  show (OutOfSteps (Nodes limit)) =
    printf "Evaluation did not finish before reaching the limit of nodes: --max-nodes=%d" limit
  show (OutOfSteps (Memory limit)) =
    printf "Evaluation did not finish before reaching the limit of memory: --max-memory=%s" (sized limit)
  show (OutOfSteps (Seconds limit)) =
    printf "Evaluation did not finish before reaching the limit of seconds: --max-seconds=%s" limit._given
  show (OutOfStepsAt budget _ _) = show (OutOfSteps budget)
  show (Stuck func) = printf "No entry of --symbolic answers the λ function '%s'" (T.unpack func)
  show (StuckAt func _ _) = show (Stuck func)
  show (Diverged func) = printf "The λ function '%s' could not join its two sides" (T.unpack func)
  show (Looping term) = printf "Reduction entered a formation it is already inside: %s" (printExpression term)
  show (LoopingAt term _ _) = show (Looping term)
  show (Undataizable ExTermination _ _) = "dataization reached the terminator ⊥, which signals an error and cannot be dataized"
  show (Undataizable term _ _) = printf "no dataization rule matched, while dataization expects a normal form: %s" (printExpression term)
  show (Unmorphable term) = printf "Morphing expects a normal form, but no morphing rule matches: %s" (printExpression term)
  show (Abnormal Morphing term) = printf "Morphing expects a normal form, but the term at the locator is not one: %s" (printExpression term)
  show (Abnormal _ term) = printf "Dataization expects a normal form, but the term at the locator is not one: %s" (printExpression term)

deeper :: ReduceContext -> IO ReduceContext
deeper ctx@ReduceContext{_steps = Steps limit spent} = do
  clocked ctx
  when (spent >= limit) $ do
    starve ctx._memo
    ctx._saveEval (EvStarved ctx._nesting limit ctx._judgment ctx._site)
    throwIO (OutOfSteps (Depth ctx._judgment limit))
  pure ctx{_steps = Steps limit (spent + 1)}
  where
    starve :: Maybe Memo -> IO ()
    starve Nothing = pure ()
    starve (Just (Memo _ _ _ exhausted _ _)) = modifyIORef' exhausted (+ 1)

measured :: ReduceContext -> Expression -> IO ()
measured ctx term = do
  forM_ ctx._maxNodes $ \cap ->
    when (countNodes term > cap) (overflown (EvOversized ctx._nesting cap ctx._judgment ctx._site) (Nodes cap))
  forM_ ctx._maxMemory $ \cap -> do
    over <- swollen cap
    when over (blown ctx cap)
  where
    overflown :: Evaluation -> Budget -> IO ()
    overflown record budget = do
      ctx._saveEval record
      throwIO (OutOfSteps budget)

swollen :: Int -> IO Bool
swollen cap = do
  enabled <- getRTSStatsEnabled
  unless enabled (ioError (userError "--max-memory needs the statistics of the runtime, which this binary was linked without"))
  stats <- getRTSStats
  pure (toInteger (gcdetails_live_bytes (gc stats)) > toInteger cap)

blown :: ReduceContext -> Int -> IO a
blown ctx cap = do
  ctx._saveEval (EvBlown ctx._nesting cap ctx._judgment ctx._site)
  throwIO (OutOfSteps (Memory cap))

newtype Overgrown = Overgrown Unique

instance Show Overgrown where
  show _ = "the heap outgrew --max-memory"

instance Exception Overgrown

tallied :: Maybe Int -> IO (Maybe Tally)
tallied = traverse (\cap -> Tally cap <$> newIORef 0)

timed :: Maybe Duration -> IO (Maybe Deadline)
timed = traverse (\cap -> Deadline cap . (+ cap._span) <$> getMonotonicTime)

charged :: ReduceContext -> IO ()
charged ctx = do
  clocked ctx
  mapM_ billed ctx._tally
  where
    billed :: Tally -> IO ()
    billed (Tally cap count) = do
      fired <- readIORef count
      when (fired >= cap) $ do
        ctx._saveEval (EvSpent ctx._nesting cap ctx._judgment ctx._site)
        throwIO (OutOfSteps (Firings cap))
      writeIORef count (fired + 1)

clocked :: ReduceContext -> IO ()
clocked ctx = mapM_ clock ctx._deadline
  where
    clock :: Deadline -> IO ()
    clock (Deadline cap due) = do
      now <- getMonotonicTime
      when (now >= due) (expired ctx cap)

expired :: ReduceContext -> Duration -> IO a
expired ctx cap = do
  ctx._saveEval (EvTimeout ctx._nesting cap ctx._judgment ctx._site)
  throwIO (OutOfSteps (Seconds cap))

awaited :: ReduceContext -> IO a -> IO a
awaited ctx action = watched ctx._maxMemory (limited ctx._deadline action) >>= either (blown ctx) (either (expired ctx) pure)

limited :: Maybe Deadline -> IO a -> IO (Either Duration a)
limited Nothing action = Right <$> action
limited (Just (Deadline cap due)) action = do
  now <- getMonotonicTime
  maybe (Left cap) Right <$> timeout (ceiling (min (fromIntegral (maxBound `div` 2 :: Int)) (max 0 (due - now) * 1000000))) action

watched :: Maybe Int -> IO a -> IO (Either Int a)
watched Nothing action = Right <$> action
watched (Just cap) action = do
  over <- swollen cap
  if over
    then pure (Left cap)
    else do
      caller <- myThreadId
      key <- newUnique
      handleJust
        (\(Overgrown thrown) -> if thrown == key then Just cap else Nothing)
        (pure . Left)
        (Right <$> bracket (forkIOWithUnmask (\unmask -> unmask (watch caller key))) (uninterruptibleMask_ . killThread) (const action))
  where
    watch :: ThreadId -> Unique -> IO ()
    watch caller key = do
      grown <- swollen cap
      if grown then throwTo caller (Overgrown key) else threadDelay 50000 >> watch caller key

memoized :: Maybe Acyclic -> IO (Maybe Memo)
memoized (Just Plausible) = Just <$> (Memo <$> newIORef Map.empty <*> newIORef (Ledger Map.empty Map.empty) <*> newIORef 0 <*> newIORef 0 <*> (Kin <$> newIORef (Places (Spots Map.empty Map.empty) Map.empty IntMap.empty) <*> newIORef Map.empty <*> newIORef Map.empty <*> newIORef Map.empty) <*> newIORef Map.empty)
memoized _ = pure Nothing

recalled :: Maybe Memo -> Expression -> Int -> IO (Maybe Kept)
recalled Nothing _ _ = pure Nothing
recalled (Just (Memo store _ answers _ _ _)) form spent = do
  kept <- readIORef store
  count <- readIORef answers
  let live = [known | (term, (stamp, known)) <- Map.findWithDefault [] (hashExpression form) kept, term == form, current count stamp known]
  pure (find answered live <|> listToMaybe live)
  where
    current :: Int -> Int -> Kept -> Bool
    current count stamp (Stalled _ least) = stamp == count && spent >= least
    current _ _ _ = True
    answered :: Kept -> Bool
    answered (Answered _) = True
    answered _ = False

counted :: Maybe Memo -> IO Int
counted Nothing = pure 0
counted (Just (Memo _ _ answers _ _ _)) = readIORef answers

starved :: Maybe Memo -> IO Int
starved Nothing = pure 0
starved (Just (Memo _ _ _ exhausted _ _)) = readIORef exhausted

retained :: Maybe Memo -> Expression -> Int -> Kept -> IO ()
retained Nothing _ _ _ = pure ()
retained (Just (Memo store _ _ _ _ _)) form stamp kept =
  modifyIORef' store (Map.insertWith (++) (hashExpression form) [(form, (stamp, kept))])

remembered :: ReduceContext -> Firing -> IO (Maybe (Expression, Answer))
remembered ReduceContext{_memo = Nothing} _ = pure Nothing
remembered ctx@ReduceContext{_memo = Just (Memo _ firings _ _ _ _)} firing = do
  Ledger known spelt <- readIORef firings
  look <- resolver ctx._sides
  let kept = Map.findWithDefault [] (plain spelt firing) known
  pure (lookup firing kept <|> listToMaybe [found | (first, found@(_, answer)) <- kept, not (carries look spelt (respelt spelt [firing, first]) answer)])
  where
    respelt :: Map.Map Int Bytes -> [Firing] -> Set.Set Bytes
    respelt spelt pair = Set.fromList [bytes | Firing _ operands normals _ <- pair, idx <- lefts operands ++ concatMap symbols normals, Just bytes <- [Map.lookup idx spelt]]
    carries :: (T.Text -> Maybe Expression) -> Map.Map Int Bytes -> Set.Set Bytes -> Answer -> Bool
    carries look spelt bytes answer = Strict.evalState (sought goExpr (parts answer)) Map.empty
      where
        parts :: Answer -> [Expression]
        parts (Answer built normal) = [built, normal]
        parts (Joined normal) = [normal]
        parts (Fabricated normal) = [normal]
        parts Raised = []
        goExpr :: Expression -> Seeking Bool
        goExpr (ExMeta name) | isName name = maybe (pure False) visited (look name)
        goExpr term@(ExFormation _) = visited term
        goExpr term@(ExApplication _ _) = visited term
        goExpr term@(ExDispatch _ _) = visited term
        goExpr _ = pure False
        visited :: Expression -> Seeking Bool
        visited term = do
          seen <- Strict.gets (isJust . lookup term . Map.findWithDefault [] (hashExpression term))
          if seen then pure False else Strict.modify' (Map.insertWith (++) (hashExpression term) [(term, ())]) >> inside term
        inside :: Expression -> Seeking Bool
        inside (ExFormation bds) = sought goBinding bds
        inside (ExApplication expr (ArTau _ arg)) = sought goExpr [expr, arg]
        inside (ExDispatch expr _) = goExpr expr
        inside _ = pure False
        goBinding :: Binding -> Seeking Bool
        goBinding (BiTau _ expr) = goExpr expr
        goBinding (BiDelta bts) = pure (Set.member bts bytes)
        goBinding (BiLambda (FnSymbol idx)) = pure (maybe False (`Set.member` bytes) (Map.lookup idx spelt))
        goBinding _ = pure False
        sought :: (item -> Seeking Bool) -> [item] -> Seeking Bool
        sought _ [] = pure False
        sought check (item : rest) = check item >>= \found -> if found then pure True else sought check rest

remember :: Maybe Memo -> Firing -> Expression -> Answer -> IO ()
remember Nothing _ _ _ = pure ()
remember (Just (Memo _ firings answers _ _ _)) firing form answer = do
  modifyIORef' firings (\(Ledger known spelt) -> Ledger (Map.insertWith (++) (plain spelt firing) [(firing, (form, answer))] known) spelt)
  modifyIORef' answers (+ 1)

spell :: Maybe Memo -> [(Int, Bytes)] -> IO ()
spell (Just (Memo _ firings _ _ _ _)) minted' = modifyIORef' firings (\(Ledger known spelt) -> Ledger known (Map.union (Map.fromList minted') spelt))
spell Nothing _ = pure ()

respell :: Maybe Memo -> Int -> Int -> IO ()
respell (Just (Memo _ firings _ _ _ _)) old new = modifyIORef' firings (\ledger@(Ledger known spelt) -> maybe ledger (\bytes -> Ledger known (Map.insert new bytes spelt)) (Map.lookup old spelt))
respell Nothing _ _ = pure ()

plain :: Map.Map Int Bytes -> Firing -> Firing
plain spelt firing@(Firing func operands normals bindings)
  | Map.null spelt = firing
  | otherwise = Firing func (map datum operands) (Strict.evalState (mapM goExpr normals) Map.empty) bindings
  where
    datum :: Either Int Bytes -> Either Int Bytes
    datum operand@(Left idx) = maybe operand Right (Map.lookup idx spelt)
    datum operand = operand
    goExpr :: Expression -> Respelling Expression
    goExpr term@(ExFormation _) = kept term
    goExpr term@(ExApplication _ _) = kept term
    goExpr term@(ExDispatch _ _) = kept term
    goExpr (ExPhiMeet prefix idx expr) = ExPhiMeet prefix idx <$> goExpr expr
    goExpr (ExPhiAgain prefix idx expr) = ExPhiAgain prefix idx <$> goExpr expr
    goExpr term = pure term
    kept :: Expression -> Respelling Expression
    kept term =
      Strict.gets (lookup term . Map.findWithDefault [] (hashExpression term))
        >>= maybe (walked term >>= \made -> made <$ Strict.modify' (Map.insertWith (++) (hashExpression term) [(term, made)])) pure
    walked :: Expression -> Respelling Expression
    walked term@(ExFormation bds) = intact bds term ExFormation <$> suffixed goBinding bds
    walked term@(ExApplication expr arg) = intact (expr, arg) term (uncurry ExApplication) <$> ((,) <$> goExpr expr <*> goArgument arg)
    walked term@(ExDispatch expr attr) = intact expr term (`ExDispatch` attr) <$> goExpr expr
    walked term = pure term
    goBinding :: Binding -> Respelling Binding
    goBinding bd@(BiTau attr expr) = intact expr bd (BiTau attr) <$> goExpr expr
    goBinding bd@(BiLambda (FnSymbol idx)) = pure (maybe bd BiDelta (Map.lookup idx spelt))
    goBinding bd = pure bd
    goArgument :: Argument -> Respelling Argument
    goArgument arg@(ArTau attr expr) = intact expr arg (ArTau attr) <$> goExpr expr

placed :: Maybe Memo -> Expression -> Int -> IO ()
placed (Just (Memo _ _ _ _ (Kin places _ _ _) _)) term idx
  | not (bare term) = modifyIORef' places (\spots -> List.foldl' spot spots (List.nub [term, stayed term]))
  where
    spot :: Places -> Expression -> Places
    spot held@(Places spots@(Spots known torn) cache parents) spelling = case spotted spots spelling of
      Nothing -> forget (hashExpression spelling) (Places (Spots (Map.insertWith (++) (hashExpression spelling) [(spelling, idx)] known) torn) cache parents)
      Just old
        | old /= idx && not (contested spots spelling) -> Places (Spots known (Map.insertWith (++) (hashExpression spelling) [(spelling, ())] torn)) cache parents
        | otherwise -> held
    forget :: Int -> Places -> Places
    forget digest held@(Places spots cache parents)
      | Map.notMember digest cache = held
      | otherwise = IntSet.foldl' (flip forget) (Places spots (Map.delete digest cache) (IntMap.delete digest parents)) (IntMap.findWithDefault IntSet.empty digest parents)
    bare :: Expression -> Bool
    bare (ExFormation [BiLambda (FnSymbol _)]) = True
    bare _ = False
placed _ _ _ = pure ()

spotted :: Spots -> Expression -> Maybe Int
spotted (Spots known _) term = lookup term (Map.findWithDefault [] (hashExpression term) known)

contested :: Spots -> Expression -> Bool
contested (Spots _ torn) term = isJust (lookup term (Map.findWithDefault [] (hashExpression term) torn))

type Abstraction = (Expression, Map.Map Int Expression)

abstracted :: Sides -> IORef Places -> Expression -> IO (Spots, Expression, [(Int, Expression)])
abstracted store places form = do
  (key, posed) <- goExpr form
  Places spots _ _ <- readIORef places
  pure (spots, key, Map.toList posed)
  where
    goExpr :: Expression -> IO Abstraction
    goExpr term = do
      Places spots done _ <- readIORef places
      case lookup term (Map.findWithDefault [] (hashExpression term) done) of
        Just again -> pure again
        Nothing -> do
          made@(made', posed) <- maybe (nested term) (\idx -> pure (ExFormation [BiLambda (FnSymbol idx)], Map.singleton idx term)) (spotted spots term)
          _ <- evaluate made'
          _ <- evaluate posed
          children <- case term of
            ExMeta name | isName name -> pure <$> opened store term
            _ -> pure (subterms term)
          made <$ modifyIORef' places (keep made children)
      where
        keep :: Abstraction -> [Expression] -> Places -> Places
        keep made children (Places current cache parents) = Places current (Map.insertWith (++) digest [(term, made)] cache) (List.foldl' link parents children)
        digest = hashExpression term
        link parents child = IntMap.insertWith IntSet.union (hashExpression child) (IntSet.singleton digest) parents
    nested :: Expression -> IO Abstraction
    nested term@(ExMeta name)
      | isName name = do
          side <- opened store term
          if side == term
            then pure (term, Map.empty)
            else do
              (side', posed) <- goExpr side
              if side' == side then pure (term, posed) else (,posed) <$> named store side'
    nested term@(ExFormation bds) = do
      parts <- mapM goBinding bds
      pure (intact bds term ExFormation (map fst parts), Map.unions (map snd parts))
    nested term@(ExApplication expr arg) = do
      (expr', one) <- goExpr expr
      (arg', two) <- goArgument arg
      pure (intact (expr, arg) term (uncurry ExApplication) (expr', arg'), Map.union one two)
    nested term@(ExDispatch expr attr) = first (intact expr term (`ExDispatch` attr)) <$> goExpr expr
    nested term = pure (term, Map.empty)
    goBinding :: Binding -> IO (Binding, Map.Map Int Expression)
    goBinding bd@(BiTau attr expr) = first (intact expr bd (BiTau attr)) <$> goExpr expr
    goBinding bd = pure (bd, Map.empty)
    goArgument :: Argument -> IO (Argument, Map.Map Int Expression)
    goArgument arg@(ArTau attr expr) = first (intact expr arg (ArTau attr)) <$> goExpr expr

kindle :: Sides -> Maybe Memo -> Maybe Expression -> Expression -> Firing -> Answer -> IO ()
kindle store (Just (Memo _ _ _ _ (Kin places likes _ _) _)) early form firing answer = do
  (spots, key, posed) <- abstracted store places form
  unless (any (contested spots . snd) posed) (modifyIORef' likes (\known -> List.foldl' (\held key' -> Map.insertWith (++) (hashShape key') [Kindred key' form firing answer spots] held) known (List.nub (key : maybeToList early))))
kindle _ _ _ _ _ _ = pure ()

minting :: ReduceContext -> Firing -> Answer -> IO ()
minting ctx@ReduceContext{_memo = Just (Memo _ _ _ _ (Kin _ _ minters _) _)} firing@(Firing _ operands normals bindings) answer =
  modifyIORef' minters (\known -> List.foldl' (\held idx -> Map.insertWith (\_ old -> old) idx firing held) known [idx | idx <- answered answer, idx `notElem` inputs, not (holds ctx._world idx)])
  where
    inputs :: [Int]
    inputs = lefts operands ++ concatMap symbols normals ++ foldMap symbols bindings
minting _ _ _ = pure ()

struck :: Maybe Memo -> [(Int, Coin)] -> IO ()
struck (Just (Memo _ _ _ _ (Kin _ _ _ coins) _)) fresh = modifyIORef' coins (Map.union (Map.fromList fresh))
struck Nothing _ = pure ()

answered :: Answer -> [Int]
answered (Answer built normal) = List.nub (symbols built ++ symbols normal)
answered (Joined normal) = List.nub (symbols normal)
answered (Fabricated normal) = List.nub (symbols normal)
answered Raised = []

kindred :: ReduceContext -> Expression -> IO (Either (Maybe Expression) (Kindred, Map.Map Int Int, Store Expression))
kindred ctx@ReduceContext{_memo = Just (Memo _ _ _ _ (Kin places likes _ _) _)} form = do
  known <- readIORef likes
  (spots, key, posed) <- abstracted ctx._sides places form
  look <- resolver ctx._sides
  let clean = not (any (contested spots . snd) posed)
      found = listToMaybe [(kin, pairing, swaps) | clean, kin@(Kindred before first _ _ kept) <- Map.findWithDefault [] (hashShape key) known, Just pairing <- [bijection' look before key], not (spells look ctx._world [first, form] [idx | (idx, other) <- Map.toList pairing, idx /= other]), Just swaps <- [placewise look (\left right -> place kept left || place spots right) first form]]
  awaited ctx (evaluate (isJust found `seq` maybe (Left (key <$ guard clean)) Right found))
  where
    place :: Spots -> Expression -> Bool
    place _ (ExFormation [BiLambda (FnSymbol _)]) = True
    place spots term = isJust (spotted spots term)
kindred _ _ = pure (Left Nothing)

adopted :: ReduceContext -> (Kindred, Map.Map Int Int, Store Expression) -> Expression -> IO Answer
adopted ctx@ReduceContext{_memo = Just memo} (Kindred key form firing answer _, pairing, swaps) target = do
  table <- newIORef pairing
  visiting <- newIORef Set.empty
  renamed <- newIORef swaps
  stable <- unchanged ctx memo table swaps
  adopt ctx (Renaming table visiting renamed stable) firing key form answer (Just target)
adopted _ _ _ = throwIO (userError "A renamed answer needs the memo of --acyclic=plausible")

unchanged :: ReduceContext -> Memo -> IORef (Map.Map Int Int) -> Store Expression -> IO (Int -> IO Bool)
unchanged ctx (Memo _ ledger _ _ (Kin _ _ producers coins) _) table swaps = do
  Ledger _ spelt <- readIORef ledger
  minters <- readIORef producers
  stamps <- readIORef coins
  checked <- newIORef IntSet.empty
  terms <- newIORef Map.empty
  let go :: Int -> IO Bool
      go idx = do
        known <- readIORef table
        seen <- readIORef checked
        case Map.lookup idx known of
          Just other -> pure (idx == other)
          Nothing | IntSet.member idx seen -> pure False
          Nothing -> do
            clocked ctx
            modifyIORef' checked (IntSet.insert idx)
            same <- case (Map.lookup idx minters, Map.lookup idx stamps) of
              (Nothing, _) -> pure True
              (Just (Firing _ operands [] bindings), Just Stamped) -> do
                fixed <- maybe (pure True) (once terms static) bindings
                if fixed then every datum (lefts operands) else pure False
              (_, Just (Joint condition (left, right) Nothing Nothing)) -> every go (left : right : symbols condition)
              _ -> pure False
            when same (modifyIORef' table (Map.insert idx idx))
            pure same
      datum :: Int -> IO Bool
      datum idx = do
        known <- readIORef table
        case (Map.lookup idx spelt, Map.lookup idx known) of
          (Just bytes, Just other) -> pure (Map.lookup other spelt == Just bytes)
          _ -> go idx
      static :: Expression -> IO Bool
      static term
        | Just other <- lookup term (Map.findWithDefault [] (hashExpression term) swaps) = pure (term == other)
        | ExMeta name <- term, isName name = pure False
        | ExFormation bds <- term, any symbolic bds = pure False
        | otherwise = clocked ctx >> every (once terms static) (subterms term)
  pure go
  where
    every :: (item -> IO Bool) -> [item] -> IO Bool
    every _ [] = pure True
    every check (item : rest) = check item >>= \same -> if same then every check rest else pure False
    symbolic :: Binding -> Bool
    symbolic (BiLambda (FnSymbol _)) = True
    symbolic _ = False

adopt :: ReduceContext -> Renaming -> Firing -> Expression -> Expression -> Answer -> Maybe Expression -> IO Answer
adopt ctx renaming@(Renaming table visiting _ _) firing key form answer target = do
  clocked ctx
  modifyIORef' visiting (Set.insert firing)
  firing'@(Firing _ operands _ _) <- refired ctx renaming firing
  existing <- remembered ctx firing'
  look <- resolver ctx._sides
  case existing >>= \(first', answer') -> (first',answer',) <$> bijection' look (ended answer) (ended answer') of
    Just (first', answer', pairing) -> do
      modifyIORef' table (`Map.union` pairing)
      forM_ target $ \form' -> do
        ctx._saveEval (EvRecalled (ctx._nesting + 1) first' (ended answer'))
        stamp <- counted ctx._memo
        retained ctx._memo form' stamp (Answered answer')
        ctx._saveEval (EvMemoized (ctx._nesting + 1) form' (ended answer'))
      pure answer'
    Nothing -> do
      minters <- held ctx._memo
      known <- readIORef table
      let own = [idx | idx <- answered answer, Map.lookup idx minters == Just firing, Map.notMember idx known]
      stamps <- coins ctx._memo
      forM_ own $ \idx -> do
        fresh <- coined ctx
        modifyIORef' table (Map.insert idx fresh)
        respell ctx._memo idx fresh
        forM_ (Map.lookup idx stamps) (recoined operands fresh)
      answer' <- reanswered answer
      form' <- maybe (renamedTerm ctx renaming form) pure target
      remember ctx._memo firing' form' answer'
      table' <- readIORef table
      minted' ctx._memo firing' [fresh | idx <- own, Just fresh <- [Map.lookup idx table']]
      stamp <- counted ctx._memo
      retained ctx._memo form' stamp (Answered answer')
      ctx._saveEval (EvRenamed (ctx._nesting + 1) form' (ended answer') form [(idx, idx') | idx <- List.nub (symbols key ++ answered answer), Just idx' <- [Map.lookup idx table'], idx' /= idx])
      pure answer'
  where
    reanswered :: Answer -> IO Answer
    reanswered (Answer built normal) = Answer <$> renamedTerm ctx renaming built <*> renamedTerm ctx renaming normal
    reanswered (Joined normal) = Joined <$> renamedTerm ctx renaming normal
    reanswered (Fabricated normal) = Fabricated <$> renamedTerm ctx renaming normal
    reanswered Raised = pure Raised
    held :: Maybe Memo -> IO (Map.Map Int Firing)
    held (Just (Memo _ _ _ _ (Kin _ _ minters _) _)) = readIORef minters
    held Nothing = pure Map.empty
    coins :: Maybe Memo -> IO (Map.Map Int Coin)
    coins (Just (Memo _ _ _ _ (Kin _ _ _ stamps) _)) = readIORef stamps
    coins Nothing = pure Map.empty
    recoined :: [Either Int Bytes] -> Int -> Coin -> IO ()
    recoined operands fresh Stamped = do
      ctx._saveEval (EvMinted (ctx._nesting + 1) fresh operands)
      struck ctx._memo [(fresh, Stamped)]
    recoined _ fresh (Joint condition (left, right) bottom raised) = do
      forM_ bottom $ \idx -> do
        known <- readIORef table
        when (Map.notMember idx known) (coined ctx >>= modifyIORef' table . Map.insert idx)
      condition' <- reconditioned condition
      pair <- (,) <$> renamedSymbol ctx renaming left <*> renamedSymbol ctx renaming right
      bottom' <- traverse (renamedSymbol ctx renaming) bottom
      raised' <- traverse (renamedTerm ctx renaming) raised
      ctx._saveEval (EvJoined (ctx._nesting + 1) (Right condition') fresh pair bottom' raised')
      struck ctx._memo [(fresh, Joint condition' pair bottom' raised')]
    reconditioned :: Expression -> IO Expression
    reconditioned (ExFormation [BiLambda (FnSymbol idx)]) = (\idx' -> ExFormation [BiLambda (FnSymbol idx')]) <$> renamedSymbol ctx renaming idx
    reconditioned term = pure term
    minted' :: Maybe Memo -> Firing -> [Int] -> IO ()
    minted' (Just (Memo _ _ _ _ (Kin _ _ minters _) _)) firing' fresh = modifyIORef' minters (\known -> List.foldl' (\kept idx -> Map.insert idx firing' kept) known fresh)
    minted' Nothing _ _ = pure ()

refired :: ReduceContext -> Renaming -> Firing -> IO Firing
refired ctx renaming (Firing func operands normals bindings) =
  Firing func <$> mapM operand operands <*> mapM (renamedTerm ctx renaming) normals <*> traverse (renamedTerm ctx renaming) bindings
  where
    operand :: Either Int Bytes -> IO (Either Int Bytes)
    operand (Left idx) = Left <$> renamedSymbol ctx renaming idx
    operand bytes = pure bytes

once :: IORef (Store answer) -> (Expression -> IO answer) -> Expression -> IO answer
once table work term = do
  done <- readIORef table
  case lookup term (Map.findWithDefault [] (hashExpression term) done) of
    Just again -> pure again
    Nothing -> do
      made <- evaluate =<< work term
      made <$ modifyIORef' table (Map.insertWith (++) (hashExpression term) [(term, made)])

renamedTerm :: ReduceContext -> Renaming -> Expression -> IO Expression
renamedTerm ctx renaming@(Renaming _ _ renamed _) = goExpr
  where
    goExpr :: Expression -> IO Expression
    goExpr = once renamed (\expr -> clocked ctx >> nested expr)
    nested :: Expression -> IO Expression
    nested expr@(ExMeta name)
      | isName name = do
          side <- opened ctx._sides expr
          if side == expr then pure expr else dubbed =<< goExpr side
    nested whole@(ExFormation bds) = intact bds whole ExFormation <$> suffixed goBinding bds
    nested whole@(ExApplication expr arg) = intact (expr, arg) whole (uncurry ExApplication) <$> ((,) <$> goExpr expr <*> goArgument arg)
    nested whole@(ExDispatch expr attr) = intact expr whole (`ExDispatch` attr) <$> goExpr expr
    nested expr = pure expr
    goBinding :: Binding -> IO Binding
    goBinding bd@(BiTau attr expr) = intact expr bd (BiTau attr) <$> goExpr expr
    goBinding (BiLambda (FnSymbol idx)) = BiLambda . FnSymbol <$> renamedSymbol ctx renaming idx
    goBinding bd = pure bd
    goArgument :: Argument -> IO Argument
    goArgument arg@(ArTau attr expr) = intact expr arg (ArTau attr) <$> goExpr expr
    dubbed :: Expression -> IO Expression
    dubbed side = do
      name <- named ctx._sides side
      name <$ announced ctx{_nesting = ctx._nesting + 1} name side

announced :: ReduceContext -> Expression -> Expression -> IO ()
announced ctx name side = do
  fresh <- if name == side then pure False else told ctx._sides name
  when fresh (ctx._saveEval (EvShared ctx._nesting name side))

renamedSymbol :: ReduceContext -> Renaming -> Int -> IO Int
renamedSymbol ctx renaming@(Renaming table visiting _ stable) idx = do
  known <- readIORef table
  maybe unknown pure (Map.lookup idx known)
  where
    unknown :: IO Int
    unknown = do
      same <- stable idx
      if same then pure idx else replay
    replay :: IO Int
    replay = do
      minter <- case ctx._memo of
        Just (Memo _ _ _ _ (Kin _ _ minters _) _) -> Map.lookup idx <$> readIORef minters
        Nothing -> pure Nothing
      seen <- readIORef visiting
      case minter of
        Just firing | Set.notMember firing seen -> do
          kept <- remembered ctx firing
          forM_ kept (inner firing)
          maybe fresh pure . Map.lookup idx =<< readIORef table
        Just _ -> fresh
        Nothing -> idx <$ modifyIORef' table (Map.insert idx idx)
    inner :: Firing -> (Expression, Answer) -> IO Answer
    inner firing@(Firing func _ _ _) (form, answer) = do
      shut <- newIORef True
      adopt ctx{_nesting = ctx._nesting + 1, _saveEval = framed shut func} renaming firing form form answer Nothing
    framed :: IORef Bool -> T.Text -> SaveEvalFunc
    framed shut func record = do
      closed <- atomicModifyIORef' shut (False,)
      when closed (charged ctx{_nesting = ctx._nesting + 1} >> ctx._saveEval (EvFiring (ctx._nesting + 1) func ctx._judgment ctx._site))
      ctx._saveEval record
    fresh :: IO Int
    fresh = do
      made <- coined ctx
      respell ctx._memo idx made
      made <$ modifyIORef' table (Map.insert idx made)

parking :: NonEmpty Rewritten -> State -> IO a -> IO a
parking seq state action = action `catch` rethrow
  where
    rethrow :: ReduceException -> IO a
    rethrow (Stuck func) = throwIO (StuckAt func seq state)
    rethrow (OutOfSteps budget) = throwIO (OutOfStepsAt budget seq state)
    rethrow (Looping term) = throwIO (LoopingAt term seq state)
    rethrow failure = throwIO failure

unparked :: IO a -> IO a
unparked action = action `catch` rethrow
  where
    rethrow :: ReduceException -> IO a
    rethrow (StuckAt func _ _) = throwIO (Stuck func)
    rethrow (OutOfStepsAt budget _ _) = throwIO (OutOfSteps budget)
    rethrow (LoopingAt term _ _) = throwIO (Looping term)
    rethrow failure = throwIO failure

admitting :: Expression -> ReduceContext -> IO (Either (Acyclic, Expression) ReduceContext)
admitting term ctx = maybe (pure (Right ctx)) (`admitted` ctx) (entrance ctx._judgment term)

enter :: Expression -> ReduceContext -> IO ReduceContext
enter form ctx = admitted form ctx >>= either (refused form ctx) pure

refused :: Expression -> ReduceContext -> (Acyclic, Expression) -> IO a
refused form ctx (mode, before) = do
  ctx._saveEval (EvLooped ctx._nesting ctx._judgment mode before ctx._site Nothing)
  throwIO (Looping form)

severing :: Expression -> Expression -> State -> ReduceContext -> IO (Expression, ReduceContext)
severing term univ state ctx = case entrance ctx._judgment term of
  Just form -> either (,ctx) (term,) <$> sever (over term) form univ state ctx
  Nothing -> pure (term, ctx)
  where
    over :: Expression -> Maybe Attribute
    over (ExDispatch _ attr) = Just attr
    over _ = Nothing

sever :: Maybe Attribute -> Expression -> Expression -> State -> ReduceContext -> IO (Either Expression ReduceContext)
sever taken form univ state ctx = admitted form ctx >>= either cut (pure . Right)
  where
    cut :: (Acyclic, Expression) -> IO (Either Expression ReduceContext)
    cut loop = case form of
      ExFormation bds -> Left <$> severed taken univ ctx state form bds loop
      _ -> refused form ctx loop

severed :: Maybe Attribute -> Expression -> ReduceContext -> State -> Expression -> [Binding] -> (Acyclic, Expression) -> IO Expression
severed taken univ ctx state form bds (mode, before) = do
  call <- tracing ctx form
  reckoned <- case call of
    Just source -> spelled taken source
    Nothing -> do
      pending <- application ctx._facts form
      let source = case pending of
            Just (Application path True) -> path
            _ -> form
      pure (maybe source (ExDispatch source) taken)
  fresh <- coined ctx
  ctx._saveEval (EvLooped ctx._nesting ctx._judgment mode before ctx._site (Just (fresh, reckoned)))
  pure (ExFormation [BiLambda (FnSymbol fresh)])
  where
    spelled :: Maybe Attribute -> Expression -> IO Expression
    spelled (Just attr) found = pure (ExDispatch found attr)
    spelled Nothing found
      | ctx._reckoning = pure found
      | otherwise = argued univ ctx{_reckoning = True} state form bds found

passing :: ReduceContext -> Expression -> (Acyclic, Expression) -> IO ()
passing ctx form (mode, before) = do
  call <- tracing ctx form >>= maybe pending (pure . Just)
  ctx._saveEval (EvPassed ctx._nesting ctx._judgment mode before ctx._site form call)
  where
    pending :: IO (Maybe Expression)
    pending = do
      call <- application ctx._facts form
      forM_ call $ \source -> registered ctx._facts form source{_passed = True}
      pure ((._call) <$> call)

tracing :: ReduceContext -> Expression -> IO (Maybe Expression)
tracing ctx form = do
  call <- awaited ctx (evaluate =<< traced ctx._facts form)
  forM_ call (recited ctx . snd)
  pure (fst <$> call)

application :: Maybe Facts -> Expression -> IO (Maybe Application)
application Nothing _ = pure Nothing
application (Just (Facts _ _ _ calls)) form =
  lookup form . Map.findWithDefault [] (hashExpression form) <$> readIORef calls

registered :: Maybe Facts -> Expression -> Application -> IO ()
registered facts form call = forM_ facts $ \(Facts _ _ _ calls) ->
  modifyIORef' calls (Map.insertWith (\new old -> new ++ filter ((/= form) . fst) old) (hashExpression form) [(form, call)])

nested :: Expression -> Bool
nested (ExApplication target _) = nested target
nested target = not (null (fst (dispatched target)))

recited :: ReduceContext -> [(Expression, Expression)] -> IO ()
recited ctx = mapM_ (\(term, source) -> ctx._saveEval (EvRecalled ctx._nesting term source))

factual :: IO Facts
factual = Facts <$> newIORef Map.empty <*> newIORef (Lodgings Map.empty Map.empty) <*> newIORef Map.empty <*> newIORef Map.empty

noted :: ReduceContext -> Expression -> Expression -> IO ()
noted ctx object source = forM_ ctx._facts $ \(Facts facts lodgings _ _) -> do
  known <- (Just source ==) . lookup object . Map.findWithDefault [] (hashExpression object) <$> readIORef facts
  unless known $ do
    modifyIORef' facts (Map.insertWith (++) (hashExpression object) [(object, source)])
    modifyIORef' lodgings (\index -> fst (lodged Nothing index object))
    ctx._saveEval (EvRemembered ctx._nesting object source)
  where
    lodged :: Maybe (Expression, Attribute) -> Lodgings -> Expression -> (Lodgings, Expression)
    lodged edge index@(Lodgings nodes shapes) term@(ExFormation bds) = case [node | (node, _) <- Map.findWithDefault [] (hashExpression term) nodes, node == term] of
      node : _ -> (maybe index (\parent -> Lodgings (Map.adjust (map (adopted node parent)) (hashExpression node) nodes) shapes) edge, node)
      [] -> case List.foldl' (lodging term) (index, []) [(attr, body) | BiTau attr body@(ExFormation _) <- bds, attr /= AtRho] of
        (Lodgings inner shapes', kids) -> (Lodgings (Map.insertWith (++) (hashExpression term) [(term, Lodging (maybeToList edge) (reverse kids))] inner) (Map.insertWith (++) (shaped bds) [term] shapes'), term)
    lodged _ index term = (index, term)
    lodging :: Expression -> (Lodgings, [(Attribute, Expression)]) -> (Attribute, Expression) -> (Lodgings, [(Attribute, Expression)])
    lodging parent (index, kids) (attr, body) = case lodged (Just (parent, attr)) index body of
      (index', kid) -> index' `seq` (index', (attr, kid) : kids)
    adopted :: Expression -> (Expression, Attribute) -> (Expression, Lodging) -> (Expression, Lodging)
    adopted node parent (term, Lodging parents kids)
      | term == node = (term, Lodging (parent : parents) kids)
      | otherwise = (term, Lodging parents kids)

shaped :: [Binding] -> Int
shaped bds = hashExpression (ExFormation (rholess bds))

rholess :: [Binding] -> [Binding]
rholess = filter ((/= Just AtRho) . attributeFromBinding)

remembering :: Maybe Facts -> Expression -> IO Bool
remembering Nothing _ = pure False
remembering (Just (Facts facts _ _ _)) term = isJust . lookup term . Map.findWithDefault [] (hashExpression term) <$> readIORef facts

traced :: Maybe Facts -> Expression -> IO (Maybe (Expression, [(Expression, Expression)]))
traced Nothing _ = pure Nothing
traced (Just (Facts facts lodgings _ _)) form = do
  known <- readIORef facts
  index <- readIORef lodgings
  pure (go index known [] form)
  where
    go :: Lodgings -> Store Expression -> [Expression] -> Expression -> Maybe (Expression, [(Expression, Expression)])
    go index known passed term = listToMaybe [(named, (object, source) : hops) | (path, object, source) <- lodged index known term, object `notElem` passed, let (base, hops) = resolved index known (object : passed) source, Just named <- [rooted (foldl ExDispatch base path)]]
    resolved :: Lodgings -> Store Expression -> [Expression] -> Expression -> (Expression, [(Expression, Expression)])
    resolved index known passed source = case lookup source (Map.findWithDefault [] (hashExpression source) known) of
      Just _ -> fromMaybe (source, []) (go index known passed source)
      Nothing -> case source of
        ExApplication target arg -> first (`ExApplication` arg) (resolved index known passed target)
        ExDispatch target attr -> first (`ExDispatch` attr) (resolved index known passed target)
        _ -> (source, [])
    rooted :: Expression -> Maybe Expression
    rooted term = term <$ guard (grounded term)
    grounded :: Expression -> Bool
    grounded ExRoot = True
    grounded (ExDispatch target _) = grounded target
    grounded (ExApplication target _) = grounded target
    grounded _ = False
    lodged :: Lodgings -> Store Expression -> Expression -> [([Attribute], Expression, Expression)]
    lodged (Lodgings nodes shapes) known term@(ExFormation bds) = sortOn (\(path, object, _) -> (length path, object /= term)) [(descended distances object, object, source) | digest <- Set.toAscList (Set.fromList (map hashExpression (concatMap (map fst) (Map.elems distances)))), (object, source) <- Map.findWithDefault [] digest known, isJust (lookup object (Map.findWithDefault [] digest distances))]
      where
        distances :: Store Int
        distances = spread 0 matched (Map.fromListWith (++) [(hashExpression node, [(node, 0)]) | node <- matched])
        matched :: [Expression]
        matched = [node | node@(ExFormation inner) <- Map.findWithDefault [] (shaped bds) shapes, ExFormation (rholess inner) == ExFormation (rholess bds)]
        spread :: Int -> [Expression] -> Store Int -> Store Int
        spread _ [] reached = reached
        spread depth frontier reached = uncurry (spread (succ depth)) (List.foldl' (climbed (succ depth)) ([], reached) [parent | node <- frontier, (parent@(ExFormation above), _) <- lodging node, not (any isLambda above)])
        climbed :: Int -> ([Expression], Store Int) -> Expression -> ([Expression], Store Int)
        climbed depth (next, reached) parent
          | isJust (lookup parent (Map.findWithDefault [] (hashExpression parent) reached)) = (next, reached)
          | otherwise = (parent : next, Map.insertWith (++) (hashExpression parent) [(parent, depth)] reached)
        descended :: Store Int -> Expression -> [Attribute]
        descended reached node = case lookup node (Map.findWithDefault [] (hashExpression node) reached) of
          Just depth | depth > 0 -> concat (take 1 [attr : descended reached kid | (attr, kid) <- children node, lookup kid (Map.findWithDefault [] (hashExpression kid) reached) == Just (pred depth)])
          _ -> []
        lodging :: Expression -> [(Expression, Attribute)]
        lodging node = maybe [] (\(Lodging parents _) -> parents) (lookup node (Map.findWithDefault [] (hashExpression node) nodes))
        children :: Expression -> [(Attribute, Expression)]
        children node = maybe [] (\(Lodging _ kids) -> kids) (lookup node (Map.findWithDefault [] (hashExpression node) nodes))
    lodged _ _ _ = []

coined :: ReduceContext -> IO Int
coined ctx = atomicModifyIORef' ctx._minted (\count -> (succ count, succ count))

fired :: Expression -> ReduceContext -> Expression -> State -> Expression -> IO (Expression, State)
fired univ ctx site state form = sever Nothing form univ state ctx{_judgment = Evaluation, _site = site} >>= either (pure . (,state)) kindled
  where
    kindled :: ReduceContext -> IO (Expression, State)
    kindled entered = do
      deep <- deeper entered
      deep._evaluate deep state form univ

voided :: ReduceContext -> Expression -> IO (Maybe [Attribute])
voided ReduceContext{_facts = Nothing} _ = pure Nothing
voided ctx@ReduceContext{_facts = Just (Facts facts _ _ _)} form@(ExFormation _) = do
  known <- readIORef facts
  let (voids, hops) = sourced known form
  recited ctx hops
  pure voids
voided _ _ = pure Nothing

declaring :: ReduceContext -> IO (Expression -> Bool)
declaring ReduceContext{_facts = Nothing} = pure (const False)
declaring ReduceContext{_facts = Just (Facts facts _ _ _)} = (\known form -> maybe False (AtPhi `notElem`) (fst (sourced known form))) <$> readIORef facts

sourced :: Store Expression -> Expression -> (Maybe [Attribute], [(Expression, Expression)])
sourced known form = fromMaybe (Nothing, []) (placed known [] form)
  where
    placed :: Store Expression -> [Expression] -> Expression -> Maybe (Maybe [Attribute], [(Expression, Expression)])
    placed known passed term = listToMaybe (applied ++ taken)
      where
        sources :: [Expression]
        sources = [source | term `notElem` passed, (object, source) <- Map.findWithDefault [] (hashExpression term) known, object == term]
        applied :: [(Maybe [Attribute], [(Expression, Expression)])]
        applied = [second ((term, source) :) (headed known (term : passed) head') | source@(ExApplication head' _) <- sources]
        taken :: [(Maybe [Attribute], [(Expression, Expression)])]
        taken = [(voids, [(term, source)]) | source <- sources, Just voids <- [took known (term : passed) term source]]
    took :: Store Expression -> [Expression] -> Expression -> Expression -> Maybe (Maybe [Attribute])
    took known passed (ExFormation bds) (ExDispatch target@(ExFormation _) attr) = case fst =<< placed known passed target of
      Just voids | attr `elem` voids -> Nothing
      Just _ -> Just (Just [void | BiVoid void <- bds])
      Nothing -> Just Nothing
    took _ _ (ExFormation bds) (ExDispatch _ _) = Just (Just [attr | BiVoid attr <- bds])
    took _ _ _ _ = Just Nothing
    headed :: Store Expression -> [Expression] -> Expression -> (Maybe [Attribute], [(Expression, Expression)])
    headed known passed (ExApplication head' _) = headed known passed head'
    headed known passed head'@(ExFormation inner) = fromMaybe (Just [attr | BiVoid attr <- inner], []) (placed known passed head')
    headed _ _ _ = (Nothing, [])

called :: Expression -> ReduceContext -> Expression -> [Binding] -> IO (Maybe Expression)
called univ ctx form known = fmap (uncurry applied) <$> declared univ ctx form
  where
    applied :: Expression -> [Binding] -> Expression
    applied path voids = foldl ExApplication path [ArTau attr value | BiTau attr value <- known, attr /= AtRho, BiVoid attr `elem` voids]

declared :: Expression -> ReduceContext -> Expression -> IO (Maybe (Expression, [Binding]))
declared univ ctx form = traced ctx._facts form >>= maybe (pure Nothing) placed
  where
    placed :: (Expression, [(Expression, Expression)]) -> IO (Maybe (Expression, [Binding]))
    placed (call, hops) = do
      recited ctx hops
      pure ((erased call,) <$> located (erased call) (fromMaybe univ ctx._universe))
    located :: Expression -> Expression -> Maybe [Binding]
    located ExRoot (ExFormation bds) = Just bds
    located (ExDispatch path attr) whole = case located path whole of
      Just siblings -> listToMaybe [inner | BiTau attr' (ExFormation inner) <- siblings, attr' == attr]
      Nothing -> Nothing
    located _ _ = Nothing
    erased :: Expression -> Expression
    erased (ExApplication target _) = erased target
    erased (ExDispatch target attr) = ExDispatch (erased target) attr
    erased other = other

argued :: Expression -> ReduceContext -> State -> Expression -> [Binding] -> Expression -> IO Expression
argued univ ctx state site bds call = foldl ExDispatch <$> go inner <*> pure attrs
  where
    attrs :: [Attribute]
    inner :: Expression
    (attrs, inner) = dispatched call
    go :: Expression -> IO Expression
    go (ExApplication target (ArTau attr body)) = do
      target' <- go target
      ExApplication target' . ArTau attr <$> reckoned attr body
    go term = pure term
    reckoned :: Attribute -> Expression -> IO Expression
    reckoned _ body@(ExFormation [BiLambda (FnSymbol _)]) = pure body
    reckoned attr body = do
      placed <- ctx._engine._contextualize body (ExFormation (filter (not . named attr) bds))
      figured (ExDispatch site attr) placed
    named :: Attribute -> Binding -> Bool
    named attr (BiTau attr' _) = attr == attr'
    named _ _ = False
    figured :: Expression -> Expression -> IO Expression
    figured place placed = unparked $ do
      (answer, state') <- worked place placed state
      if hanging answer
        then fst <$> worked (ExDispatch place AtPhi) (ExDispatch answer AtPhi) state'
        else pure answer
      where
        worked :: Expression -> Expression -> State -> IO (Expression, State)
        worked place' placed' state' = do
          (normal, morphed) <- settled placed' univ state' =<< opening Morphing ctx{_site = place'}
          case normal of
            ExFormation _
              | thrown ctx._raising normal -> pure (normal, morphed)
              | otherwise -> fired univ ctx place' morphed normal
            _ -> pure (normal, morphed)
        hanging :: Expression -> Bool
        hanging (ExFormation bds) = not (any isLambda bds) && or [not (xiFree body) | BiTau AtPhi body <- bds]
        hanging _ = False

admitted :: Expression -> ReduceContext -> IO (Either (Acyclic, Expression) ReduceContext)
admitted form ctx = maybe (pure (Right ctx)) remembered ctx._acyclic
  where
    remembered :: Acyclic -> IO (Either (Acyclic, Expression) ReduceContext)
    remembered mode = do
      hits <- repeats mode form ctx
      pure (maybe (Right ctx{_entered = seenInsert (digest ctx mode form) form ctx._entered}) (\before -> Left (mode, before)) (listToMaybe (drop ctx._maxLoops hits)))

repeats :: Acyclic -> Expression -> ReduceContext -> IO [Expression]
repeats mode form ctx = do
  look <- resolver ctx._sides
  depth <- gauge ctx._sides
  start <- maybe (pure Map.empty) readIORef (searching ctx._memo)
  known <- maybe (pure Map.empty) (\(Facts facts _ _ _) -> readIORef facts) ctx._facts
  answers <- case ctx._memo of
    Just (Memo store _ _ _ _ _)
      | ctx._judgment == Dataization
      , Just _ <- siting form ->
          readIORef store
    _ -> pure Map.empty
  (hits, kept) <- awaited ctx (evaluate (forced (goHits (repeated look depth (sibling known (origins known form)) (continued look answers) mode) start (succ ctx._maxLoops) stack)))
  mapM_ (\ref -> writeIORef ref (bounded kept)) (searching ctx._memo)
  pure hits
  where
    stack :: [Expression]
    stack = Map.findWithDefault [] (digest ctx mode form) ctx._entered
    goHits :: (Expression -> Searched -> (Bool, Searched)) -> Searched -> Int -> [Expression] -> ([Expression], Searched)
    goHits _ kept 0 _ = ([], kept)
    goHits _ kept _ [] = ([], kept)
    goHits match kept wanted (before : rest) = case match before kept of
      (True, kept') -> first (before :) (goHits match kept' (pred wanted) rest)
      (False, kept') -> goHits match kept' wanted rest
    forced :: ([Expression], Searched) -> ([Expression], Searched)
    forced result@(hits, kept) = length hits `seq` kept `seq` result
    bounded :: Searched -> Searched
    bounded kept
      | Map.size kept > 1000000 = Map.empty
      | otherwise = kept
    searching :: Maybe Memo -> Maybe (IORef Searched)
    searching = fmap (\(Memo _ _ _ _ _ searched) -> searched)
    repeated :: (T.Text -> Maybe Expression) -> (T.Text -> Maybe Int) -> (Expression -> Bool) -> (Expression -> Bool) -> Acyclic -> Expression -> Searched -> (Bool, Searched)
    repeated look _ _ _ Proven before kept = (alike' look form before, kept)
    repeated look depth kin continues Plausible before kept
      | Just site <- siting form = (siting before == Just site && not (shrunk look before) && not (descended look before) && not (continues before) && (before `notElem` ctx._lent || alike' look form before), kept)
      | kin before && not (atomic form) && not (shrunk look before) && not (apart before) = (True, kept)
      | kin before && ctx._judgment /= Morphing && not (shrunk look before) && not (apart before) = (True, kept)
      | atomic form = akin'' look depth kept before form
      | otherwise = within'' look kept before form
    shrunk :: (T.Text -> Maybe Expression) -> Expression -> Bool
    shrunk look (ExFormation above) = any (\body -> held look older body || any (`nested` body) older) (changed above form)
      where
        older :: [Expression]
        older = [body | BiTau attr body <- above, attr /= AtRho]
        nested :: Expression -> Expression -> Bool
        nested outer inner = named outer inner && not (named inner outer)
        named :: Expression -> Expression -> Bool
        named outer = held' (reached look) look [outer]
    shrunk _ _ = False
    reached :: (T.Text -> Maybe Expression) -> Expression -> [Expression]
    reached look term = case (bound term, term) of
      (Just body, _) -> [body]
      (_, ExApplication callee (ArTau _ arg)) | isJust (bound callee) -> [arg]
      _ -> parts look term
    bound :: Expression -> Maybe Expression
    bound (ExDispatch target attr) = do
      ExFormation bds <- if target == ExRoot then ctx._universe else bound target
      listToMaybe [body | BiTau attr' body <- bds, attr' == attr]
    bound _ = Nothing
    changed :: [Binding] -> Expression -> [Expression]
    changed above (ExFormation bds) = [body | BiTau attr body <- bds, attr /= AtRho, BiTau attr body `notElem` above]
    changed _ _ = []
    apart :: Expression -> Bool
    apart (ExFormation above)
      | ExFormation own <- form
      , not (atomic form) =
          or [body /= body' | attr <- sites ctx._symbolic, BiTau name body <- own, name == attr, ground body, BiTau name' body' <- above, name' == attr, ground body']
    apart _ = False
    siting :: Expression -> Maybe (T.Text, Binding)
    siting (ExFormation bds) = sited ctx._symbolic bds
    siting _ = Nothing
    continued :: (T.Text -> Maybe Expression) -> Store (Int, Kept) -> Expression -> Bool
    continued look answers = follows
      where
        follows :: Expression -> Bool
        follows before =
          or
            [ same parent result && not (same form before)
            | (term, (_, Answered (Fabricated result))) <- Map.findWithDefault [] (hashExpression before) answers
            , term == before
            , Just parent <- [projected]
            ]
        projected :: Maybe Expression
        projected = do
          ExFormation own <- pure form
          parent <- rho own
          ExFormation bds <- resolved parent
          actual <- listToMaybe [inner | BiTau AtPhi (ExFormation inner) <- bds]
          parent <$ guard (same (ExFormation (rholess own)) (ExFormation (rholess actual)))
        resolved :: Expression -> Maybe Expression
        resolved (ExMeta name) = look name >>= resolved
        resolved term = Just term
        same :: Expression -> Expression -> Bool
        same left right = left == right || maybe False (all (uncurry (==)) . Map.toList) (bijection' look left right)
    rho :: [Binding] -> Maybe Expression
    rho bds = listToMaybe [body | BiTau AtRho body <- bds]
    descended :: (T.Text -> Maybe Expression) -> Expression -> Bool
    descended look (ExFormation above)
      | ExFormation own <- form
      , Just inner <- rho own
      , Just outer <- rho above =
          held look (pieces outer) inner
      where
        pieces :: Expression -> [Expression]
        pieces (ExMeta name) | Just term <- look name = pieces term
        pieces term = parts look term
    descended _ _ = False
    sibling :: Store Expression -> Set.Set [Attribute] -> Expression -> Bool
    sibling known own before = not (Set.null own) && not (Set.disjoint own (origins known before))
    origins :: Store Expression -> Expression -> Set.Set [Attribute]
    origins known start = case goCollect (Map.singleton (hashExpression start) [(start, 0)]) Map.empty [(start, 0)] 1 of
      edges -> Map.findWithDefault Set.empty 0 (goSpread (reversed edges) (fitting (sum [length attrs | found <- Map.elems edges, (_, attrs) <- found])) (seeds edges))
      where
        goCollect :: Store Int -> Map.Map Int [(Maybe Int, [Attribute])] -> [(Expression, Int)] -> Int -> Map.Map Int [(Maybe Int, [Attribute])]
        goCollect _ edges [] _ = edges
        goCollect ids edges ((term, index) : rest) next = case List.foldl' (goSource []) (ids, [], [], next) [source | (object, source) <- Map.findWithDefault [] (hashExpression term) known, object == term] of
          (ids', found, fresh, next') -> goCollect ids' (Map.insert index found edges) (fresh ++ rest) next'
        goSource :: [Attribute] -> (Store Int, [(Maybe Int, [Attribute])], [(Expression, Int)], Int) -> Expression -> (Store Int, [(Maybe Int, [Attribute])], [(Expression, Int)], Int)
        goSource attrs (ids, found, fresh, next) ExRoot = (ids, (Nothing, attrs) : found, fresh, next)
        goSource attrs acc (ExApplication target _) = goSource attrs acc target
        goSource attrs acc (ExDispatch target attr) = goSource (attr : attrs) acc target
        goSource attrs (ids, found, fresh, next) source@(ExFormation _) = case lookup source (Map.findWithDefault [] (hashExpression source) ids) of
          Just index -> (ids, (Just index, attrs) : found, fresh, next)
          Nothing -> (Map.insertWith (++) (hashExpression source) [(source, next)] ids, (Just next, attrs) : found, (source, next) : fresh, succ next)
        goSource _ acc _ = acc
        reversed :: Map.Map Int [(Maybe Int, [Attribute])] -> Map.Map Int [(Int, [Attribute])]
        reversed edges = Map.fromListWith (++) [(base, [(index, attrs)]) | (index, found) <- Map.toList edges, (Just base, attrs) <- found]
        fitting :: Int -> [Attribute] -> Bool
        fitting limit attrs = length attrs <= limit && charted attrs
        seeds :: Map.Map Int [(Maybe Int, [Attribute])] -> [(Int, Set.Set [Attribute])]
        seeds edges = [(index, Set.singleton attrs) | (index, found) <- Map.toList edges, (Nothing, attrs) <- found, charted attrs]
        goSpread :: Map.Map Int [(Int, [Attribute])] -> ([Attribute] -> Bool) -> [(Int, Set.Set [Attribute])] -> Map.Map Int (Set.Set [Attribute])
        goSpread uses fit = goWork Map.empty
          where
            goWork :: Map.Map Int (Set.Set [Attribute]) -> [(Int, Set.Set [Attribute])] -> Map.Map Int (Set.Set [Attribute])
            goWork found [] = found
            goWork found ((index, paths) : rest) = case Set.difference paths (Map.findWithDefault Set.empty index found) of
              fresh
                | Set.null fresh -> goWork found rest
                | otherwise -> goWork (Map.insertWith Set.union index fresh found) ([(user, Set.filter fit (Set.map (++ attrs) fresh)) | (user, attrs) <- Map.findWithDefault [] index uses] ++ rest)
    charted :: [Attribute] -> Bool
    charted attrs = maybe True (\world -> isJust (foldM entered world (take (length attrs - 1) attrs))) ctx._universe
      where
        entered :: Expression -> Attribute -> Maybe Expression
        entered (ExFormation bds) attr = listToMaybe [inner | BiTau attr' inner@(ExFormation _) <- bds, attr' == attr]
        entered _ _ = Nothing
    atomic :: Expression -> Bool
    atomic (ExFormation bds) = any isLambda bds
    atomic _ = False

digest :: ReduceContext -> Acyclic -> Expression -> Int
digest ctx Plausible (ExFormation bds)
  | Just (name, site) <- sited ctx._symbolic bds = hashExpression (ExFormation [BiLambda (Function name), site])
digest _ Proven term = hashShape term
digest _ Plausible term = hashSkeleton term

entrance :: Judgment -> Expression -> Maybe Expression
entrance Dataization term@(ExFormation bds)
  | boxed bds || isJust (lambda bds) = Just term
entrance Morphing (ExDispatch form@(ExFormation bds) _)
  | isJust (lambda bds) || boxed bds = Just form
entrance Evaluation term@(ExFormation bds)
  | isJust (lambda bds) = Just term
entrance _ _ = Nothing

lambda :: [Binding] -> Maybe (T.Text, Expression)
lambda bds = case partition isLambda bds of
  ([BiLambda (Function func)], rest) -> Just (func, ExFormation rest)
  _ -> Nothing

isLambda :: Binding -> Bool
isLambda (BiLambda _) = True
isLambda _ = False

morph' :: Morphed -> Expression -> State -> ReduceContext -> IO (Morphed, State)
morph' = morph'' True

morph'' :: Bool -> Morphed -> Expression -> State -> ReduceContext -> IO (Morphed, State)
morph'' owner start univ state entry = go start univ state entry
  where
    go :: Morphed -> Expression -> State -> ReduceContext -> IO (Morphed, State)
    go (expr@(ExMeta name), seq) univ state caller
      | isName name = do
          side <- opened caller._sides expr
          if side == expr then throwIO (Unmorphable expr) else go (side, seq) univ state caller
    go (expr, seq) univ state caller = do
      (term, entered) <- severing expr univ state =<< parking seq state (universed univ caller{_judgment = Morphing})
      ctx <- opening Morphing =<< deeper entered
      parking seq state $ do
        reached <- maybe (maybe (inferred term univ state ctx ctx._engine._morphing) (unknown ctx) (dimmed term)) (\raise -> pure (Just (In.Answered (Morphing, "raise") raise, state))) (raised term)
        case reached of
          Just (In.Answered step built, state') -> do
            when owner (ctx._saveEval (EvMorphed ctx._nesting built))
            seq' <- leadsTo seq step built ctx
            pure ((built, seq'), state')
          Just (In.Onward way built world, state') -> do
            (morphed, state'') <- onward seq state' way univ built ctx
            go morphed world state'' ctx
          Nothing -> throwIO (Unmorphable term)
      where
        raised :: Expression -> Maybe Expression
        raised (ExDispatch target@(ExFormation _) _)
          | thrown caller._raising target = Just target
        raised _ = Nothing
        dimmed :: Expression -> Maybe Expression
        dimmed term@(ExDispatch (ExFormation bds) _)
          | [BiLambda (FnSymbol _)] <- filter isLambda bds = Just term
        dimmed _ = Nothing
        unknown :: ReduceContext -> Expression -> IO (Maybe (In.Conclusion Expression, State))
        unknown ctx term = do
          fresh <- coined ctx
          ctx._saveEval (EvOpaqued ctx._nesting fresh term)
          pure (Just (In.Answered (Morphing, "opaque") (ExFormation [BiLambda (FnSymbol fresh)]), state))

morph :: Expression -> State -> ReduceContext -> IO (Expression, [Rewritten], State)
morph universe state caller@ReduceContext{..} = do
  expr <- locatedExpression _locator universe
  vetted Morphing expr caller
  prepared <- try (universed universe caller)
  case prepared of
    Left (OutOfSteps _) | _partial -> pure (expr, [(universe, Nothing)], state)
    Left failure -> throwIO (failure :: ReduceException)
    Right univCtx -> reduced expr =<< opening Morphing univCtx
  where
    reduced :: Expression -> ReduceContext -> IO (Expression, [Rewritten], State)
    reduced expr ctx = do
      result <- try (morph' (expr, (universe, Nothing) :| []) universe state ctx)
      case result of
        Right ((morphed, seq), state') -> (,reverse (NE.toList seq),state') <$> spelled _sides morphed
        Left (StuckAt func seq parked) | _partial -> residue seq parked{_stuck = Just func}
        Left (OutOfStepsAt _ seq parked) | _partial -> residue seq parked
        Left (OutOfSteps _) | _partial -> pure (expr, [(universe, Nothing)], state)
        Left (LoopingAt _ seq parked) -> residue seq parked
        Left failure -> throwIO (failure :: ReduceException)
    residue :: NonEmpty Rewritten -> State -> IO (Expression, [Rewritten], State)
    residue seq parked = do
      expr <- spelled _sides =<< locatedExpression _locator (fst (NE.head seq))
      pure (expr, reverse (NE.toList seq), parked)

vetted :: Judgment -> Expression -> ReduceContext -> IO ()
vetted judgment expr ctx = unless (ctx._engine._normal expr) (throwIO (Abnormal judgment expr))

inferred :: Expression -> Expression -> State -> ReduceContext -> [In.Inference value] -> IO (Maybe (In.Conclusion value, State))
inferred expr univ state ctx rules = do
  ordered <- if ctx._shuffle then shuffle rules else pure rules
  matched <- go ordered
  traverse (premised state) matched
  where
    go :: [In.Inference value] -> IO (Maybe (In.Premises value))
    go [] = pure Nothing
    go (rule : rest) = rule (RuleContext (execBuildTerm univ ctx) (Just univ) ctx._engine._normal False) expr univ >>= maybe (go rest) (pure . Just)
    premised :: State -> In.Premises value -> IO (In.Conclusion value, State)
    premised state' (In.Concludes conclusion) = pure (conclusion, state')
    premised state' (In.Morphs term world next) = do
      (morphed, state'') <- detached term world state' ctx
      next morphed >>= premised state''
    premised state' (In.Evaluates form world next) = do
      (answer, state'') <- ctx._evaluate ctx{_working = Just expr} state' form world
      next answer >>= premised state''
    premised state' (In.Contextualizes term context next) = ctx._engine._contextualize term context >>= next >>= premised state'

onward :: NonEmpty Rewritten -> State -> In.Way -> Expression -> Expression -> ReduceContext -> IO (Morphed, State)
onward seq state (In.Taken step) _ expr ctx = do
  seq' <- leadsTo seq step expr ctx
  pure ((expr, seq'), state)
onward seq state (In.Normalized step) univ expr' ctx = do
  expr <- shared ctx expr'
  labelled <- leadsTo seq step expr ctx
  if fed expr
    then do
      symbol <- coined ctx
      let answer = ExFormation [BiLambda (FnSymbol symbol)]
      ctx._saveEval (EvFed ctx._nesting symbol (rooted expr))
      seq' <- leadsTo labelled (Morphing, "fed") answer ctx
      pure ((answer, seq'), state)
    else do
      normal@(term, _) <- normalized expr labelled ctx
      unless (term `elem` [expr, bare expr]) (ctx._saveEval (EvNormalized ctx._nesting (rooted expr) term))
      pure (normal, state)
  where
    fed :: Expression -> Bool
    fed (ExApplication inner (ArTau AtRho _)) = fed inner
    fed (ExApplication inner _) = symbolic inner
    fed _ = False
    symbolic :: Expression -> Bool
    symbolic (ExApplication inner _) = symbolic inner
    symbolic (ExFormation [BiLambda (FnSymbol _)]) = True
    symbolic _ = False
    bare :: Expression -> Expression
    bare (ExApplication inner _) = bare inner
    bare inner = inner
    rooted :: Expression -> Expression
    rooted inner
      | inner == univ = ExRoot
    rooted (ExDispatch inner attr) = ExDispatch (rooted inner) attr
    rooted (ExApplication inner arg) = ExApplication (rooted inner) arg
    rooted inner = inner
onward seq state (In.Named step) univ expr ctx = case ctx._universe of
  Just world -> onward seq state (In.Taken step) univ world ctx
  Nothing -> onward seq state (In.Normalized step) univ expr ctx
onward seq state (In.Staged stage) _ expr ctx = morph' (expr, seq) stage state ctx

shared :: ReduceContext -> Expression -> IO Expression
shared ctx whole = do
  walked <- newIORef Map.empty
  judged <- newIORef Map.empty
  walk walked judged whole
  where
    walk :: IORef (Store (Maybe Expression)) -> IORef (Store (Bool, Bool)) -> Expression -> IO Expression
    walk walked judged = go
      where
        go :: Expression -> IO Expression
        go term = fromMaybe term <$> once walked changed term
        changed :: Expression -> IO (Maybe Expression)
        changed term = do
          made <- nested term
          pure (if made == term then Nothing else Just made)
        nested :: Expression -> IO Expression
        nested term@(ExApplication head' arg) = do
          head'' <- go head'
          arg' <- goArgument arg
          pure (if head'' == head' && arg' == arg then term else ExApplication head'' arg')
        nested term@(ExDispatch inner attr) = do
          inner' <- go inner
          pure (if inner' == inner then term else ExDispatch inner' attr)
        nested term = pure term
        goArgument :: Argument -> IO Argument
        goArgument arg@(ArTau AtRho _) = pure arg
        goArgument arg@(ArTau attr expr) = intact expr arg (ArTau attr) <$> (goValue =<< go expr)
        goValue :: Expression -> IO Expression
        goValue value@(ExMeta _) = pure value
        goValue value@(ExApplication inner (ArTau AtRho _)) = do
          worth <- worthy value
          look <- resolver ctx._sides
          if worth && dispatching look inner then goValue inner else kept value
        goValue value = kept value
        kept :: Expression -> IO Expression
        kept value = do
          worth <- worthy value
          if worth
            then do
              name <- minted ctx._sides value
              name <$ announced ctx name value
            else pure value
        worthy :: Expression -> IO Bool
        worthy value = uncurry (&&) <$> traits value
        traits :: Expression -> IO (Bool, Bool)
        traits = once judged judge
        judge :: Expression -> IO (Bool, Bool)
        judge (ExApplication inner (ArTau _ arg)) = do
          (closed, growing) <- traits inner
          (closed', growing') <- traits arg
          pure (closed && closed', growing || growing')
        judge (ExDispatch inner _) = do
          (closed, growing) <- traits inner
          pure (closed, growing || not (path inner))
        judge (ExMeta name) = pure (isName name, True)
        judge term = pure (atomic term, False)
    dispatching :: (T.Text -> Maybe Expression) -> Expression -> Bool
    dispatching _ (ExDispatch _ _) = True
    dispatching look (ExApplication inner _) = dispatching look inner
    dispatching look (ExMeta name) = maybe False (dispatching look) (look name)
    dispatching _ _ = False
    path :: Expression -> Bool
    path (ExDispatch inner _) = path inner
    path ExRoot = True
    path _ = False
    atomic :: Expression -> Bool
    atomic (ExFormation _) = True
    atomic ExRoot = True
    atomic (ExBytes _) = True
    atomic ExTermination = True
    atomic _ = False

leadsTo :: NonEmpty Rewritten -> (Judgment, String) -> Expression -> ReduceContext -> IO (NonEmpty Rewritten)
leadsTo ((current, _) :| rest) rule expr ReduceContext{..} = do
  updated <- withLocatedExpression _locator expr current
  pure ((updated, Nothing) :| (current, Just rule) : rest)

normalized :: Expression -> NonEmpty Rewritten -> ReduceContext -> IO (Expression, NonEmpty Rewritten)
normalized expr seq ctx@ReduceContext{..} = do
  measured ctx expr
  taken <- newIORef Map.empty
  peeled <- newIORef Map.empty
  copies <- newIORef Map.empty
  go taken peeled copies expr seq
  where
    go :: IORef (Store Expression) -> IORef (Store Expression) -> IORef (Store Expression) -> Expression -> NonEmpty Rewritten -> IO (Expression, NonEmpty Rewritten)
    go taken peeled copies term chain = do
      whole <- withLocatedExpression _locator term (fst (NE.head chain))
      (rewrittens, exceeded) <- rewrite whole _engine._normalization (rewriteContext taken peeled copies ctx)
      when exceeded $ do
        _saveEval (EvExceeded _nesting _maxCycles _judgment _site)
        throwIO (OutOfSteps (Cycles _maxCycles))
      let (rw :| rws) = NE.reverse rewrittens
          chain' = rw :| rws <> NE.tail chain
      term' <- locatedExpression _locator (fst rw)
      look <- resolver _sides
      let unfolded = spined look False term'
      if unfolded == term' then pure (term', chain') else go taken peeled copies unfolded chain'
    spined :: (T.Text -> Maybe Expression) -> Bool -> Expression -> Expression
    spined look _ (ExDispatch term attr) = ExDispatch (spined look True term) attr
    spined look _ (ExApplication term arg) = ExApplication (spined look True term) arg
    spined look True term@(ExMeta name) = fromMaybe term (look name)
    spined _ _ term = term
    rewriteContext :: IORef (Store Expression) -> IORef (Store Expression) -> IORef (Store Expression) -> ReduceContext -> RewriteContext
    rewriteContext taken peeled copies whole@ReduceContext{..} =
      RewriteContext _locator _maxDepth _maxCycles _depthSensitive _universe _buildTerm _engine._normal _engine._matching MtDisabled Nothing (\term -> clocked whole >> (measured whole =<< locatedExpression _locator term) >> _saveStep term) (made taken peeled copies whole)
    made :: IORef (Store Expression) -> IORef (Store Expression) -> IORef (Store Expression) -> ReduceContext -> Expression -> Expression -> IO ()
    made _ _ copies whole redex@(ExApplication head' arg@(ArTau attr _)) object@(ExFormation bds)
      | attr /= AtRho && object /= head' = do
          made' <- readIORef copies
          let target = nameIn whole._universe head'
              call = ExApplication target arg
          if lookup redex (Map.findWithDefault [] (hashExpression redex) made') == Just object
            then whole._saveEval (EvRecalled whole._nesting call object)
            else do
              modifyIORef' copies (Map.insertWith (++) (hashExpression redex) [(redex, object)])
              whole._saveEval (EvApplied whole._nesting whole._judgment call object whole._site)
              when (copied bds) $ do
                known <- remembering whole._facts head'
                if known
                  then noted whole object redex
                  else when (isJust whole._acyclic) $ do
                    path <- maybe target (._call) <$> application whole._facts head'
                    when (nested path) (registered whole._facts object (Application (ExApplication path arg) False))
    made taken _ _ whole redex@(ExApplication head' (ArTau AtRho _)) object@(ExFormation bds) = do
      when (orphan head') (whole._saveEval EvParented)
      pending <- readIORef taken
      forM_ (lookup redex (Map.findWithDefault [] (hashExpression redex) pending)) (if copied bds then noted whole object else located whole object)
    made taken peeled _ whole redex@(ExDispatch target attr) object = do
      when (object /= ExTermination) (whole._saveEval EvDispatched)
      when (attr /= AtRho) $ do
        stripped peeled whole target attr
        dispatched taken peeled whole redex object
    made _ _ _ _ _ _ = pure ()
    orphan :: Expression -> Bool
    orphan (ExFormation bds) = AtRho `elem` [attr | BiVoid attr <- bds]
    orphan _ = False
    stripped :: IORef (Store Expression) -> ReduceContext -> Expression -> Attribute -> IO ()
    stripped peeled whole target@(ExFormation bds) attr = do
      known <- remembering whole._facts target
      when known (modifyIORef' peeled (Map.insertWith (++) (hashExpression (left bds)) [(left bds, target)]))
      where
        left :: [Binding] -> Expression
        left inner = ExFormation [bd | bd <- inner, attributeFromBinding bd /= Just attr]
    stripped _ _ _ _ = pure ()
    dispatched :: IORef (Store Expression) -> IORef (Store Expression) -> ReduceContext -> Expression -> Expression -> IO ()
    dispatched taken peeled whole redex object@(ExApplication (ExFormation _) (ArTau AtRho _)) =
      sourced peeled whole redex >>= mapM_ (\path -> modifyIORef' taken (Map.insertWith (++) (hashExpression object) [(object, path)]))
    dispatched _ peeled whole redex object@(ExFormation bds) = sourced peeled whole redex >>= mapM_ (if copied bds then noted whole object else located whole object)
    dispatched taken peeled whole redex (ExApplication name@(ExMeta _) rho@(ArTau AtRho _)) = do
      side <- opened whole._sides name
      case side of
        ExFormation bds
          | copied bds && side /= name ->
              let object = ExApplication side rho
               in sourced peeled whole redex >>= mapM_ (\path -> modifyIORef' taken (Map.insertWith (++) (hashExpression object) [(object, path)]))
        _ -> pure ()
    dispatched _ _ _ _ _ = pure ()
    sourced :: IORef (Store Expression) -> ReduceContext -> Expression -> IO (Maybe Expression)
    sourced peeled whole redex@(ExDispatch target attr) = case worldly whole._universe redex of
      Just path -> pure (Just path)
      Nothing -> do
        known <- remembering whole._facts target
        held <- readIORef peeled
        plain <- maybe (pure Map.empty) (\(Facts _ _ places _) -> readIORef places) whole._facts
        let found = lookup target . Map.findWithDefault [] (hashExpression target)
        pure (if known then Just redex else (`ExDispatch` attr) <$> (found held <|> found plain))
    sourced _ _ _ = pure Nothing
    located :: ReduceContext -> Expression -> Expression -> IO ()
    located whole object source = forM_ whole._facts $ \(Facts _ _ places _) -> do
      held <- readIORef places
      when (isNothing (lookup object (Map.findWithDefault [] (hashExpression object) held))) (writeIORef places (Map.insertWith (++) (hashExpression object) [(object, source)] held))
    copied :: [Binding] -> Bool
    copied bds = boxed bds || isJust (lambda bds)
    worldly :: Maybe Expression -> Expression -> Maybe Expression
    worldly universe (ExDispatch target attr) = (`ExDispatch` attr) <$> worldly universe target
    worldly _ ExRoot = Just ExRoot
    worldly universe target = ExRoot <$ guard (Just target == universe)

universed :: Expression -> ReduceContext -> IO ReduceContext
universed _ ctx@ReduceContext{_universe = Just _} = pure ctx
universed univ ctx = do
  (normal, _) <- normalized univ ((univ, Nothing) :| []) ctx{_locator = ExRoot, _maxNodes = Nothing, _saveStep = dontSaveStep}
  ctx._saveEval (EvWorld normal)
  pure ctx{_universe = Just normal, _world = world (templates ctx._symbolic) normal}

insideUniverse :: Expression -> Expression -> ReduceContext -> IO (Expression, ReduceContext)
insideUniverse expr univ ctx@ReduceContext{_buildTerm = buildTerm} = case univ of
  ExFormation bds -> do
    (TeAttribute attr) <- buildTerm "random-tau" [] substEmpty
    let aiming = ctx{_locator = ExDispatch ExRoot attr}
        synthetic = ExFormation (BiTau attr expr : bds)
    (normal, _) <- normalized expr ((synthetic, Nothing) :| []) aiming
    pure (ExFormation (BiTau attr normal : bds), aiming{_universe = extended attr normal})
  _ -> throwIO (userError "Can't reduce an expression inside a universe which is not a formation")
  where
    extended :: Attribute -> Expression -> Maybe Expression
    extended attr normal = case ctx._universe of
      Just (ExFormation bds) -> Just (ExFormation (BiTau attr normal : bds))
      _ -> Nothing

opening :: Judgment -> ReduceContext -> IO ReduceContext
opening judgment ctx
  | ctx._opened == Just (ctx._nesting, judgment, ctx._site) = pure ctx{_judgment = judgment}
  | otherwise = do
      ctx._saveEval (EvStarted ctx._nesting judgment ctx._site)
      pure ctx{_judgment = judgment, _nesting = ctx._nesting + 1, _opened = Just (ctx._nesting + 1, judgment, ctx._site)}

settled :: Expression -> Expression -> State -> ReduceContext -> IO (Expression, State)
settled term univ state ctx = do
  (normal, _) <- normalized term ((univ, Nothing) :| []) ctx
  ((morphed, _), state') <- morph' (normal, (univ, Nothing) :| []) univ state ctx
  pure (morphed, state')

held :: (T.Text -> Maybe Expression) -> [Expression] -> Expression -> Bool
held look = held' (parts look) look

held' :: (Expression -> [Expression]) -> (T.Text -> Maybe Expression) -> [Expression] -> Expression -> Bool
held' inside look roots part = goHeld Set.empty roots
  where
    wanted :: [Expression]
    wanted = part : maybe [] (maybeToList . look) (metaName part)
    metaName :: Expression -> Maybe T.Text
    metaName (ExMeta name) = Just name
    metaName _ = Nothing
    goHeld :: Set.Set Int -> [Expression] -> Bool
    goHeld _ [] = False
    goHeld seen (term : rest)
      | term `elem` wanted = True
      | Set.member (hashExpression term) seen = goHeld seen rest
      | otherwise = goHeld (Set.insert (hashExpression term) seen) (inside term ++ rest)
parts :: (T.Text -> Maybe Expression) -> Expression -> [Expression]
parts look (ExMeta name) = maybeToList (look name)
parts _ (ExApplication callee (ArTau _ arg)) = [callee, arg]
parts _ (ExDispatch inner _) = [inner]
parts _ (ExFormation bds) = [body | BiTau attr body <- bds, attr /= AtRho]
parts _ _ = []

lending :: Expression -> ReduceContext -> IO ReduceContext
lending expr ctx = case ctx._acyclic of
  Just Plausible -> do
    look <- resolver ctx._sides
    pure ctx{_lent = ctx._lent ++ [before | before@(ExFormation bds) <- concat (Map.elems ctx._entered), isJust (sited ctx._symbolic bds), before `notElem` ctx._lent, any (held look (unread ctx._symbolic bds)) (peeled expr : taken (peeled expr))]}
  _ -> pure ctx
  where
    taken :: Expression -> [Expression]
    taken (ExDispatch (ExFormation bds) attr) = [peeled body | BiTau attr' body <- bds, attr' == attr]
    taken _ = []
    peeled :: Expression -> Expression
    peeled (ExApplication inner (ArTau AtRho _)) = peeled inner
    peeled term = term

morphing :: Expression -> ReduceContext -> Expression -> State -> IO (Expression, State)
morphing univ ctx expr state = do
  (universe, aiming) <- insideUniverse expr univ =<< lending expr ctx
  normal <- locatedExpression aiming._locator universe
  unparked $ do
    opened <- opening Morphing =<< universed universe aiming
    ((morphed, _), state') <- morph' (normal, (universe, Nothing) :| []) universe state{_copies = []} opened
    recurring morphed state'{_copies = state._copies ++ state'._copies} opened
  where
    recurring :: Expression -> State -> ReduceContext -> IO (Expression, State)
    recurring term@(ExFormation bds) state' opened
      | Just mode <- opened._acyclic
      , boxed bds = do
          hits <- repeats mode term opened
          forM_ (listToMaybe (drop opened._maxLoops hits)) (passing opened term . (mode,))
          pure (term, if null hits then state' else state'{_copies = state'._copies ++ [term]})
    recurring term state' _ = pure (term, state')

carried :: State -> ReduceContext -> (State, ReduceContext)
carried state ctx = (state{_copies = []}, maybe ctx (\mode -> ctx{_entered = foldr (\form -> seenInsert (digest ctx mode form) form) ctx._entered state._copies}) ctx._acyclic)

execBuildTerm :: Expression -> ReduceContext -> BuildTermFunc
execBuildTerm _ ctx "evaluate" = evaluated ctx
execBuildTerm univ ctx "morph" = _morph univ ctx
execBuildTerm _ ctx func = _buildTerm ctx func

evaluated :: ReduceContext -> BuildTermMethod
evaluated ctx [ArgExpression expr, ArgExpression universe] subst = do
  form <- buildExpressionThrows expr subst
  world <- buildExpressionThrows universe subst
  TeExpression . fst <$> ctx._evaluate ctx emptyState form world
evaluated _ _ _ = throwIO (userError "Function evaluate() requires exactly 2 expression arguments")

_morph :: Expression -> ReduceContext -> BuildTermMethod
_morph univ ctx [ArgExpression expr] subst = do
  built <- buildExpressionThrows expr subst
  TeExpression . fst <$> detached built univ emptyState ctx
_morph _ _ _ _ = throwIO (userError "Function morph() requires exactly 1 expression argument")

detached :: Expression -> Expression -> State -> ReduceContext -> IO (Expression, State)
detached expr univ state ctx = unparked $ do
  ((morphed, _), state') <- morph'' (ctx._judgment /= Morphing) (expr, (univ, Nothing) :| []) univ state ctx
  pure (morphed, state')
