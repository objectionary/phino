{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}
{-# OPTIONS_GHC -Wno-name-shadowing #-}
{-# OPTIONS_GHC -Wno-unused-record-wildcards #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module Morph
  ( Answer (Answer, Joined, Fabricated, Raised)
  , Budget (..)
  , Deadline (..)
  , Firing (..)
  , Facts
  , Kept (..)
  , ReduceContext (..)
  , ReduceException (..)
  , EvaluationFunc
  , Memo (..)
  , Coin (..)
  , Kindred
  , ReductionFunc
  , adopted
  , announced
  , kindle
  , kindred
  , minting
  , placed
  , struck
  , Morphed
  , Steps (..)
  , Store
  , Yield (..)
  , Tally (..)
  , admitting
  , argued
  , awaited
  , borrowed
  , borrowing
  , closedSource
  , sourcing
  , suppliedBy
  , withOrigins
  , called
  , carried
  , charged
  , claim
  , coined
  , counted
  , culprit
  , declared
  , declaring
  , deeper
  , effacing
  , emptyState
  , ended
  , enter
  , execBuildTerm
  , fired
  , forced
  , halted
  , inferred
  , insideUniverse
  , isLambda
  , lambda
  , leadsTo
  , lending
  , lodging
  , factual
  , memoized
  , merging
  , answering
  , doubting
  , morph
  , noted
  , followed
  , overseen
  , starting
  , supervised
  , tracking
  , planting
  , remembering
  , morph'
  , morphing
  , normalized
  , resolving
  , resolvingWith
  , onward
  , opening
  , parked
  , parking
  , primed
  , recalled
  , refused
  , remember
  , remembered
  , echoed
  , retained
  , retracing
  , rewriting
  , salvaged
  , settled
  , severing
  , shared
  , shedded
  , silenced
  , spell
  , starved
  , tallied
  , timed
  , unstated
  , universed
  , unparked
  , unveiled
  , vetted
  , voided
  ) where

import AST
import Builder (buildExpressionThrows, nameIn)
import Chains (Chains, chained, copying, dotted, follow, planted, renamed, rounds, started)
import Control.Applicative ((<|>))
import Control.Exception (Exception, catch, evaluate, handle, throwIO, try)
import Control.Monad (foldM, forM, forM_, guard, join, mfilter, unless, void, when, (>=>))
import Control.Monad.Trans.Reader (ReaderT (..))
import qualified Control.Monad.Trans.State.Strict as Strict
import Data.Bifunctor (first, second)
import Data.Either (lefts, rights)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import Data.List (find, partition, sortOn)
import qualified Data.List as List
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe, maybeToList)
import qualified Data.Set as Set
import qualified Data.Text as T
import Deps
  ( BuildTermFunc
  , BuildTermMethod
  , Duration (..)
  , Evaluation (..)
  , Judgment (..)
  , SaveEvalFunc
  , SaveStepFunc
  , State (..)
  , Term (..)
  , dispatched
  , dontSaveEval
  , dontSaveStep
  , sized
  )
import Engine (Engine (..), attached, dispatch, ready)
import Forks (unsearched)
import GHC.Clock (getMonotonicTime)
import qualified Inference as In
import Lambdas
  ( Lambda (..)
  , Lambdas
  , matched
  , readings
  , sited
  , stayed
  , templates
  , terminators
  , thrown
  , unread
  )
import Locator (locatedExpression, withLocatedExpression)
import Matcher (substEmpty, subterms)
import Must (Must (..))
import Printer (printAttribute, printExpression)
import Random (shuffle)
import Rewriter (RewriteContext (RewriteContext), Rewritten, reduce)
import Rule (RuleContext (RuleContext), Step (..))
import Sides
  ( Sides
  , behind
  , late
  , minted
  , opened
  , postponed
  , preview
  , redubbed
  , resolver
  , ripe
  , separate
  , spelled
  , spelledBy
  , told
  )
import Text.Printf (printf)
import Voids
  ( Marks
  , Voids
  , advanced
  , blamed
  , bottomed
  , brands
  , concealed
  , delay
  , delayed
  , disclosed
  , doored
  , doubtful
  , dubbedWith
  , exchanges
  , faceless
  , faded
  , holders
  , imprinted
  , kept
  , legible
  , marked
  , marks
  , namedBottom
  , novel
  , origins
  , overlaid
  , revealed
  , revived
  , seeded
  , shed
  , shedding
  , silent
  , surviving
  , swapped
  , trialVoids
  , unprinted
  , vacated
  , version
  , voids
  , witnessed
  )
import Watch
  ( Budget (..)
  , Deadline (..)
  , Gauge (..)
  , Overrun (..)
  , Watch
  , glanced
  , past
  , relieved
  , swollen
  , watched
  )
import World (World, holds, spells, world)
import Yaml (ExtraArgument (..))

type Morphed = (Expression, NonEmpty Rewritten)

type ReductionFunc = Expression -> ReduceContext -> Expression -> State -> IO (Maybe Bytes, State)

type EvaluationFunc = ReduceContext -> State -> Expression -> Expression -> IO (Expression, State)

emptyState :: State
emptyState = State Nothing Nothing [] Nothing Map.empty

data Steps = Steps
  { _limit :: Int
  , _spent :: Int
  }

data Tally = Tally
  { _ceiling :: Int
  , _count :: IORef Int
  }

data Memo = Memo (IORef (Store (Int, Kept))) (IORef Ledger) (IORef Int) (IORef Int) Kin

data Ledger = Ledger (Map.Map Firing [(Firing, (Maybe Expression, Answer))]) (Map.Map Int Bytes)

data Kin
  = Kin
      (IORef Places)
      (IORef (Map.Map Int [Kindred]))
      (IORef (Map.Map Int Firing))
      (IORef (Map.Map Int Coin))
      [(IORef Imports, Bool)]

data Coin
  = Stamped
  | Datum Bytes
  | Opaqued Expression
  | Postponed Judgment Expression (Maybe Expression) Expression
  | Fed Expression
  | Cycle Judgment Expression Expression Expression
  | Joint Expression (Either Int Bytes) (Int, Int) (Maybe Int) (Maybe Expression)

definition :: Coin -> [Expression]
definition (Opaqued term) = [term]
definition (Postponed _ copy call site) = copy : site : maybeToList call
definition (Fed term) = [term]
definition (Cycle _ origin site call) = [origin, site, call]
definition _ = []

data Places = Places !Spots !(Store Abstraction) !(IntMap.IntMap IntSet.IntSet)

data Spots = Spots (Store Int) (Store ())

data Supply = From Expression | Closed Expression
  deriving stock (Eq, Ord)

type Imports = Map.Map Int (Set.Set Supply)

data Kindred = Kindred Expression Expression Firing Answer Spots

data Renaming
  = Renaming
      (IORef (Map.Map Int Int))
      (IORef (Set.Set Firing))
      (IORef (Store Expression))
      (Int -> IO Bool)

data Answer = Stored Conclusion Imports

data Conclusion
  = Normal Expression Expression (Maybe Expression)
  | Taken Expression
  | Made Expression
  | Raise

pattern Answer :: Expression -> Expression -> Maybe Expression -> Answer
pattern Answer built normal shade <- Stored (Normal built normal shade) _
  where
    Answer built normal shade = Stored (Normal built normal shade) Map.empty

pattern Joined :: Expression -> Answer
pattern Joined normal <- Stored (Taken normal) _
  where
    Joined normal = Stored (Taken normal) Map.empty

pattern Fabricated :: Expression -> Answer
pattern Fabricated normal <- Stored (Made normal) _
  where
    Fabricated normal = Stored (Made normal) Map.empty

pattern Raised :: Answer
pattern Raised <- Stored Raise _
  where
    Raised = Stored Raise Map.empty

{-# COMPLETE Answer, Joined, Fabricated, Raised #-}

ended :: Answer -> Expression
ended (Answer _ normal _) = normal
ended (Joined normal) = normal
ended (Fabricated normal) = normal
ended Raised = ExTermination

phrased :: Answer -> [Expression]
phrased (Answer built normal _) = [built, normal]
phrased (Joined normal) = [normal]
phrased (Fabricated normal) = [normal]
phrased Raised = []

data Yield
  = Finished Expression
  | Unfinished Expression
  deriving (Eq, Show)

data Firing = Firing T.Text [Either Int Bytes] [Expression] (Maybe Expression)
  deriving (Eq, Ord)

data Kept
  = Answered Answer
  | Looped Expression
  | Stalled T.Text Int

type Store answer = Map.Map Int [(Expression, answer)]

type Respelling = Strict.State (Store Expression)

type Seeking = Strict.State (Store ())

data Facts
  = Facts
      (IORef (Store Expression))
      (IORef Lodgings)
      (IORef (Store Expression))
      (IORef (Store Application))
      (Maybe Chains)
      Voids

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
  , _watch :: Watch
  , _memo :: Maybe Memo
  , _nesting :: Int
  , _opened :: Maybe (Int, Judgment, Expression)
  , _depthSensitive :: Bool
  , _shuffle :: Bool
  , _partial :: Bool
  , _acyclic :: Bool
  , _maxLoops :: Int
  , _judgment :: Judgment
  , _parked :: [T.Text]
  , _entered :: [Expression]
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

data ReduceException
  = OutOfSteps Budget
  | Stuck T.Text
  | StuckAt T.Text (NonEmpty Rewritten) State
  | OutOfStepsAt Budget (NonEmpty Rewritten) State
  | Incomplete Attribute Attribute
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
    printf
      "Evaluation did not finish before reaching the limit of memory: --max-memory=%s"
      (sized limit)
  show (OutOfSteps (Seconds limit)) =
    printf
      "Evaluation did not finish before reaching the limit of seconds: --max-seconds=%s"
      limit._given
  show (OutOfStepsAt budget _ _) = show (OutOfSteps budget)
  show (Stuck func) = printf "No entry of --symbolic answers the λ function '%s'" (T.unpack func)
  show (StuckAt func _ _) = show (Stuck func)
  show (Incomplete branch attr) =
    printf
      "The void search for fork attribute %s was incomplete when applying argument %s"
      (printAttribute branch)
      (printAttribute attr)
  show (Diverged func) = printf "The λ function '%s' could not join its two sides" (T.unpack func)
  show (Looping term) = printf "Reduction entered a formation it is already inside: %s" (printExpression term)
  show (LoopingAt term _ _) = show (Looping term)
  show (Undataizable ExTermination _ _) = "dataization reached the terminator ⊥, which signals an error and cannot be dataized"
  show (Undataizable term _ _) =
    printf
      "no dataization rule matched, while dataization expects a normal form: %s"
      (printExpression term)
  show (Unmorphable term) = printf "Morphing expects a normal form, but no morphing rule matches: %s" (printExpression term)
  show (Abnormal Morphing term) =
    printf
      "Morphing expects a normal form, but the term at the locator is not one: %s"
      (printExpression term)
  show (Abnormal _ term) =
    printf
      "Dataization expects a normal form, but the term at the locator is not one: %s"
      (printExpression term)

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
    starve (Just (Memo _ _ _ exhausted _)) = modifyIORef' exhausted (+ 1)

measured :: ReduceContext -> Expression -> IO ()
measured ctx term = do
  forM_ ctx._maxNodes $ \cap ->
    when
      (toInteger (unNodeCount (countNodes term)) > toInteger cap)
      (overflown (EvOversized ctx._nesting cap ctx._judgment ctx._site) (Nodes cap))
  roomed ctx
  where
    overflown :: Evaluation -> Budget -> IO ()
    overflown record budget = do
      ctx._saveEval record
      throwIO (OutOfSteps budget)

roomed :: ReduceContext -> IO ()
roomed ctx = forM_ ctx._maxMemory $ \cap -> do
  glanced ctx._watch Heap
  over <- swollen cap
  when over (halted ctx (Memory cap))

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
clocked ctx = forM_ ctx._deadline $ \due -> do
  glanced ctx._watch Clock
  over <- past due
  when over (halted ctx (Seconds due._seconds))

halted :: ReduceContext -> Budget -> IO a
halted ctx budget = do
  relieved ctx._watch
  mapM_ ctx._saveEval (record budget)
  throwIO (OutOfSteps budget)
  where
    record :: Budget -> Maybe Evaluation
    record (Seconds cap) = Just (EvTimeout ctx._nesting cap ctx._judgment ctx._site)
    record (Memory cap) = Just (EvBlown ctx._nesting cap ctx._judgment ctx._site)
    record _ = Nothing

overseen :: ReduceContext -> IO a -> IO a
overseen ctx = handle (\(Overrun budget) -> halted ctx budget)

awaited :: ReduceContext -> IO a -> IO a
awaited ctx action = roomed ctx >> clocked ctx >> overseen ctx action

supervised :: ReduceContext -> IO a -> IO a
supervised ctx = overseen ctx . watched ctx._watch ctx._deadline ctx._maxMemory

memoized :: Bool -> IO (Maybe Memo)
memoized True =
  Just
    <$> ( Memo
            <$> newIORef Map.empty
            <*> newIORef (Ledger Map.empty Map.empty)
            <*> newIORef 0
            <*> newIORef 0
            <*> ( Kin
                    <$> newIORef (Places (Spots Map.empty Map.empty) Map.empty IntMap.empty)
                    <*> newIORef Map.empty
                    <*> newIORef Map.empty
                    <*> newIORef Map.empty
                    <*> pure []
                )
        )
memoized False = pure Nothing

borrowing :: Maybe Memo -> IO (Maybe Memo)
borrowing Nothing = pure Nothing
borrowing (Just (Memo store ledger answers exhausted (Kin places likes minters coins scopes))) = do
  scope <- newIORef Map.empty
  pure
    ( Just
        (Memo store ledger answers exhausted (Kin places likes minters coins ((scope, False) : scopes)))
    )

borrowed :: ReduceContext -> Answer -> IO ()
borrowed ctx = suppliedBy ctx Nothing

suppliedBy :: ReduceContext -> Maybe Expression -> Answer -> IO ()
suppliedBy ctx form answer@(Stored _ imports) = case ctx._memo of
  Just (Memo _ _ _ _ (Kin _ _ _ _ scopes@(_ : _))) -> do
    look <- resolver ctx._sides
    let origins = supplied form (answered look answer) imports
    imported scopes origins origins
  _ -> pure ()

supplied :: Maybe Expression -> [Int] -> Imports -> Imports
supplied form returned imports =
  Map.unionWith
    Set.union
    imports
    (Map.fromList [(idx, Set.fromList (map From (maybeToList form))) | idx <- returned])

sourcing :: Bool -> ReduceContext -> ReduceContext
sourcing
  True
  ctx@ReduceContext
    { _memo = Just (Memo store ledger answers exhausted (Kin places likes minters coins scopes))
    } =
    ctx
      { _memo =
          Just
            ( Memo
                store
                ledger
                answers
                exhausted
                (Kin places likes minters coins [(scope, True) | (scope, _) <- scopes])
            )
      }
sourcing _ ctx = ctx

produced :: [(IORef Imports, Bool)] -> Maybe Expression -> [Int] -> Imports -> IO ()
produced scopes form returned imports =
  imported
    scopes
    (supplied form (filter (`Map.member` imports) returned) imports)
    (supplied form returned imports)

imported :: [(IORef Imports, Bool)] -> Imports -> Imports -> IO ()
imported scopes open fixed = forM_ scopes $ \(scope, independent) -> do
  let imports = if independent then closed else open
  unless (Map.null imports) (modifyIORef' scope (Map.unionWith Set.union imports))
  where
    closed = Map.map (Set.map fixedSupply) fixed
    fixedSupply (From call) = Closed call
    fixedSupply origin = origin

recalled :: Maybe Memo -> Expression -> Int -> IO (Maybe Kept)
recalled Nothing _ _ = pure Nothing
recalled (Just (Memo store _ answers _ _)) form spent = do
  kept <- readIORef store
  count <- readIORef answers
  let live =
        [ known
        | (term, (stamp, known)) <- Map.findWithDefault [] (hashExpression form) kept
        , term == form
        , current count stamp known
        ]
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
counted (Just (Memo _ _ answers _ _)) = readIORef answers

starved :: Maybe Memo -> IO Int
starved Nothing = pure 0
starved (Just (Memo _ _ _ exhausted _)) = readIORef exhausted

retained :: Maybe Memo -> Expression -> Int -> Kept -> IO ()
retained Nothing _ _ _ = pure ()
retained (Just (Memo store _ _ _ _)) form stamp kept =
  modifyIORef' store (Map.insertWith (++) (hashExpression form) [(form, (stamp, kept))])

remembered :: ReduceContext -> Firing -> IO (Maybe (Maybe Expression, Answer))
remembered ReduceContext{_memo = Nothing} _ = pure Nothing
remembered ctx@ReduceContext{_memo = Just (Memo _ firings _ _ _)} firing = do
  Ledger known spelt <- readIORef firings
  look <- resolver ctx._sides
  let kept = Map.findWithDefault [] (plain spelt firing) known
  pure
    ( lookup firing kept
        <|> listToMaybe
          [ found
          | (first, found@(_, answer)) <- kept
          , not (carries look spelt (respelt spelt [firing, first]) answer)
          ]
    )
  where
    respelt :: Map.Map Int Bytes -> [Firing] -> Set.Set Bytes
    respelt spelt pair =
      Set.fromList
        [ bytes
        | Firing _ operands normals _ <- pair
        , idx <- lefts operands ++ concatMap symbols normals
        , Just bytes <- [Map.lookup idx spelt]
        ]
    carries :: (T.Text -> Maybe Expression) -> Map.Map Int Bytes -> Set.Set Bytes -> Answer -> Bool
    carries look spelt bytes answer = Strict.evalState (sought goExpr (parts answer)) Map.empty
      where
        parts :: Answer -> [Expression]
        parts (Answer built _ _) = [built]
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
          if seen
            then pure False
            else Strict.modify' (Map.insertWith (++) (hashExpression term) [(term, ())]) >> inside term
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

remember :: Maybe Memo -> Firing -> Maybe Expression -> Answer -> IO ()
remember Nothing _ _ _ = pure ()
remember memo@(Just (Memo _ _ answers _ _)) firing form answer = claim memo firing form answer >> modifyIORef' answers (+ 1)

claim :: Maybe Memo -> Firing -> Maybe Expression -> Answer -> IO ()
claim (Just (Memo _ firings _ _ _)) firing form answer =
  modifyIORef'
    firings
    ( \(Ledger known spelt) -> Ledger (Map.insertWith (++) (plain spelt firing) [(firing, (form, answer))] known) spelt
    )
claim Nothing _ _ _ = pure ()

spell :: Maybe Memo -> [(Int, Bytes)] -> IO ()
spell (Just (Memo _ firings _ _ _)) minted' =
  modifyIORef'
    firings
    (\(Ledger known spelt) -> Ledger known (Map.union (Map.fromList minted') spelt))
spell Nothing _ = pure ()

respell :: Maybe Memo -> Int -> Int -> IO ()
respell (Just (Memo _ firings _ _ _)) old new =
  modifyIORef'
    firings
    ( \ledger@(Ledger known spelt) -> maybe ledger (\bytes -> Ledger known (Map.insert new bytes spelt)) (Map.lookup old spelt)
    )
respell Nothing _ _ = pure ()

plain :: Map.Map Int Bytes -> Firing -> Firing
plain spelt firing@(Firing func operands normals bindings)
  | Map.null spelt = firing
  | otherwise =
      Firing func (map datum operands) (Strict.evalState (mapM goExpr normals) Map.empty) bindings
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
    kept term
      | mute term = pure term
      | otherwise =
          Strict.gets (lookup term . Map.findWithDefault [] (hashExpression term))
            >>= maybe
              ( walked term >>= \made -> made <$ Strict.modify' (Map.insertWith (++) (hashExpression term) [(term, made)])
              )
              pure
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
placed (Just (Memo _ _ _ _ (Kin places _ _ _ _))) term idx
  | xiFree term && not (bare term) && not (unowned term) =
      modifyIORef' places (\spots -> List.foldl' spot spots (List.nub [term, stayed term]))
  where
    spot :: Places -> Expression -> Places
    spot held@(Places spots@(Spots known torn) cache parents) spelling = case spotted spots spelling of
      Nothing ->
        forget
          (hashExpression spelling)
          ( Places
              (Spots (Map.insertWith (++) (hashExpression spelling) [(spelling, idx)] known) torn)
              cache
              parents
          )
      Just old
        | old /= idx && not (contested spots spelling) ->
            Places
              (Spots known (Map.insertWith (++) (hashExpression spelling) [(spelling, ())] torn))
              cache
              parents
        | otherwise -> held
    forget :: Int -> Places -> Places
    forget digest held@(Places spots cache parents)
      | Map.notMember digest cache = held
      | otherwise =
          IntSet.foldl'
            (flip forget)
            (Places spots (Map.delete digest cache) (IntMap.delete digest parents))
            (IntMap.findWithDefault IntSet.empty digest parents)
    bare :: Expression -> Bool
    bare (ExFormation [BiLambda (FnSymbol _)]) = True
    bare _ = False
    unowned :: Expression -> Bool
    unowned (ExFormation bds) = BiVoid AtRho `elem` bds
    unowned _ = False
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
          made@(made', posed) <-
            maybe
              (nested term)
              (\idx -> pure (ExFormation [BiLambda (FnSymbol idx)], Map.singleton idx term))
              (spotted spots term)
          _ <- evaluate made'
          _ <- evaluate posed
          children <- case term of
            ExMeta name | isName name -> pure <$> opened store term
            _ -> pure (subterms term)
          made <$ modifyIORef' places (keep made children)
      where
        keep :: Abstraction -> [Expression] -> Places -> Places
        keep made children (Places current cache parents) =
          Places current (Map.insertWith (++) digest [(term, made)] cache) (List.foldl' link parents children)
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
              if side' == side then pure (term, posed) else (,posed) <$> redubbed store term side'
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

independent :: Lambdas -> Firing -> [Expression]
independent table (Firing func _ normals _) =
  [ normal
  | entry <- maybeToList (matched table func)
  , (source, normal) <- zip (map snd (entry._morphed ++ entry._undressed)) normals
  , closedSource False source
  ]

closedSource :: Bool -> Expression -> Bool
closedSource scope ExXi = scope
closedSource _ ExRoot = True
closedSource _ ExTermination = True
closedSource _ (ExBytes bytes) = literal bytes
closedSource _ (ExFormation bds) = all closedBinding bds
closedSource scope (ExApplication expr (ArTau attr arg)) = plainAttr attr && closedSource scope expr && closedSource scope arg
closedSource scope (ExDispatch expr attr) = plainAttr attr && closedSource scope expr
closedSource _ _ = False

closedBinding :: Binding -> Bool
closedBinding (BiDelta bytes) = literal bytes
closedBinding (BiLambda (Function _)) = True
closedBinding (BiLambda (FnSymbol _)) = True
closedBinding (BiTau attr term) = plainAttr attr && closedSource True term
closedBinding (BiVoid attr) = plainAttr attr
closedBinding _ = False

literal :: Bytes -> Bool
literal (BtMeta _) = False
literal (BtAny _) = False
literal _ = True

plainAttr :: Attribute -> Bool
plainAttr (AtMeta _) = False
plainAttr (AtAny _) = False
plainAttr _ = True

withOrigins :: ReduceContext -> Expression -> Answer -> IO Answer
withOrigins ctx@ReduceContext{_memo = Just (Memo _ _ _ _ (Kin _ _ _ _ ((scope, _) : outer)))} form answer@(Stored conclusion _) = do
  imports <- readIORef scope
  look <- resolver ctx._sides
  produced outer (Just form) (answered look answer) imports
  pure (Stored conclusion imports)
withOrigins _ _ answer = pure answer

kindle :: Sides -> Maybe Memo -> Maybe Expression -> Expression -> Firing -> Answer -> IO ()
kindle store (Just (Memo _ _ _ _ (Kin places likes _ _ scopes))) early form firing (Stored conclusion origins) = do
  (spots, key, posed) <- abstracted store places form
  imports <- maybe (pure origins) (readIORef . fst) (listToMaybe scopes)
  unless
    (any (contested spots . snd) posed)
    ( modifyIORef'
        likes
        ( \known ->
            List.foldl'
              ( \held key' ->
                  Map.insertWith
                    (++)
                    (hashShape key')
                    [Kindred key' form firing (Stored conclusion imports) spots]
                    held
              )
              known
              (List.nub (key : maybeToList early))
        )
    )
kindle _ _ _ _ _ _ = pure ()

minting :: ReduceContext -> Firing -> Answer -> IO ()
minting ctx@ReduceContext{_memo = Just (Memo _ _ _ _ (Kin _ _ minters _ _))} firing@(Firing _ operands normals bindings) answer = do
  look <- resolver ctx._sides
  modifyIORef'
    minters
    ( \known ->
        List.foldl'
          (\held idx -> Map.insertWith (\_ old -> old) idx firing held)
          known
          [idx | idx <- answered look answer, IntSet.notMember idx inputs, not (holds ctx._world idx)]
    )
  where
    inputs :: IntSet.IntSet
    inputs = IntSet.fromList (lefts operands ++ concatMap symbols normals ++ foldMap symbols bindings)
minting _ _ _ = pure ()

struck :: Maybe Memo -> [(Int, Coin)] -> IO ()
struck (Just (Memo _ _ _ _ (Kin _ _ _ coins _))) fresh = modifyIORef' coins (Map.union (Map.fromList fresh))
struck Nothing _ = pure ()

answered :: (T.Text -> Maybe Expression) -> Answer -> [Int]
answered look = List.nub . concatMap (symbols' look) . phrased

kindred ::
  ReduceContext ->
  Expression ->
  IO (Either (Maybe Expression) (Kindred, Map.Map Int Int, Store Expression))
kindred ctx@ReduceContext{_memo = Just (Memo _ ledger _ _ (Kin places likes producers stamps _))} form = do
  known <- readIORef likes
  (spots, key, posed) <- abstracted ctx._sides places form
  look <- resolver ctx._sides
  minters <- readIORef producers
  book@(Ledger _ spelt) <- readIORef ledger
  source <- sources look minters book <$> readIORef stamps
  let clean = not (any (contested spots . snd) posed)
      found =
        listToMaybe
          [ (kin, pairing, swaps)
          | clean
          , kin@(Kindred before first firing answer@(Stored _ imports) kept) <-
              Map.findWithDefault [] (hashShape key) known
          , Just abstract <- [bijection' look before key]
          , Just swaps <- [placewise look (\left right -> place kept left || place spots right) first form]
          , not (staticCollision look firing swaps)
          , Just pairing <- [widened ctx._symbolic look kin swaps abstract]
          , let changed = [(idx, other) | (idx, other) <- Map.toList pairing, idx /= other]
          , not (spells look ctx._world [first, form] (map fst changed))
          , let added =
                  Map.filterWithKey
                    (\idx other -> not (holds ctx._world idx) && not (same spelt idx other))
                    (Map.difference pairing abstract)
          , let used = reached source pairing (touched look firing (Just answer))
          , Map.null (Map.restrictKeys added used)
          , let protected = Set.intersection (Map.keysSet imports) (Set.fromList (symbols' look first))
          , all (\(idx, _) -> Set.notMember idx protected || Set.notMember idx used) changed
          , let closed = [idx | (idx, calls) <- Map.toList (Map.restrictKeys imports used), any closedSupply calls]
          , let fixed = reached source pairing closed
          , all (\(idx, _) -> Set.notMember idx fixed) changed
          , let literal =
                  Set.fromList
                    ( concatMap
                        dataOperands
                        (firing : Map.elems (Map.restrictKeys minters (Set.difference used (Map.keysSet pairing))))
                    )
          , Set.null
              ( Set.intersection
                  literal
                  ( Set.fromList
                      [ bytes
                      | (idx, other) <- Map.toList pairing
                      , Just bytes <- [Map.lookup idx spelt]
                      , Map.lookup other spelt /= Just bytes
                      ]
                  )
              )
          ]
  awaited ctx (evaluate (isJust found `seq` maybe (Left (key <$ guard clean)) Right found))
  where
    closedSupply :: Supply -> Bool
    closedSupply (Closed _) = True
    closedSupply _ = False
    staticCollision :: (T.Text -> Maybe Expression) -> Firing -> Store Expression -> Bool
    staticCollision look firing swaps =
      any
        (held' (kinChildren look) look (independent ctx._symbolic firing))
        [left | (left, right) <- concat (Map.elems swaps), left /= right, not (bare left)]
      where
        bare :: Expression -> Bool
        bare (ExMeta name) = maybe False bareSymbol (look name)
        bare term = bareSymbol term
        bareSymbol :: Expression -> Bool
        bareSymbol (ExFormation [BiLambda (FnSymbol _)]) = True
        bareSymbol _ = False
    dataOperands :: Firing -> [Bytes]
    dataOperands (Firing _ operands _ _) = rights operands
    same :: Map.Map Int Bytes -> Int -> Int -> Bool
    same spelt idx other = idx == other || any (`elem` Map.lookup other spelt) (Map.lookup idx spelt)
    place :: Spots -> Expression -> Bool
    place _ (ExFormation [BiLambda (FnSymbol _)]) = True
    place spots term = isJust (spotted spots term)
kindred _ _ = pure (Left Nothing)

sources ::
  (T.Text -> Maybe Expression) -> Map.Map Int Firing -> Ledger -> Map.Map Int Coin -> Int -> [Int]
sources look minters (Ledger answers spelt) coins idx = foldMap joint (Map.lookup idx coins) ++ foldMap inner (Map.lookup idx minters)
  where
    joint :: Coin -> [Int]
    joint (Joint condition weight (left, right) bottom raised) =
      left
        : right
        : maybeToList bottom
        ++ lefts [weight]
        ++ concatMap (symbols' look) (condition : maybeToList raised)
    joint coin = concatMap (symbols' look) (definition coin)
    inner :: Firing -> [Int]
    inner firing = touched look firing (snd <$> lookup firing (Map.findWithDefault [] (plain spelt firing) answers))

touched :: (T.Text -> Maybe Expression) -> Firing -> Maybe Answer -> [Int]
touched look (Firing _ operands normals bindings) answer =
  lefts operands
    ++ concatMap (symbols' look) (normals ++ maybeToList bindings)
    ++ foldMap (answered look) answer

reached :: (Int -> [Int]) -> Map.Map Int Int -> [Int] -> Set.Set Int
reached source pairing = List.foldl' go Set.empty
  where
    go :: Set.Set Int -> Int -> Set.Set Int
    go seen idx
      | Set.member idx seen = seen
      | Map.member idx pairing = Set.insert idx seen
      | otherwise = List.foldl' go (Set.insert idx seen) (source idx)

kinChildren :: (T.Text -> Maybe Expression) -> Expression -> [Expression]
kinChildren look (ExMeta name) = maybeToList (look name)
kinChildren _ term = subterms term

widened ::
  Lambdas ->
  (T.Text -> Maybe Expression) ->
  Kindred ->
  Store Expression ->
  Map.Map Int Int ->
  Maybe (Map.Map Int Int)
widened lambdas look kin swaps pairing =
  List.foldl'
    joined
    (Just pairing)
    [ pair
    | pair@(left, _) <- concat (Map.elems swaps)
    , held' (kinChildren look) look (learned lambdas look kin) left
    ]
  where
    joined :: Maybe (Map.Map Int Int) -> (Expression, Expression) -> Maybe (Map.Map Int Int)
    joined known (left, right) = known >>= \sofar -> united sofar =<< bijection' look left right

united :: Map.Map Int Int -> Map.Map Int Int -> Maybe (Map.Map Int Int)
united one two =
  whole
    <$ guard
      ( and (Map.elems (Map.intersectionWith (==) one two))
          && Set.size (Set.fromList (Map.elems whole)) == Map.size whole
      )
  where
    whole :: Map.Map Int Int
    whole = Map.union one two

learned :: Lambdas -> (T.Text -> Maybe Expression) -> Kindred -> [Expression]
learned lambdas look (Kindred before first (Firing func operands _ _) _ _) = maybe [first] (concatMap known . readings operands) (matched lambdas func)
  where
    known :: (Expression, Maybe Int) -> [Expression]
    known (ExDispatch ExXi attr, Just idx) | Just body <- bound attr before, symbolic body == Just idx, Just _ <- closed attr = []
    known (path, _)
      | xiFree path = []
      | otherwise = [fromMaybe first (closed =<< headed path)]
    headed :: Expression -> Maybe Attribute
    headed (ExDispatch ExXi attr) = Just attr
    headed (ExDispatch inner _) = headed inner
    headed _ = Nothing
    closed :: Attribute -> Maybe Expression
    closed attr = mfilter (\body -> xiFree body && not (unowned body)) (bound attr first)
    bound :: Attribute -> Expression -> Maybe Expression
    bound attr (ExFormation bds) = listToMaybe [body | BiTau attr' body <- bds, attr' == attr]
    bound attr (ExMeta name) = look name >>= bound attr
    bound _ _ = Nothing
    symbolic :: Expression -> Maybe Int
    symbolic (ExFormation [BiLambda (FnSymbol idx)]) = Just idx
    symbolic (ExMeta name) = look name >>= symbolic
    symbolic _ = Nothing
    unowned :: Expression -> Bool
    unowned (ExFormation bds) = BiVoid AtRho `elem` bds
    unowned (ExApplication inner _) = unowned inner
    unowned (ExMeta name) = maybe True unowned (look name)
    unowned _ = False

followed :: ReduceContext -> Expression -> Kindred -> Expression -> IO ()
followed ctx form (Kindred _ _ _ answer _) after = do
  look <- resolver ctx._sides
  tracking ctx (\chains -> renamed look chains form (ended answer) after)

adopted :: ReduceContext -> (Kindred, Map.Map Int Int, Store Expression) -> Expression -> IO Answer
adopted ctx@ReduceContext{_memo = Just memo} (Kindred key form firing answer _, pairing, swaps) target = do
  table <- newIORef pairing
  visiting <- newIORef Set.empty
  renamed <- newIORef swaps
  stable <- unchanged ctx memo table swaps
  look <- resolver ctx._sides
  adopt
    ctx
    (Renaming table visiting renamed stable)
    firing
    (symbols' look key)
    (Just form)
    answer
    (Just target)
adopted _ _ _ = throwIO (userError "A renamed answer needs the memo of --acyclic")

unchanged ::
  ReduceContext -> Memo -> IORef (Map.Map Int Int) -> Store Expression -> IO (Int -> IO Bool)
unchanged ctx (Memo _ ledger _ _ (Kin _ _ producers coins _)) table swaps = do
  Ledger _ spelt <- readIORef ledger
  minters <- readIORef producers
  stamps <- readIORef coins
  checked <- newIORef IntSet.empty
  terms <- newIORef Map.empty
  checkedTerms <- newIORef Map.empty
  look <- resolver ctx._sides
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
              (Nothing, stamp) -> every (once checkedTerms fixed) (foldMap definition stamp)
              (Just (Firing _ operands [] bindings), Just Stamped) -> do
                fixed <- maybe (pure True) (once terms static) bindings
                if fixed then every datum (lefts operands) else pure False
              (_, Just (Joint condition _ (left, right) Nothing Nothing)) -> every go (left : right : symbols condition)
              _ -> pure False
            when same (modifyIORef' table (Map.insert idx idx))
            pure same
      fixed :: Expression -> IO Bool
      fixed term
        | Just other <- lookup term (Map.findWithDefault [] (hashExpression term) swaps) =
            pure (term == other)
        | ExMeta name <- term, Just body <- look name = once checkedTerms fixed body
        | otherwise = do
            clocked ctx
            same <- every go [idx | ExFormation bds <- [term], BiLambda (FnSymbol idx) <- bds]
            if same then every (once checkedTerms fixed) (subterms term) else pure False
      datum :: Int -> IO Bool
      datum idx = do
        known <- readIORef table
        case (Map.lookup idx spelt, Map.lookup idx known) of
          (Just bytes, Just other) -> pure (Map.lookup other spelt == Just bytes)
          _ -> go idx
      static :: Expression -> IO Bool
      static term
        | Just other <- lookup term (Map.findWithDefault [] (hashExpression term) swaps) =
            pure (term == other)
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

adopt ::
  ReduceContext ->
  Renaming ->
  Firing ->
  [Int] ->
  Maybe Expression ->
  Answer ->
  Maybe Expression ->
  IO Answer
adopt ctx renaming@(Renaming table visiting renamed _) firing inputs form answer@(Stored _ imports) target = do
  clocked ctx
  modifyIORef' visiting (Set.insert firing)
  firing'@(Firing _ operands _ _) <- refired ctx renaming firing
  existing <- remembered ctx firing'
  look <- resolver ctx._sides
  case existing >>= \(first', answer') -> (first',answer',) <$> bijection' look (ended answer) (ended answer') of
    Just (first', answer', pairing) -> do
      modifyIORef' table (`Map.union` pairing)
      forM_ target $ \form' -> do
        doubting ctx{_nesting = ctx._nesting + 1} [form'] answer'
        maybe
          (claim ctx._memo firing' target answer')
          (\call -> ctx._saveEval (EvRecalled (ctx._nesting + 1) call (ended answer')))
          first'
        stamp <- counted ctx._memo
        retained ctx._memo form' stamp (Answered answer')
        ctx._saveEval (EvMemoized (ctx._nesting + 1) form' (ended answer'))
      suppliedBy ctx (target <|> first') answer'
      pure answer'
    Nothing -> do
      minters <- held ctx._memo
      known <- readIORef table
      let shown = answered look answer
          own = [idx | idx <- shown, Map.lookup idx minters == Just firing, Map.notMember idx known]
      stamps <- coins ctx._memo
      pairs <- forM own $ \idx -> do
        fresh <- coined ctx
        modifyIORef' table (Map.insert idx fresh)
        respell ctx._memo idx fresh
        pure (idx, fresh)
      forM_ pairs $ \(idx, fresh) ->
        forM_ (Map.lookup idx stamps) (recoined ctx renaming operands fresh)
      Stored conclusion _ <- reanswered answer
      table' <- readIORef table
      terms <- readIORef renamed
      let after call = fromMaybe call (lookup call (Map.findWithDefault [] (hashExpression call) terms))
          translated (From call) = From (after call)
          translated (Closed call) = Closed (after call)
          origins =
            Map.mapKeysWith
              Set.union
              (\idx -> Map.findWithDefault idx idx table')
              (Map.map (Set.map translated) imports)
          answer' = Stored conclusion origins
      remember ctx._memo firing' target answer'
      case ctx._memo of
        Just (Memo _ _ _ _ (Kin _ _ _ _ scopes)) -> produced scopes target (answered look answer') origins
        Nothing -> pure ()
      minted' ctx._memo firing' (map snd pairs)
      stamp <- counted ctx._memo
      forM_ target (\call -> retained ctx._memo call stamp (Answered answer'))
      inherited ctx form target answer answer'
      announcing ctx{_nesting = ctx._nesting + 1} (phrased answer')
      ctx._saveEval
        ( EvRenamed
            (ctx._nesting + 1)
            target
            (ended answer')
            form
            [(idx, idx') | idx <- List.nub (inputs ++ shown), Just idx' <- [Map.lookup idx table'], idx' /= idx]
        )
      pure answer'
  where
    reanswered :: Answer -> IO Answer
    reanswered (Answer built normal shade) =
      Answer
        <$> renamedTerm ctx renaming built
        <*> renamedTerm ctx renaming normal
        <*> traverse renamedShade shade
    reanswered (Joined normal) = Joined <$> renamedTerm ctx renaming normal
    reanswered (Fabricated normal) = Fabricated <$> renamedTerm ctx renaming normal
    reanswered Raised = pure Raised
    renamedShade :: Expression -> IO Expression
    renamedShade source = do
      result <- renamedTerm ctx renaming source
      forM_ ctx._facts $ \(Facts _ _ _ _ _ empties) -> do
        table <- origins empties
        modifyIORef' table (advanced result)
      pure result
    held :: Maybe Memo -> IO (Map.Map Int Firing)
    held (Just (Memo _ _ _ _ (Kin _ _ minters _ _))) = readIORef minters
    held Nothing = pure Map.empty
    minted' :: Maybe Memo -> Firing -> [Int] -> IO ()
    minted' (Just (Memo _ _ _ _ (Kin _ _ minters _ _))) firing' fresh =
      modifyIORef' minters (\known -> List.foldl' (\kept idx -> Map.insert idx firing' kept) known fresh)
    minted' Nothing _ _ = pure ()

coins :: Maybe Memo -> IO (Map.Map Int Coin)
coins (Just (Memo _ _ _ _ (Kin _ _ _ stamps _))) = readIORef stamps
coins Nothing = pure Map.empty

recoined :: ReduceContext -> Renaming -> [Either Int Bytes] -> Int -> Coin -> IO ()
recoined ctx renaming@(Renaming table _ _ _) operands fresh = replay
  where
    replay :: Coin -> IO ()
    replay Stamped = do
      ctx._saveEval (EvMinted (ctx._nesting + 1) fresh operands)
      struck ctx._memo [(fresh, Stamped)]
    replay coin@(Datum bytes) = do
      ctx._saveEval (EvSymbolized (ctx._nesting + 1) fresh bytes)
      struck ctx._memo [(fresh, coin)]
    replay (Opaqued term) = do
      term' <- renamedTerm ctx renaming term
      announcing ctx{_nesting = ctx._nesting + 1} [term']
      ctx._saveEval (EvOpaqued (ctx._nesting + 1) fresh term')
      struck ctx._memo [(fresh, Opaqued term')]
    replay (Postponed judgment copy call site) = do
      copy' <- renamedTerm ctx renaming copy
      call' <- traverse (renamedTerm ctx renaming) call
      site' <- renamedTerm ctx renaming site
      announcing ctx{_nesting = ctx._nesting + 1} (copy' : site' : maybeToList call')
      ctx._saveEval (EvDeferred (ctx._nesting + 1) fresh judgment copy' call' site')
      struck ctx._memo [(fresh, Postponed judgment copy' call' site')]
    replay (Fed term) = do
      term' <- renamedTerm ctx renaming term
      announcing ctx{_nesting = ctx._nesting + 1} [term']
      ctx._saveEval (EvFed (ctx._nesting + 1) fresh term')
      struck ctx._memo [(fresh, Fed term')]
    replay (Cycle judgment origin site call) = do
      origin' <- renamedTerm ctx renaming origin
      site' <- renamedTerm ctx renaming site
      call' <- renamedTerm ctx renaming call
      announcing ctx{_nesting = ctx._nesting + 1} [origin', site', call']
      ctx._saveEval (EvLooped (ctx._nesting + 1) judgment origin' site' (Just (fresh, call')))
      struck ctx._memo [(fresh, Cycle judgment origin' site' call')]
    replay (Joint condition weight (left, right) bottom raised) = do
      forM_ bottom $ \idx -> do
        known <- readIORef table
        when (Map.notMember idx known) (coined ctx >>= modifyIORef' table . Map.insert idx)
      condition' <- reconditioned condition
      weight' <- (\known -> first (\idx -> Map.findWithDefault idx idx known) weight) <$> readIORef table
      pair <- (,) <$> renamedSymbol ctx renaming left <*> renamedSymbol ctx renaming right
      bottom' <- traverse (renamedSymbol ctx renaming) bottom
      raised' <- traverse (renamedTerm ctx renaming) (mfilter (not . unfilled) raised)
      announcing ctx{_nesting = ctx._nesting + 1} (maybeToList raised')
      ctx._saveEval (EvJoined (ctx._nesting + 1) (Right condition') weight' fresh pair bottom' raised')
      struck ctx._memo [(fresh, Joint condition' weight' pair bottom' raised')]
    reconditioned :: Expression -> IO Expression
    reconditioned (ExFormation [BiLambda (FnSymbol idx)]) = (\idx' -> ExFormation [BiLambda (FnSymbol idx')]) <$> renamedSymbol ctx renaming idx
    reconditioned term = pure term

refired :: ReduceContext -> Renaming -> Firing -> IO Firing
refired ctx renaming (Firing func operands normals bindings) =
  Firing func
    <$> mapM operand operands
    <*> mapM (renamedTerm ctx renaming) normals
    <*> traverse (renamedTerm ctx renaming) bindings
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
          if side == expr then pure expr else redubbed ctx._sides expr =<< goExpr side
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

announced :: ReduceContext -> Expression -> Expression -> IO ()
announced ctx name side
  | name == side = pure ()
  | otherwise = do
      shadow <- case ctx._facts of
        Just (Facts _ _ _ _ _ empties)
          | not (bottomless side) ->
              revived empties (nameIn ctx._universe) side >>= maybe (pure side) (legible empties)
        _ -> pure side
      fresh <- told faded ctx._sides name shadow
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
        Just (Memo _ _ _ _ (Kin _ _ minters _ _)) -> Map.lookup idx <$> readIORef minters
        Nothing -> pure Nothing
      seen <- readIORef visiting
      case minter of
        Just firing | Set.notMember firing seen -> do
          kept <- remembered ctx firing
          forM_ kept (inner firing)
          maybe fresh pure . Map.lookup idx =<< readIORef table
        Just _ -> fresh
        Nothing -> do
          stamp <- Map.lookup idx <$> coins ctx._memo
          case stamp of
            Just coin -> do
              made <- fresh
              made <$ recoined ctx renaming [] made coin
            Nothing -> idx <$ modifyIORef' table (Map.insert idx idx)
    inner :: Firing -> (Maybe Expression, Answer) -> IO Answer
    inner firing@(Firing func operands normals bindings) (form, answer) = do
      shut <- newIORef True
      look <- resolver ctx._sides
      adopt
        ctx{_nesting = ctx._nesting + 1, _saveEval = framed shut func}
        renaming
        firing
        ( maybe
            (lefts operands ++ concatMap (symbols' look) normals ++ foldMap (symbols' look) bindings)
            (symbols' look)
            form
        )
        form
        answer
        Nothing
    framed :: IORef Bool -> T.Text -> SaveEvalFunc
    framed shut func record = do
      closed <- atomicModifyIORef' shut (False,)
      when
        closed
        ( charged ctx{_nesting = ctx._nesting + 1}
            >> ctx._saveEval (EvFiring (ctx._nesting + 1) func ctx._judgment ctx._site)
        )
      ctx._saveEval record
    fresh :: IO Int
    fresh = do
      made <- coined ctx
      respell ctx._memo idx made
      made <$ modifyIORef' table (Map.insert idx made)

parking :: ReduceContext -> NonEmpty Rewritten -> State -> IO a -> IO a
parking ctx seq state action = overseen ctx action `catch` rethrow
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

admitting :: Expression -> ReduceContext -> IO (Either Expression ReduceContext)
admitting term ctx = maybe (pure (Right ctx)) (`admitted` ctx) (entrance ctx._judgment term)

enter :: Expression -> ReduceContext -> IO ReduceContext
enter form ctx = admitted form ctx >>= either (refused form ctx) pure

refused :: Expression -> ReduceContext -> Expression -> IO a
refused form ctx before = do
  ctx._saveEval (EvLooped ctx._nesting ctx._judgment before ctx._site Nothing)
  throwIO (Looping form)

severing :: Expression -> Expression -> State -> ReduceContext -> IO (Expression, ReduceContext)
severing term univ state ctx = case entrance ctx._judgment term of
  Just form -> either (,ctx) (term,) <$> sever (over term) form univ state ctx
  Nothing -> pure (term, ctx)
  where
    over :: Expression -> Maybe Attribute
    over (ExDispatch _ attr) = Just attr
    over _ = Nothing

sever ::
  Maybe Attribute ->
  Expression ->
  Expression ->
  State ->
  ReduceContext ->
  IO (Either Expression ReduceContext)
sever taken form univ state ctx = admitted form ctx >>= either cut (pure . Right)
  where
    cut :: Expression -> IO (Either Expression ReduceContext)
    cut loop = case form of
      ExFormation bds -> Left <$> severed taken univ ctx state form bds loop
      _ -> refused form ctx loop

severed ::
  Maybe Attribute ->
  Expression ->
  ReduceContext ->
  State ->
  Expression ->
  [Binding] ->
  Expression ->
  IO Expression
severed taken univ ctx state form bds before = do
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
  struck ctx._memo [(fresh, Cycle ctx._judgment before ctx._site reckoned)]
  ctx._saveEval (EvLooped ctx._nesting ctx._judgment before ctx._site (Just (fresh, reckoned)))
  pure (ExFormation [BiLambda (FnSymbol fresh)])
  where
    spelled :: Maybe Attribute -> Expression -> IO Expression
    spelled (Just attr) found = pure (ExDispatch found attr)
    spelled Nothing found
      | ctx._reckoning = pure found
      | otherwise = argued univ ctx{_reckoning = True} state form form bds found

passing :: ReduceContext -> Expression -> Expression -> IO ()
passing ctx form before = do
  call <- tracing ctx form >>= maybe pending (pure . Just)
  ctx._saveEval (EvPassed ctx._nesting ctx._judgment before ctx._site form call)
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
application (Just (Facts _ _ _ calls _ _)) form =
  lookup form . Map.findWithDefault [] (hashExpression form) <$> readIORef calls

registered :: Maybe Facts -> Expression -> Application -> IO ()
registered facts form call = forM_ facts $ \(Facts _ _ _ calls _ _) ->
  modifyIORef'
    calls
    ( Map.insertWith
        (\new old -> new ++ filter ((/= form) . fst) old)
        (hashExpression form)
        [(form, call)]
    )

nested :: Expression -> Bool
nested (ExApplication target _) = nested target
nested target = not (null (fst (dispatched target)))

recited :: ReduceContext -> [(Expression, Expression)] -> IO ()
recited ctx = mapM_ (\(term, source) -> ctx._saveEval (EvRecalled ctx._nesting term source))

factual :: Bool -> IO Facts
factual acyclic = do
  chains <- if acyclic then Just <$> chained else pure Nothing
  blank chains =<< voids

blank :: Maybe Chains -> Voids -> IO Facts
blank chains empties =
  (\facts lodgings places calls -> Facts facts lodgings places calls chains empties)
    <$> newIORef Map.empty
    <*> newIORef (Lodgings Map.empty Map.empty)
    <*> newIORef Map.empty
    <*> newIORef Map.empty

unstated :: ReduceContext -> IO ReduceContext
unstated ctx =
  (\facts -> ctx{_facts = facts})
    <$> traverse (\(Facts _ _ _ _ chains empties) -> blank chains empties) ctx._facts

silenced :: SaveEvalFunc -> ReduceContext -> ReduceContext
silenced record ctx =
  ctx
    { _saveEval = record
    , _facts =
        ( \(Facts facts lodgings places calls chains empties) -> Facts facts lodgings places calls chains (silent empties)
        )
          <$> ctx._facts
    }

noted :: ReduceContext -> Expression -> Expression -> IO ()
noted ctx object source = forM_ ctx._facts $ \(Facts facts lodgings _ _ _ _) -> do
  known <-
    (Just source ==) . lookup object . Map.findWithDefault [] (hashExpression object)
      <$> readIORef facts
  unless known $ do
    modifyIORef' facts (Map.insertWith (++) (hashExpression object) [(object, source)])
    modifyIORef' lodgings (\index -> fst (lodged Nothing index object))
    ctx._saveEval (EvRemembered ctx._nesting object source)
  where
    lodged :: Maybe (Expression, Attribute) -> Lodgings -> Expression -> (Lodgings, Expression)
    lodged edge index@(Lodgings nodes shapes) term@(ExFormation bds) = case [node | (node, _) <- Map.findWithDefault [] (hashExpression term) nodes, node == term] of
      node : _ ->
        ( maybe
            index
            (\parent -> Lodgings (Map.adjust (map (adopted node parent)) (hashExpression node) nodes) shapes)
            edge
        , node
        )
      [] -> case List.foldl'
        (lodging term)
        (index, [])
        [(attr, body) | BiTau attr body@(ExFormation _) <- bds, attr /= AtRho] of
        (Lodgings inner shapes', kids) ->
          ( Lodgings
              (Map.insertWith (++) (hashExpression term) [(term, Lodging (maybeToList edge) (reverse kids))] inner)
              (Map.insertWith (++) (shaped bds) [term] shapes')
          , term
          )
    lodged _ index term = (index, term)
    lodging ::
      Expression ->
      (Lodgings, [(Attribute, Expression)]) ->
      (Attribute, Expression) ->
      (Lodgings, [(Attribute, Expression)])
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
remembering (Just (Facts facts _ _ _ _ _)) term = isJust . lookup term . Map.findWithDefault [] (hashExpression term) <$> readIORef facts

rooted :: Expression -> Maybe Expression
rooted term = term <$ guard (grounded term)

grounded :: Expression -> Bool
grounded ExRoot = True
grounded (ExDispatch inner _) = grounded inner
grounded (ExApplication inner _) = grounded inner
grounded _ = False

calling :: Maybe Expression -> Maybe Facts -> Expression -> IO (Maybe Expression)
calling _ Nothing _ = pure Nothing
calling universe (Just (Facts facts _ _ _ _ _)) form = do
  known <- readIORef facts
  pure (followed known [] form)
  where
    followed :: Store Expression -> [Expression] -> Expression -> Maybe Expression
    followed known seen term
      | term `elem` seen = Nothing
      | otherwise = case [source | (object, source) <- Map.findWithDefault [] (hashExpression term) known, object == term] of
          source : rest | all (== source) rest -> spelled known (term : seen) source
          _ -> Nothing
    spelled :: Store Expression -> [Expression] -> Expression -> Maybe Expression
    spelled known seen (ExApplication inner arg) = (`ExApplication` arg) <$> headed known seen inner
    spelled known seen (ExDispatch inner attr) = (`ExDispatch` attr) <$> headed known seen inner
    spelled _ _ ExRoot = Just ExRoot
    spelled _ _ _ = Nothing
    headed :: Store Expression -> [Expression] -> Expression -> Maybe Expression
    headed known seen term@(ExFormation _) = followed known seen term <|> rooted (nameIn universe term)
    headed known seen term = spelled known seen term

permuted :: Expression -> Expression -> Bool
permuted left right = base == base' && length args == length args' && all (`elem` args') args
  where
    (base, args) = spine left
    (base', args') = spine right
    spine :: Expression -> (Expression, [Argument])
    spine (ExApplication inner arg) = second (++ [arg]) (spine inner)
    spine term = (term, [])

traced :: Maybe Facts -> Expression -> IO (Maybe (Expression, [(Expression, Expression)]))
traced Nothing _ = pure Nothing
traced (Just (Facts facts lodgings _ _ _ _)) form = do
  known <- readIORef facts
  index <- readIORef lodgings
  pure (go index known [] form)
  where
    go ::
      Lodgings ->
      Store Expression ->
      [Expression] ->
      Expression ->
      Maybe (Expression, [(Expression, Expression)])
    go index known passed term =
      listToMaybe
        [ (named, (object, source) : hops)
        | (path, object, source) <- lodged index known term
        , object `notElem` passed
        , let (base, hops) = resolved index known (object : passed) source
        , Just named <- [rooted (foldl ExDispatch base path)]
        ]
    resolved ::
      Lodgings ->
      Store Expression ->
      [Expression] ->
      Expression ->
      (Expression, [(Expression, Expression)])
    resolved index known passed source = case lookup source (Map.findWithDefault [] (hashExpression source) known) of
      Just _ -> fromMaybe (source, []) (go index known passed source)
      Nothing -> case source of
        ExApplication target arg -> first (`ExApplication` arg) (resolved index known passed target)
        ExDispatch target attr -> first (`ExDispatch` attr) (resolved index known passed target)
        _ -> (source, [])
    lodged :: Lodgings -> Store Expression -> Expression -> [([Attribute], Expression, Expression)]
    lodged (Lodgings nodes shapes) known term@(ExFormation bds) =
      sortOn
        (\(path, object, _) -> (length path, object /= term))
        [ (descended distances object, object, source)
        | digest <-
            Set.toAscList (Set.fromList (map hashExpression (concatMap (map fst) (Map.elems distances))))
        , (object, source) <- Map.findWithDefault [] digest known
        , isJust (lookup object (Map.findWithDefault [] digest distances))
        ]
      where
        distances :: Store Int
        distances = spread 0 matched (Map.fromListWith (++) [(hashExpression node, [(node, 0)]) | node <- matched])
        matched :: [Expression]
        matched =
          [ node
          | node@(ExFormation inner) <- Map.findWithDefault [] (shaped bds) shapes
          , ExFormation (rholess inner) == ExFormation (rholess bds)
          ]
        spread :: Int -> [Expression] -> Store Int -> Store Int
        spread _ [] reached = reached
        spread depth frontier reached =
          uncurry
            (spread (succ depth))
            ( List.foldl'
                (climbed (succ depth))
                ([], reached)
                [ parent | node <- frontier, (parent@(ExFormation above), _) <- lodging node, not (any isLambda above)
                ]
            )
        climbed :: Int -> ([Expression], Store Int) -> Expression -> ([Expression], Store Int)
        climbed depth (next, reached) parent
          | isJust (lookup parent (Map.findWithDefault [] (hashExpression parent) reached)) = (next, reached)
          | otherwise = (parent : next, Map.insertWith (++) (hashExpression parent) [(parent, depth)] reached)
        descended :: Store Int -> Expression -> [Attribute]
        descended reached node = case lookup node (Map.findWithDefault [] (hashExpression node) reached) of
          Just depth
            | depth > 0 ->
                concat
                  ( take
                      1
                      [ attr : descended reached kid
                      | (attr, kid) <- children node
                      , lookup kid (Map.findWithDefault [] (hashExpression kid) reached) == Just (pred depth)
                      ]
                  )
          _ -> []
        lodging :: Expression -> [(Expression, Attribute)]
        lodging node =
          maybe
            []
            (\(Lodging parents _) -> parents)
            (lookup node (Map.findWithDefault [] (hashExpression node) nodes))
        children :: Expression -> [(Attribute, Expression)]
        children node =
          maybe
            []
            (\(Lodging _ kids) -> kids)
            (lookup node (Map.findWithDefault [] (hashExpression node) nodes))
    lodged _ _ _ = []

coined :: ReduceContext -> IO Int
coined ctx = atomicModifyIORef' ctx._minted (\count -> (succ count, succ count))

fired :: Expression -> ReduceContext -> Expression -> State -> Expression -> IO (Expression, State)
fired univ ctx site state form =
  sever Nothing form univ state ctx{_judgment = Evaluation, _site = site}
    >>= either (pure . (,state)) kindled
  where
    kindled :: ReduceContext -> IO (Expression, State)
    kindled entered = do
      deep <- deeper entered
      deep._evaluate deep state form univ

voided :: ReduceContext -> Expression -> IO (Maybe [Attribute])
voided ReduceContext{_facts = Nothing} _ = pure Nothing
voided ctx@ReduceContext{_facts = Just (Facts facts _ _ _ _ _)} form@(ExFormation _) = do
  known <- readIORef facts
  let (voids, hops) = sourced known form
  recited ctx hops
  pure voids
voided _ _ = pure Nothing

declaring :: ReduceContext -> IO (Expression -> Bool)
declaring ReduceContext{_facts = Nothing} = pure (const False)
declaring ReduceContext{_facts = Just (Facts facts _ _ _ _ _)} = (\known form -> maybe False (AtPhi `notElem`) (fst (sourced known form))) <$> readIORef facts

sourced :: Store Expression -> Expression -> (Maybe [Attribute], [(Expression, Expression)])
sourced known form = fromMaybe (Nothing, []) (placed known [] form)
  where
    placed ::
      Store Expression ->
      [Expression] ->
      Expression ->
      Maybe (Maybe [Attribute], [(Expression, Expression)])
    placed known passed term = listToMaybe (applied ++ taken)
      where
        sources :: [Expression]
        sources =
          [ source
          | term `notElem` passed
          , (object, source) <- Map.findWithDefault [] (hashExpression term) known
          , object == term
          ]
        applied :: [(Maybe [Attribute], [(Expression, Expression)])]
        applied =
          [ second ((term, source) :) (headed known (term : passed) head')
          | source@(ExApplication head' _) <- sources
          ]
        taken :: [(Maybe [Attribute], [(Expression, Expression)])]
        taken =
          [ (voids, [(term, source)])
          | source <- sources
          , Just voids <- [took known (term : passed) term source]
          ]
    took :: Store Expression -> [Expression] -> Expression -> Expression -> Maybe (Maybe [Attribute])
    took known passed (ExFormation bds) (ExDispatch target@(ExFormation _) attr) = case fst =<< placed known passed target of
      Just voids | attr `elem` voids -> Nothing
      Just _ -> Just (Just [void | BiVoid void <- bds])
      Nothing -> Just Nothing
    took _ _ (ExFormation bds) (ExDispatch _ _) = Just (Just [attr | BiVoid attr <- bds])
    took _ _ _ _ = Just Nothing
    headed ::
      Store Expression -> [Expression] -> Expression -> (Maybe [Attribute], [(Expression, Expression)])
    headed known passed (ExApplication head' _) = headed known passed head'
    headed known passed head'@(ExFormation inner) = fromMaybe (Just [attr | BiVoid attr <- inner], []) (placed known passed head')
    headed _ _ _ = (Nothing, [])

called :: Expression -> ReduceContext -> Expression -> [Binding] -> IO (Maybe Expression)
called univ ctx form known = fmap (uncurry applied) <$> declared univ ctx form
  where
    applied :: Expression -> [Binding] -> Expression
    applied path voids =
      foldl
        ExApplication
        path
        [ArTau attr value | BiTau attr value <- known, attr /= AtRho, BiVoid attr `elem` voids]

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

argued ::
  Expression ->
  ReduceContext ->
  State ->
  Expression ->
  Expression ->
  [Binding] ->
  Expression ->
  IO Expression
argued univ ctx state site origin bds call = do
  made <- foldl ExDispatch <$> go inner <*> pure attrs
  made <$ vouched ctx origin made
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
          (normal, morphed) <- settled placed' univ state' =<< opening Morphing keeping{_site = place'}
          case normal of
            ExFormation [BiLambda (FnSymbol _)] -> pure (normal, morphed)
            ExFormation _
              | thrown keeping._raising normal -> pure (normal, morphed)
              | otherwise -> fired univ keeping place' morphed normal
            _ -> pure (normal, morphed)
        keeping :: ReduceContext
        keeping = ctx{_raising = terminators ctx._symbolic}
        hanging :: Expression -> Bool
        hanging (ExFormation bds) =
          not (any isLambda bds) && not (any unfilled bds) && or [not (xiFree body) | BiTau AtPhi body <- bds]
          where
            unfilled (BiVoid attr) = attr /= AtRho
            unfilled _ = False
        hanging _ = False

admitted :: Expression -> ReduceContext -> IO (Either Expression ReduceContext)
admitted form ctx
  | ctx._acyclic = maybe (Right ctx{_entered = form : ctx._entered}) Left <$> echoed form ctx
  | otherwise = pure (Right ctx)

tracking :: ReduceContext -> (Chains -> IO ()) -> IO ()
tracking ctx action = forM_ ctx._facts (\(Facts _ _ _ _ chains _) -> mapM_ action chains)

starting :: ReduceContext -> Expression -> IO ()
starting ctx term = tracking ctx (\chains -> started chains ctx._locator term)

planting :: ReduceContext -> T.Text -> Expression -> Expression -> Expression -> IO ()
planting ctx place maker template term = tracking ctx (\chains -> planted chains place maker template term)

echoed :: Expression -> ReduceContext -> IO (Maybe Expression)
echoed form ctx = maybe unsited forked (siting form)
  where
    unsited :: IO (Maybe Expression)
    unsited = case ctx._facts of
      Just (Facts _ _ _ _ (Just chains) _) -> awaited ctx (rounds chains ctx._maxLoops ctx._entered form)
      _ -> pure Nothing
    forked :: (T.Text, Binding) -> IO (Maybe Expression)
    forked site = do
      look <- resolver ctx._sides
      answers <- case ctx._memo of
        Just (Memo store _ _ _ _) | ctx._judgment == Dataization -> readIORef store
        _ -> pure Map.empty
      awaited
        ctx
        (evaluate (listToMaybe (drop ctx._maxLoops (filter (again look answers site) ctx._entered))))
    again ::
      (T.Text -> Maybe Expression) -> Store (Int, Kept) -> (T.Text, Binding) -> Expression -> Bool
    again look answers site before =
      siting before == Just site
        && not (shrunk look before)
        && not (descended look before)
        && not (continued look answers before)
        && (before `notElem` ctx._lent || alike' look form before)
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
          side <- parking caller seq state (forced caller expr)
          if side == expr then throwIO (Unmorphable expr) else go (side, seq) univ state caller
    go (given, seq) univ state caller = do
      expr <- parking caller seq state (primed given caller)
      (term, entered) <-
        severing expr univ state =<< parking caller seq state (universed univ caller{_judgment = Morphing})
      ctx <- opening Morphing =<< deeper entered
      parking ctx seq state $ do
        reached <-
          maybe
            (maybe (inferred term univ state ctx (map snd ctx._engine._morphing)) (unknown ctx) (dimmed term))
            (\raise -> pure (Just (In.Answered (Morphing, "raise") raise, state)))
            (raised term)
        case reached of
          Just (In.Answered step built, state') -> do
            when owner (ctx._saveEval (EvMorphed ctx._nesting built))
            seq' <- leadsTo seq step built ctx
            pure ((built, seq'), state')
          Just (In.Onward way built world, state') -> do
            tracking ctx (\chains -> follow (const Nothing) chains term built)
            inheriting ctx term built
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
          struck ctx._memo [(fresh, Opaqued term)]
          ctx._saveEval (EvOpaqued ctx._nesting fresh term)
          pure (Just (In.Answered (Morphing, "opaque") (ExFormation [BiLambda (FnSymbol fresh)]), state))

morph :: Expression -> State -> ReduceContext -> IO (Yield, [Rewritten], State)
morph universe state caller@ReduceContext{..} = try (supervised caller reduced) >>= either residue pure
  where
    reduced :: IO (Yield, [Rewritten], State)
    reduced = do
      expr <- locatedExpression _locator universe
      vetted Morphing expr caller
      starting caller expr
      ctx <- opening Morphing =<< universed universe caller
      ((morphed, seq), state') <-
        overseen ctx (morph' (expr, (universe, Nothing) :| []) universe state ctx)
      (\normal -> (Finished normal, reverse (NE.toList seq), state'))
        <$> parking ctx seq state' (finished ctx morphed)
    residue :: ReduceException -> IO (Yield, [Rewritten], State)
    residue failure = do
      (seq, state') <- case failure of
        LoopingAt _ seq state' -> pure (seq, state')
        _ -> parked universe state caller failure
      expr <- salvaged caller =<< locatedExpression _locator (fst (NE.head seq))
      pure (Unfinished expr, reverse (NE.toList seq), state')

parked :: Expression -> State -> ReduceContext -> ReduceException -> IO (NonEmpty Rewritten, State)
parked universe state ctx failure
  | not ctx._partial = throwIO failure
  | otherwise = case failure of
      StuckAt func seq state' -> pure (seq, state'{_stuck = Just func})
      OutOfStepsAt _ seq state' -> pure (seq, state')
      OutOfSteps _ -> pure ((universe, Nothing) :| [], state)
      LoopingAt _ seq state' -> pure (seq, state')
      _ -> throwIO failure

vetted :: Judgment -> Expression -> ReduceContext -> IO ()
vetted judgment expr ctx = unless (ctx._engine._normal expr) (throwIO (Abnormal judgment expr))

inferred ::
  Expression ->
  Expression ->
  State ->
  ReduceContext ->
  [In.Inference value] ->
  IO (Maybe (In.Conclusion value, State))
inferred expr univ state ctx rules = do
  ordered <- if ctx._shuffle then shuffle rules else pure rules
  matched <- go ordered
  traverse (premised state) matched
  where
    go :: [In.Inference value] -> IO (Maybe (In.Premises value))
    go [] = pure Nothing
    go (rule : rest) =
      rule (RuleContext (execBuildTerm univ ctx) (Just univ) ctx._engine._normal False) expr univ
        >>= maybe (go rest) (pure . Just)
    premised :: State -> In.Premises value -> IO (In.Conclusion value, State)
    premised
      state'
      ( In.Concludes
          (In.Onward way@(In.Normalized (Morphing, "dot")) (ExApplication body (ArTau AtRho parent)) world)
        ) = do
        let made = attached ctx._engine._cheats ctx._universe body parent
        tracking ctx (\chains -> dotted chains (Just parent == ctx._universe) expr made)
        ctx._saveEval EvDispatched
        pure (In.Onward way made world, state')
    premised state' (In.Concludes conclusion) = pure (conclusion, state')
    premised state' (In.Morphs term world next) = do
      (morphed, state'') <- detached term world state' ctx
      next morphed >>= premised state''
    premised state' (In.Evaluates form world next) = do
      (answer, state'') <- ctx._evaluate ctx{_working = Just expr} state' form world
      next answer >>= premised state''
    premised state' (In.Contextualizes term context next) = ctx._engine._contextualize term context >>= next >>= premised state'

onward ::
  NonEmpty Rewritten ->
  State ->
  In.Way ->
  Expression ->
  Expression ->
  ReduceContext ->
  IO (Morphed, State)
onward seq state (In.Taken step) _ expr ctx = do
  seq' <- leadsTo seq step expr ctx
  pure ((expr, seq'), state{_raiser = Nothing})
onward seq state (In.Normalized step) _ (ExApplication raise@(ExFormation bds) (ArTau attr _)) ctx
  | thrown ctx._raising raise
  , attr /= AtRho
  , BiVoid attr `notElem` bds =
      (,state) . (raise,) <$> leadsTo seq step raise ctx
onward seq state (In.Normalized step) univ expr' ctx = do
  expr <- shared ctx expr'
  look <- resolver ctx._sides
  tracking ctx (\chains -> follow look chains expr' expr)
  inheriting ctx expr' expr
  labelled <- leadsTo seq step expr ctx
  if fed expr
    then do
      symbol <- coined ctx
      let answer = ExFormation [BiLambda (FnSymbol symbol)]
          term = rooted expr
      struck ctx._memo [(symbol, Fed term)]
      ctx._saveEval (EvFed ctx._nesting symbol term)
      seq' <- leadsTo labelled (Morphing, "fed") answer ctx
      pure ((answer, seq'), state)
    else do
      (term, seq', raiser) <- resolving expr labelled ctx
      unless
        (term `elem` [expr, bare expr])
        (ctx._saveEval (EvNormalized ctx._nesting (rooted expr) term))
      ((term, seq'),) <$> evaluate (if dead expr then state else state{_raiser = raiser})
  where
    dead :: Expression -> Bool
    dead (ExApplication inner (ArTau AtRho _)) = dead inner
    dead (ExDispatch inner _) = dead inner
    dead term = term == ExTermination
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
onward seq state (In.Staged stage) _ expr ctx = morph' (expr, seq) stage state{_raiser = Nothing} ctx

shared :: ReduceContext -> Expression -> IO Expression
shared ctx whole = do
  walked <- newIORef Map.empty
  judged <- newIORef Map.empty
  walk walked judged whole
  where
    walk ::
      IORef (Store (Maybe Expression)) -> IORef (Store (Bool, Bool)) -> Expression -> IO Expression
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
          if worth && ready ctx._engine value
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

leadsTo ::
  NonEmpty Rewritten -> (Judgment, String) -> Expression -> ReduceContext -> IO (NonEmpty Rewritten)
leadsTo ((current, _) :| rest) rule expr ReduceContext{..} = do
  updated <- withLocatedExpression _locator expr current
  pure ((updated, Nothing) :| (current, Just rule) : rest)

holding :: ReduceContext -> Voids -> Expression -> Expression -> IO ()
holding ctx empties holder shape = do
  stored <- kept empties holder shape
  ctx._saveEval (EvHeld holder stored)

inheriting :: ReduceContext -> Expression -> Expression -> IO ()
inheriting ctx before after = forM_ ctx._facts (\(Facts _ _ _ _ _ empties) -> go empties before after)
  where
    go :: Voids -> Expression -> Expression -> IO ()
    go empties old@(ExApplication inner arg@(ArTau _ body)) new@(ExApplication inner' arg')
      | arg == arg' = do
          when (body == ExTermination) $
            version empties (nameIn ctx._universe) old
              >>= holding ctx empties new . maybe new (ExApplication inner')
          go empties inner inner'
    go empties (ExDispatch inner attr) (ExDispatch inner' attr')
      | attr == attr' = go empties inner inner'
    go _ _ _ = pure ()

unveiled :: ReduceContext -> Expression -> IO ()
unveiled ctx form = forM_ ctx._facts $ \(Facts _ _ _ _ _ empties) ->
  revived empties id form
    >>= mapM_ (unprinted empties . bare >=> mapM_ (uncurry (holding ctx empties)))
  where
    bare :: Expression -> Expression
    bare (ExFormation bds) = ExFormation (filter (not . isLambda) bds)
    bare term = term

inherited :: ReduceContext -> Maybe Expression -> Maybe Expression -> Answer -> Answer -> IO ()
inherited ctx (Just before) (Just after) answer answer' =
  forM_ ctx._facts $ \(Facts _ _ _ _ _ empties) -> do
    made <- unfolded ctx (phrased answer')
    unless (all bottomless made) $ do
      agreedCache <- newIORef Map.empty
      laidCache <- newIORef Map.empty
      (same, named') <- agreeingVoids ctx agreedCache empties before after
      if same && named'
        then forM_ (zip (phrased answer) (phrased answer')) (uncurry (spread laidCache empties))
        else flip (effacing ctx) made =<< unfolded ctx [after]
  where
    spread ::
      IORef (Map.Map Int [((Expression, Expression), Expression)]) ->
      Voids ->
      Expression ->
      Expression ->
      IO ()
    spread cache empties old new = laid cache empties old new >>= mapM_ (uncurry (holding ctx empties)) . holders
    laid ::
      IORef (Map.Map Int [((Expression, Expression), Expression)]) ->
      Voids ->
      Expression ->
      Expression ->
      IO Expression
    laid cache empties old new = cachedPair cache old new $ case (old, new) of
      (ExFormation bds, ExFormation bds')
        | length bds == length bds' -> do
            shadow <- voidShadow ctx empties old
            ExFormation <$> mapM (binding (tauBodies shadow)) (zip bds bds')
      (ExApplication inner (ArTau attr body), ExApplication inner' (ArTau attr' body'))
        | attr == attr' -> do
            shadow <- voidShadow ctx empties old
            ExApplication
              <$> laid cache empties inner inner'
              <*> (ArTau attr <$> placed (appliedArgument shadow) body body')
      (ExDispatch inner attr, ExDispatch inner' attr')
        | attr == attr' -> (`ExDispatch` attr) <$> laid cache empties inner inner'
      (ExPhiMeet _ _ inner, ExPhiMeet prefix idx inner') -> ExPhiMeet prefix idx <$> laid cache empties inner inner'
      (ExPhiAgain _ _ inner, ExPhiAgain prefix idx inner') -> ExPhiAgain prefix idx <$> laid cache empties inner inner'
      (ExMeta _, ExMeta _) | old /= new -> do
        side <- opened ctx._sides old
        side' <- opened ctx._sides new
        new <$ unless (side == old || side' == new) (spread cache empties side side')
      _ -> pure new
      where
        binding :: [(Attribute, Expression)] -> (Binding, Binding) -> IO Binding
        binding shadow (BiTau attr body, BiTau attr' body')
          | attr == attr' = BiTau attr <$> placed (lookup attr shadow) body body'
        binding _ (_, right) = pure right
        placed :: Maybe Expression -> Expression -> Expression -> IO Expression
        placed shadow _ body'
          | body' == ExTermination =
              pure (maybe ExTermination (\name -> if namedBottom name then name else ExTermination) shadow)
        placed _ body body' = laid cache empties body body'
inherited ctx _ after _ answer' = join (effacing ctx <$> unfolded ctx (maybeToList after) <*> unfolded ctx (phrased answer'))

agreeingVoids ::
  ReduceContext ->
  IORef (Map.Map Int [((Expression, Expression), (Bool, Bool))]) ->
  Voids ->
  Expression ->
  Expression ->
  IO (Bool, Bool)
agreeingVoids ctx cache empties one two = cachedPair cache one two $ case (one, two) of
  (ExFormation bds, ExFormation bds')
    | length bds == length bds' -> do
        first <- voidShadow ctx empties one
        second <- voidShadow ctx empties two
        combine <$> mapM (binding (tauBodies first) (tauBodies second)) (zip bds bds')
  (ExApplication inner (ArTau attr body), ExApplication inner' (ArTau attr' body'))
    | attr == attr' -> do
        first <- voidShadow ctx empties one
        second <- voidShadow ctx empties two
        combine
          <$> sequence
            [ agreeingVoids ctx cache empties inner inner'
            , placed (appliedArgument first) (appliedArgument second) body body'
            ]
  (ExDispatch inner attr, ExDispatch inner' attr')
    | attr == attr' -> agreeingVoids ctx cache empties inner inner'
  (ExPhiMeet _ _ inner, ExPhiMeet _ _ inner') -> agreeingVoids ctx cache empties inner inner'
  (ExPhiAgain _ _ inner, ExPhiAgain _ _ inner') -> agreeingVoids ctx cache empties inner inner'
  (ExMeta _, ExMeta _)
    | unfilled one || unfilled two ->
        pure (one == two && namedBottom one, one == two && namedBottom one)
    | otherwise -> do
        side <- opened ctx._sides one
        side' <- opened ctx._sides two
        if side == one || side' == two
          then pure (True, False)
          else agreeingVoids ctx cache empties side side'
  _ -> pure (one == two && one /= ExTermination, False)
  where
    combine :: [(Bool, Bool)] -> (Bool, Bool)
    combine pairs = (all fst pairs, any snd pairs)
    binding ::
      [(Attribute, Expression)] -> [(Attribute, Expression)] -> (Binding, Binding) -> IO (Bool, Bool)
    binding first second (BiTau attr body, BiTau attr' body')
      | attr == attr' = placed (lookup attr first) (lookup attr second) body body'
    binding _ _ (BiLambda _, BiLambda _) = pure (True, False)
    binding _ _ (left, right) = pure (left == right, False)
    placed :: Maybe Expression -> Maybe Expression -> Expression -> Expression -> IO (Bool, Bool)
    placed first second body body'
      | body == ExTermination || body' == ExTermination =
          let same = body == body' && first == second && maybe False namedBottom first
           in pure (same, same)
      | otherwise = agreeingVoids ctx cache empties body body'

cachedPair ::
  IORef (Map.Map Int [((Expression, Expression), result)]) ->
  Expression ->
  Expression ->
  IO result ->
  IO result
cachedPair cache one two work = do
  known <- readIORef cache
  case lookup (one, two) (Map.findWithDefault [] digest known) of
    Just made -> pure made
    Nothing -> do
      made <- work
      made <$ modifyIORef' cache (Map.insertWith (++) digest [((one, two), made)])
  where
    digest :: Int
    digest = hashExpression one * 31 + hashExpression two

voidShadow :: ReduceContext -> Voids -> Expression -> IO Expression
voidShadow ctx empties term = fromMaybe term <$> revived empties (nameIn ctx._universe) term

tauBodies :: Expression -> [(Attribute, Expression)]
tauBodies (ExFormation shape) = [(attr, body) | BiTau attr body <- shape]
tauBodies _ = []

appliedArgument :: Expression -> Maybe Expression
appliedArgument (ExApplication _ (ArTau _ body)) = Just body
appliedArgument _ = Nothing

merging :: ReduceContext -> [Expression] -> Expression -> IO ()
merging ctx sources made = forM_ ctx._facts $ \(Facts _ _ _ _ _ empties) ->
  novel empties sources made >>= (`when` spreading ctx empties sources made)

shedded :: ReduceContext -> [Expression] -> IO ()
shedded ctx terms = forM_ ctx._facts (\(Facts _ _ _ _ _ empties) -> shed empties terms)

rewriting :: ReduceContext -> (Expression -> IO Expression) -> Expression -> Expression -> IO ()
rewriting ctx change source made = forM_ ctx._facts $ \(Facts _ _ _ _ _ empties) -> do
  fresh <- novel empties [source] made
  when fresh $ do
    shadow <- change =<< overlaid empties (nameIn ctx._universe) [source] source
    if bottomed shadow == made
      then spreading ctx empties [] shadow
      else mapM_ (uncurry (holding ctx empties)) (faceless [source] [made])

retracing ::
  ReduceContext -> ((Expression -> Expression) -> Expression -> IO Expression) -> Expression -> IO ()
retracing ctx retrace source = forM_ ctx._facts $ \(Facts _ _ _ _ _ empties) ->
  overlaid empties (nameIn ctx._universe) [source] source
    >>= retrace bottomed
    >>= spreading ctx empties []

effacing :: ReduceContext -> [Expression] -> [Expression] -> IO ()
effacing ctx sources made =
  forM_
    ctx._facts
    (\(Facts _ _ _ _ _ empties) -> mapM_ (uncurry (holding ctx empties)) (faceless sources made))

doubting :: ReduceContext -> [Expression] -> Answer -> IO ()
doubting ctx forms answer = forM_ ctx._facts $ \(Facts _ _ _ _ _ empties) -> do
  made <- unfolded ctx (phrased answer)
  unless (all bottomless made) $ do
    sources <- unfolded ctx forms
    doubted <- doubtful empties sources
    when doubted (effacing ctx sources made >> announcing ctx (phrased answer))

unfolded :: ReduceContext -> [Expression] -> IO [Expression]
unfolded ctx terms = case ctx._facts of
  Just (Facts _ _ _ _ _ empties) -> do
    known <- witnessed empties
    if known
      then
        (\names -> terms ++ concat [List.nub [said, term] | (_, said, term) <- names])
          <$> behind bottomed ctx._sides terms
      else pure terms
  Nothing -> pure terms

announcing :: ReduceContext -> [Expression] -> IO ()
announcing ctx terms = behind bottomed ctx._sides terms >>= mapM_ (\(name, said, _) -> announced ctx name said)

answering :: ReduceContext -> [Expression] -> Expression -> IO ()
answering ctx sources made = forM_ ctx._facts $ \(Facts _ _ _ _ _ empties) ->
  seeded empties (nameIn ctx._universe) sources made
    >>= mapM_ (mapM_ (uncurry (holding ctx empties)) . holders)

culprit ::
  ReduceContext ->
  (Expression, Maybe Expression) ->
  (Expression, Maybe Expression) ->
  IO (Maybe Expression)
culprit ctx left right = case ctx._facts of
  Just (Facts _ _ _ _ _ empties) -> awaited ctx (blaming empties)
  Nothing -> pure Nothing
  where
    blaming :: Voids -> IO (Maybe Expression)
    blaming empties = do
      one <- veiled empties left
      two <- veiled empties right
      evaluate (blamed one two)
    veiled :: Voids -> (Expression, Maybe Expression) -> IO Expression
    veiled _ (ExTermination, raiser) = pure (fromMaybe ExTermination raiser)
    veiled empties (side, _) =
      revealed empties (nameIn ctx._universe) side
        >>= spelledBy (revealed empties (nameIn ctx._universe)) ctx._sides

vouched :: ReduceContext -> Expression -> Expression -> IO ()
vouched ctx form made = forM_ ctx._facts $ \(Facts _ _ _ _ _ empties) -> do
  shadow <- overlaid empties (nameIn ctx._universe) [form] form
  when (shadow /= form) (spreading ctx empties [] (shaded shadow made))
  where
    shaded :: Expression -> Expression -> Expression
    shaded shadow (ExDispatch inner attr) = ExDispatch (shaded shadow inner) attr
    shaded shadow (ExApplication inner (ArTau attr body)) =
      ExApplication
        (shaded shadow inner)
        (ArTau attr (if body == ExTermination then named shadow attr else body))
    shaded _ term = term
    named :: Expression -> Attribute -> Expression
    named (ExFormation bds) attr =
      fromMaybe ExTermination (listToMaybe [body | BiTau attr' body <- bds, attr' == attr, unfilled body])
    named _ _ = ExTermination

spreading :: ReduceContext -> Voids -> [Expression] -> Expression -> IO ()
spreading ctx empties sources made =
  overlaid empties (nameIn ctx._universe) sources made
    >>= mapM_ (uncurry (holding ctx empties)) . holders

data Shade = Shade Bool (ReaderT (IORef Marks) IO Expression)

data Shadows = Shadows
  { _shadowed :: IORef (Maybe Shade) -> IORef Marks -> Voids -> [Expression] -> Expression -> IO ()
  , _following ::
      IORef Marks ->
      IORef (Maybe Shade) ->
      Step ->
      RuleContext ->
      Expression ->
      (Expression, [(Expression, Expression)]) ->
      IO Expression
  , _discarded ::
      IORef (Maybe Shade) ->
      IORef Marks ->
      Expression ->
      (Expression -> [Expression]) ->
      IO ()
  , _shaded :: Shade -> IO Expression
  }

resolving ::
  Expression ->
  NonEmpty Rewritten ->
  ReduceContext ->
  IO (Expression, NonEmpty Rewritten, Maybe Expression)
resolving = resolvingWith Nothing

resolvingWith ::
  Maybe Expression ->
  Expression ->
  NonEmpty Rewritten ->
  ReduceContext ->
  IO (Expression, NonEmpty Rewritten, Maybe Expression)
resolvingWith shade expr seq ctx = reducing shade [dispatch ctx._engine] expr seq ctx

normalized ::
  Expression ->
  NonEmpty Rewritten ->
  ReduceContext ->
  IO (Expression, NonEmpty Rewritten, Maybe Expression)
normalized = reducing Nothing []

reducing ::
  Maybe Expression ->
  [Step] ->
  Expression ->
  NonEmpty Rewritten ->
  ReduceContext ->
  IO (Expression, NonEmpty Rewritten, Maybe Expression)
reducing seed morphs expr seq ctx = do
  (normal, chain, shadow) <- shadowedReduction seed morphs expr seq ctx
  pure (normal, chain, raiserOf normal shadow)

raiserOf :: Expression -> Maybe Expression -> Maybe Expression
raiserOf term = mfilter fits
  where
    fits side
      | term == ExTermination = unfilled side
      | otherwise = not (null (brands [side])) && bottomed side == term

shadowedReduction ::
  Maybe Expression ->
  [Step] ->
  Expression ->
  NonEmpty Rewritten ->
  ReduceContext ->
  IO (Expression, NonEmpty Rewritten, Maybe Expression)
shadowedReduction seed morphs expr seq ctx@ReduceContext{..} = do
  measured ctx expr
  taken <- newIORef Map.empty
  peeled <- newIORef Map.empty
  copies <- newIORef Map.empty
  shadow <- newIORef Nothing
  doors <- newIORef marks
  table <- case _facts of
    Nothing -> newIORef marks
    Just (Facts _ _ _ _ _ empties) -> origins empties
  let Shadows{_shadowed = shadowed} = shadows ctx table
  forM_ _facts $ \(Facts _ _ _ _ _ empties) -> case seed of
    Just source
      | bottomed source == expr && not (null (brands [source])) ->
          revived empties (nameIn _universe) source
            >>= maybe (writeIORef shadow (Just (Shade False (pure source)))) (shadowed shadow table empties [])
    _ -> revived empties (nameIn _universe) expr >>= mapM_ (shadowed shadow table empties [])
  continuing ctx morphs taken peeled copies shadow table doors expr seq

shadows :: ReduceContext -> IORef Marks -> Shadows
shadows ctx@ReduceContext{..} sourceMarks = Shadows shadowed following discarded shaded
  where
    shadowed :: IORef (Maybe Shade) -> IORef Marks -> Voids -> [Expression] -> Expression -> IO ()
    shadowed shadow table empties redexes term = do
      known <- readIORef table
      (made', found) <- vacated empties known redexes term
      forM_ found $ \(name, source) -> do
        mapM_ (uncurry (holding ctx empties)) (holders source)
        _saveEval (EvEmptied _nesting name (bottomed source))
      cast shadow empties made'
    cast :: IORef (Maybe Shade) -> Voids -> Expression -> IO ()
    cast shadow empties made' = do
      writeIORef shadow (Just (Shade True (pure made')))
      unprinted empties made' >>= mapM_ (uncurry (holding ctx empties))
    following doors shadow step rule term (made', pairs) = do
      let table = sourceMarks
      forM_ _facts $ \(Facts _ _ _ _ _ empties) -> do
        before <- readIORef shadow
        shed empties =<< atomicModifyIORef' doors (doored (nameIn _universe) (map fst pairs))
        let redexes = [redex | (redex, ExTermination) <- pairs, not (fallen redex)]
        if null redexes
          then case before of
            Just (Shade True known) -> runReaderT known table >>= shadowing table step rule >>= shadowed shadow table empties []
            Just (Shade False known) -> writeIORef shadow (Just (Shade False (known >>= replay)))
            Nothing -> when (any (shedding . fst) pairs) (writeIORef shadow (Just (Shade False (replay term))))
          else maybe (pure term) shaded before >>= shadowed shadow table empties redexes
      lazily shadow doors made'
      where
        replay source = ReaderT (\marks' -> shadowing marks' step rule source)
    shadowing :: IORef Marks -> Step -> RuleContext -> Expression -> IO Expression
    shadowing table step rule known =
      step._applied rule known >>= \case
        Nothing -> pure known
        Just made' -> do
          (after, table') <- marked _engine._contextualize known made' =<< readIORef table
          after <$ writeIORef table (advanced after table')
    shaded :: Shade -> IO Expression
    shaded (Shade _ known) = runReaderT known sourceMarks
    discarded ::
      IORef (Maybe Shade) -> IORef Marks -> Expression -> (Expression -> [Expression]) -> IO ()
    discarded shadow table made' parts = do
      before <- readIORef shadow
      known' <- readIORef table
      when (surviving known' (parts made')) $ forM_ ((,) <$> before <*> _facts) $ \(Shade live shade, Facts _ _ _ _ _ empties) -> do
        known <- runReaderT shade sourceMarks
        writeIORef shadow (Just (Shade live (pure known)))
        shed empties (brands (parts known))
    lazily :: IORef (Maybe Shade) -> IORef Marks -> Expression -> IO Expression
    lazily shadow table made'
      | _engine._cheats = do
          named' <- postponing ctx made'
          if named' == made'
            then pure made'
            else do
              discarded shadow table made' (swapped made' named')
              before <- readIORef shadow
              case (before, _facts) of
                (Just (Shade live shade), Just (Facts _ _ _ _ _ empties)) -> do
                  source <- runReaderT shade sourceMarks
                  names <- foldM (assigned empties) [] (reverse (exchanges made' named' source))
                  let known = dubbedWith names made' named' source
                  if live then cast shadow empties known else writeIORef shadow (Just (Shade False (pure known)))
                  pure (if null names || bottomed source /= made' then named' else bottomed known)
                _ -> pure named'
      | otherwise = pure made'
    assigned ::
      Voids -> [(Expression, Expression)] -> (Expression, Expression) -> IO [(Expression, Expression)]
    assigned _ names (_, ExDispatch (ExFormation bds) attr)
      | [value] <- [body | BiTau key body <- bds, key == attr]
      , xiFree value
      , null (brands [value]) =
          pure names
    assigned empties names (name, body)
      | null (brands [body]) = pure names
      | otherwise =
          delayed empties name >>= \case
            Nothing -> names <$ delay empties name body <* delay empties body name
            Just old | old == body -> pure names
            Just _ -> do
              other <-
                delayed empties body >>= \case
                  Just existing -> pure existing
                  Nothing -> do
                    fresh <- separate _sides (bottomed body)
                    delay empties body fresh
                    delay empties fresh body
                    fresh <$ announced ctx fresh (bottomed body)
              pure ((body, other) : names)
    fallen :: Expression -> Bool
    fallen (ExDispatch ExTermination _) = True
    fallen (ExApplication ExTermination _) = True
    fallen _ = False

continuing ::
  ReduceContext ->
  [Step] ->
  IORef (Store Expression) ->
  IORef (Store Expression) ->
  IORef (Store Expression) ->
  IORef (Maybe Shade) ->
  IORef Marks ->
  IORef Marks ->
  Expression ->
  NonEmpty Rewritten ->
  IO (Expression, NonEmpty Rewritten, Maybe Expression)
continuing ctx@ReduceContext{..} morphs = go
  where
    shading pending table doors shadow step = Step step._name $ \rule term -> do
      reached <- step._applied rule term
      forM reached $ \result@(made', pairs) -> do
        let project local marks' gates shade = (shadows local marks')._following gates shade step rule term result
            queue action = writeIORef pending (when (step._name == "miss") (mapM_ (uncurry incomplete) pairs) >> action)
            incomplete (ExApplication target (ArTau attr _)) ExTermination
              | Just branch <- unsearched attr target = do
                  _saveEval (EvIncomplete _nesting branch attr)
                  throwIO (Incomplete branch attr)
            incomplete _ _ = pure ()
        named' <-
          if _engine._cheats
            then do
              (trial, _) <- preview _sides
              postponing ctx{_sides = trial, _facts = Nothing, _saveEval = dontSaveEval} made'
            else pure made'
        case _facts of
          Just (Facts a b c d e empties) | named' /= made' -> do
            (private, publish) <- preview _sides
            (trial, commit) <- trialVoids empties
            table' <- origins trial
            doors' <- newIORef =<< readIORef doors
            shadow' <- newIORef =<< readIORef shadow
            events <- newIORef []
            let record event = modifyIORef' events (event :)
                local = ctx{_sides = private, _facts = Just (Facts a b c d e trial), _saveEval = record}
            after <- project local table' doors' shadow'
            queue $ do
              commit
              publish
              readIORef doors' >>= writeIORef doors
              readIORef shadow' >>= writeIORef shadow
              readIORef events >>= mapM_ _saveEval . reverse
            pure (after, pairs)
          _ -> (named', pairs) <$ queue (void (project ctx table doors shadow))
    go ::
      IORef (Store Expression) ->
      IORef (Store Expression) ->
      IORef (Store Expression) ->
      IORef (Maybe Shade) ->
      IORef Marks ->
      IORef Marks ->
      Expression ->
      NonEmpty Rewritten ->
      IO (Expression, NonEmpty Rewritten, Maybe Expression)
    go taken peeled copies shadow table doors term chain = do
      whole <- withLocatedExpression _locator term (fst (NE.head chain))
      latest <- newIORef term
      pending <- newIORef (pure ())
      let wrap = map (shading pending table doors shadow)
          Shadows{_shadowed = shadowed, _shaded = shaded, _discarded = discarded} = shadows ctx table
      (rewrittens, exceeded) <-
        reduce
          (wrap morphs)
          whole
          (wrap _engine._normalization)
          (rewriteContext taken peeled copies latest (join (readIORef pending)) ctx)
      when exceeded $ do
        _saveEval (EvExceeded _nesting _maxCycles _judgment _site)
        throwIO (OutOfSteps (Cycles _maxCycles))
      let (rw :| rws) = NE.reverse rewrittens
          chain' = rw :| rws <> NE.tail chain
      term' <- locatedExpression _locator (fst rw)
      side <- traverse (forced ctx) (hidden False term')
      look <- resolver _sides
      let unfolded = spined look False term'
      tracking ctx (\chains -> follow look chains term' unfolded)
      if unfolded == term'
        then do
          discarded shadow doors term' pure
          result <- traverse shaded =<< readIORef shadow
          pure (term', chain', result)
        else do
          forM_ ((,) <$> side <*> _facts) $ \(opened', Facts _ _ _ _ _ empties) -> do
            saved <- maybe (pure Nothing) (delayed empties) (hidden False term')
            shade <- case saved of
              Just body | bottomed body == opened' -> pure body
              _ -> revealed empties (nameIn _universe) opened'
            before <- readIORef shadow
            case before of
              Just (Shade False known)
                | shade == opened' ->
                    writeIORef shadow (Just (Shade False (spined (const (Just shade)) False <$> known)))
              _ -> do
                known <- spined (const (Just shade)) False <$> maybe (pure term') shaded before
                unless (isNothing before && known == unfolded) (shadowed shadow table empties [] known)
          go taken peeled copies shadow table doors unfolded chain'
    hidden :: Bool -> Expression -> Maybe Expression
    hidden _ (ExDispatch term _) = hidden True term
    hidden _ (ExApplication term _) = hidden True term
    hidden True term@(ExMeta _) = Just term
    hidden _ _ = Nothing
    spined :: (T.Text -> Maybe Expression) -> Bool -> Expression -> Expression
    spined look _ (ExDispatch term attr) = ExDispatch (spined look True term) attr
    spined look _ (ExApplication term arg) = ExApplication (spined look True term) arg
    spined look True term@(ExMeta name) = fromMaybe term (look name)
    spined _ _ term = term
    stepped :: ReduceContext -> IORef Expression -> Expression -> IO ()
    stepped whole latest part = do
      before <- readIORef latest
      writeIORef latest part
      tracking whole (\chains -> follow (const Nothing) chains before part)
    rewriteContext ::
      IORef (Store Expression) ->
      IORef (Store Expression) ->
      IORef (Store Expression) ->
      IORef Expression ->
      IO () ->
      ReduceContext ->
      RewriteContext
    rewriteContext taken peeled copies latest commit whole@ReduceContext{..} =
      RewriteContext
        _locator
        _maxDepth
        _maxCycles
        _depthSensitive
        _universe
        _buildTerm
        (if null morphs then _engine._normal else ready _engine)
        _engine._matching
        MtDisabled
        Nothing
        ( \term ->
            clocked whole
              >> ( locatedExpression _locator term >>= \part -> measured whole part >> commit >> stepped whole latest part
                 )
              >> _saveStep term
        )
        (made taken peeled copies whole)
    made ::
      IORef (Store Expression) ->
      IORef (Store Expression) ->
      IORef (Store Expression) ->
      ReduceContext ->
      Expression ->
      Expression ->
      IO ()
    made _ _ copies whole redex@(ExApplication head' arg@(ArTau attr _)) object@(ExFormation bds)
      | attr /= AtRho && object /= head' = do
          tracking whole (\chains -> copying chains redex object)
          made' <- readIORef copies
          let named = nameIn whole._universe head'
          target <-
            maybe named (\actual -> if permuted named actual then actual else named)
              <$> calling whole._universe whole._facts head'
          let call = ExApplication target arg
              naming term = if term == head' then target else nameIn whole._universe term
          if lookup redex (Map.findWithDefault [] (hashExpression redex) made') == Just object
            then whole._saveEval (EvRecalled whole._nesting call object)
            else do
              modifyIORef' copies (Map.insertWith (++) (hashExpression redex) [(redex, object)])
              forM_ whole._facts $ \(Facts _ _ _ _ _ empties) ->
                version empties naming redex >>= holding whole empties call . maybe call (ExApplication target)
              whole._saveEval (EvApplied whole._nesting whole._judgment call object whole._site)
              when (copied bds) $ do
                known <- remembering whole._facts head'
                if known
                  then noted whole object redex
                  else when whole._acyclic $ do
                    path <- maybe target (._call) <$> application whole._facts head'
                    when (nested path) (registered whole._facts object (Application (ExApplication path arg) False))
    made taken _ _ whole redex@(ExApplication head' (ArTau AtRho _)) object@(ExFormation bds) = do
      tracking whole (\chains -> copying chains redex object)
      when (orphan head') (whole._saveEval EvParented)
      pending <- readIORef taken
      forM_
        (lookup redex (Map.findWithDefault [] (hashExpression redex) pending))
        (if copied bds then noted whole object else located whole object)
    made taken peeled _ whole redex@(ExDispatch target attr) object = do
      tracking whole (\chains -> dotted chains (isJust (worldly whole._universe target)) redex object)
      when whole._engine._cheats $ do
        named' <- postponing whole object
        look <- resolver whole._sides
        tracking whole (\chains -> follow look chains object named')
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
      when known $ do
        modifyIORef' peeled (Map.insertWith (++) (hashExpression (left bds)) [(left bds, target)])
        when whole._engine._cheats (located whole (left bds) target)
      where
        left :: [Binding] -> Expression
        left inner = ExFormation [bd | bd <- inner, attributeFromBinding bd /= Just attr]
    stripped _ _ _ _ = pure ()
    dispatched ::
      IORef (Store Expression) ->
      IORef (Store Expression) ->
      ReduceContext ->
      Expression ->
      Expression ->
      IO ()
    dispatched taken peeled whole redex object@(ExApplication (ExFormation _) (ArTau AtRho _)) =
      sourced peeled whole redex
        >>= mapM_ (\path -> modifyIORef' taken (Map.insertWith (++) (hashExpression object) [(object, path)]))
    dispatched _ peeled whole redex object@(ExFormation bds) =
      sourced peeled whole redex
        >>= mapM_ (if copied bds then noted whole object else located whole object)
    dispatched taken peeled whole redex (ExApplication name@(ExMeta _) rho@(ArTau AtRho _)) = do
      side <- opened whole._sides name
      case side of
        ExFormation bds
          | copied bds && side /= name ->
              let object = ExApplication side rho
               in sourced peeled whole redex
                    >>= mapM_ (\path -> modifyIORef' taken (Map.insertWith (++) (hashExpression object) [(object, path)]))
        _ -> pure ()
    dispatched _ _ _ _ _ = pure ()
    sourced :: IORef (Store Expression) -> ReduceContext -> Expression -> IO (Maybe Expression)
    sourced peeled whole redex@(ExDispatch target attr) = case worldly whole._universe redex of
      Just path -> pure (Just path)
      Nothing -> do
        known <- remembering whole._facts target
        held <- readIORef peeled
        plain <- maybe (pure Map.empty) (\(Facts _ _ places _ _ _) -> readIORef places) whole._facts
        let found = lookup target . Map.findWithDefault [] (hashExpression target)
        pure (if known then Just redex else (`ExDispatch` attr) <$> (found held <|> found plain))
    sourced _ _ _ = pure Nothing
    located :: ReduceContext -> Expression -> Expression -> IO ()
    located whole object source = forM_ whole._facts $ \(Facts _ _ places _ _ _) -> do
      held <- readIORef places
      when
        (isNothing (lookup object (Map.findWithDefault [] (hashExpression object) held)))
        (writeIORef places (Map.insertWith (++) (hashExpression object) [(object, source)] held))
    copied :: [Binding] -> Bool
    copied bds = boxed bds || isJust (lambda bds)
    worldly :: Maybe Expression -> Expression -> Maybe Expression
    worldly universe (ExDispatch target attr) = (`ExDispatch` attr) <$> worldly universe target
    worldly _ ExRoot = Just ExRoot
    worldly universe target = ExRoot <$ guard (Just target == universe)

postponing :: ReduceContext -> Expression -> IO Expression
postponing ctx whole = newIORef Map.empty >>= \walked -> go walked whole
  where
    go :: IORef (Store (Maybe Expression)) -> Expression -> IO Expression
    go walked term =
      fromMaybe term
        <$> once walked (\part -> (\made -> made <$ guard (made /= part)) <$> nested part) term
      where
        nested :: Expression -> IO Expression
        nested part@(ExApplication inner arg) =
          intact (inner, arg) part (uncurry ExApplication)
            <$> ((,) <$> go walked inner <*> goArgument (callee inner) arg)
        nested part@(ExDispatch inner attr) = intact inner part (`ExDispatch` attr) <$> go walked inner
        nested part = pure part
        goArgument :: Maybe [Binding] -> Argument -> IO Argument
        goArgument _ arg@(ArTau AtRho _) = pure arg
        goArgument called' arg@(ArTau attr body)
          | reducible body && maybe False (unread attr) called' && not (ready ctx._engine body) = do
              name <- postponed ctx._sides body
              ArTau attr name <$ announced ctx name body
          | otherwise = intact body arg (ArTau attr) <$> go walked body
    callee :: Expression -> Maybe [Binding]
    callee (ExApplication inner _) = callee inner
    callee (ExFormation bds) = Just bds
    callee ExRoot = ctx._universe >>= callee
    callee (ExDispatch inner attr) =
      callee inner >>= \bds -> listToMaybe [body | BiTau attr' body@(ExFormation _) <- bds, attr' == attr] >>= callee
    callee _ = Nothing
    unread :: Attribute -> [Binding] -> Bool
    unread attr bds = boxed bds && not (any isLambda bds) && attr `notElem` reads' [] [AtPhi]
      where
        reads' :: [Attribute] -> [Attribute] -> [Attribute]
        reads' seen [] = seen
        reads' seen (next : rest)
          | next `elem` seen = reads' seen rest
          | otherwise =
              reads'
                (next : seen)
                ( concat
                    [ fromMaybe (mapMaybe attributeFromBinding bds) (taken body) | BiTau attr' body <- bds, attr' == next
                    ]
                    ++ rest
                )
    taken :: Expression -> Maybe [Attribute]
    taken ExXi = Nothing
    taken (ExDispatch ExXi attr) = Just [attr]
    taken (ExDispatch inner _) = taken inner
    taken (ExApplication inner (ArTau _ arg)) = (++) <$> taken inner <*> taken arg
    taken _ = Just []
    reducible :: Expression -> Bool
    reducible (ExDispatch (ExFormation _) _) = True
    reducible (ExDispatch inner _) = reducible inner
    reducible (ExApplication inner _) = reducible inner
    reducible _ = False

forced :: ReduceContext -> Expression -> IO Expression
forced ctx name =
  late ctx._sides name >>= \case
    Nothing -> do
      forM_ ctx._facts $ \(Facts _ _ _ _ _ empties) -> do
        saved <- disclosed empties name
        forM_ saved $ \(shadow, found) -> do
          forM_ found $ \(void, origin) -> do
            mapM_ (uncurry (holding ctx empties)) (holders origin)
            ctx._saveEval (EvEmptied ctx._nesting void (bottomed origin))
          mapM_ (uncurry (holding ctx empties)) (holders shadow)
      opened ctx._sides name
    Just term -> do
      source <- case ctx._facts of
        Just (Facts _ _ _ _ _ empties) -> delayed empties name
        Nothing -> pure Nothing
      (normal, _, shadow) <-
        shadowedReduction
          source
          [dispatch ctx._engine]
          term
          ((term, Nothing) :| [])
          ctx{_locator = ExRoot, _saveStep = dontSaveStep}
      forM_ ctx._facts $ \(Facts _ _ _ _ _ empties) -> mapM_ (delay empties name) (raiserOf normal shadow)
      side <- if isMeta normal then forced ctx normal else pure normal
      forM_ ctx._facts $ \(Facts _ _ _ _ _ empties) -> concealed empties name normal shadow
      ripe ctx._sides name side
      look <- resolver ctx._sides
      tracking ctx (\chains -> follow look chains term side >> follow look chains name side)
      pure side
  where
    isMeta :: Expression -> Bool
    isMeta (ExMeta _) = True
    isMeta _ = False

ripened :: ReduceContext -> Expression -> IO Expression
ripened ctx whole
  | not ctx._engine._cheats || ground whole = pure whole
  | otherwise = do
      done <- newIORef Map.empty
      ripe' <- goExpr done whole
      look <- resolver ctx._sides
      tracking ctx (\chains -> follow look chains whole ripe')
      pure ripe'
  where
    goExpr :: IORef (Store Expression) -> Expression -> IO Expression
    goExpr done term
      | ground term = pure term
      | otherwise = once done nested term
      where
        nested :: Expression -> IO Expression
        nested name@(ExMeta _) = late ctx._sides name >>= maybe (pure name) (const (goExpr done =<< forced ctx name))
        nested form@(ExFormation bds) = intact bds form ExFormation <$> suffixed goBinding bds
        nested app@(ExApplication inner arg) =
          intact (inner, arg) app (uncurry ExApplication) <$> ((,) <$> goExpr done inner <*> goArgument arg)
        nested disp@(ExDispatch inner attr) = intact inner disp (`ExDispatch` attr) <$> goExpr done inner
        nested other = pure other
        goBinding :: Binding -> IO Binding
        goBinding bd@(BiTau attr term') = intact term' bd (BiTau attr) <$> goExpr done term'
        goBinding bd = pure bd
        goArgument :: Argument -> IO Argument
        goArgument arg@(ArTau attr term') = intact term' arg (ArTau attr) <$> goExpr done term'

salvaged :: ReduceContext -> Expression -> IO Expression
salvaged ctx whole = supervised quiet (finished quiet whole) `catch` abandoned
  where
    quiet :: ReduceContext
    quiet = silenced dontSaveEval ctx
    abandoned :: ReduceException -> IO Expression
    abandoned _ = spelled ctx._sides whole

finished :: ReduceContext -> Expression -> IO Expression
finished ctx named' = do
  whole <- spelled ctx._sides named'
  if not ctx._engine._cheats || ready ctx._engine whole
    then pure whole
    else do
      unless (bottomless whole) (forM_ ctx._facts (\(Facts _ _ _ _ _ empties) -> respelled empties))
      (\(normal, _, _) -> normal)
        <$> reducing
          Nothing
          [dispatch ctx._engine]
          whole
          ((whole, Nothing) :| [])
          (eager ctx){_locator = ExRoot, _saveStep = dontSaveStep}
  where
    respelled :: Voids -> IO ()
    respelled empties =
      revealed empties (nameIn ctx._universe) named'
        >>= spelledBy (revealed empties (nameIn ctx._universe)) ctx._sides
        >>= unprinted empties
        >>= mapM_ (uncurry (holding ctx empties))

primed :: Expression -> ReduceContext -> IO Expression
primed term ctx
  | firing term = ripened ctx term
  | otherwise = pure term
  where
    firing :: Expression -> Bool
    firing (ExFormation bds) = any isLambda bds
    firing (ExDispatch inner _) = firing inner
    firing _ = False

eager :: ReduceContext -> ReduceContext
eager ctx = ctx{_engine = ctx._engine{_cheats = False}}

universed :: Expression -> ReduceContext -> IO ReduceContext
universed _ ctx@ReduceContext{_universe = Just _} = pure ctx
universed univ ctx = do
  effacing ctx [] [univ]
  (normal, _, _) <-
    normalized
      univ
      ((univ, Nothing) :| [])
      (eager ctx){_locator = ExRoot, _maxNodes = Nothing, _saveStep = dontSaveStep}
  effacing ctx [] [normal]
  forM_ ctx._facts (\(Facts _ _ _ _ _ empties) -> imprinted empties normal)
  ctx._saveEval (EvWorld normal)
  pure ctx{_universe = Just normal, _world = world (templates ctx._symbolic) normal}

insideUniverse ::
  Expression -> Expression -> ReduceContext -> IO (Expression, ReduceContext, Maybe Expression)
insideUniverse expr univ ctx = case univ of
  ExFormation bds -> do
    attr <- lodging ctx
    let aiming = ctx{_locator = ExDispatch ExRoot attr}
        synthetic = ExFormation (BiTau attr expr : bds)
    (normal, _, raiser) <-
      reducing Nothing [dispatch ctx._engine] expr ((synthetic, Nothing) :| []) (eager aiming)
    pure (ExFormation (BiTau attr normal : bds), aiming{_universe = extended attr normal}, raiser)
  _ -> throwIO (userError "Can't reduce an expression inside a universe which is not a formation")
  where
    extended :: Attribute -> Expression -> Maybe Expression
    extended attr normal = case ctx._universe of
      Just (ExFormation bds) -> Just (ExFormation (BiTau attr normal : bds))
      _ -> Nothing

lodging :: ReduceContext -> IO Attribute
lodging ReduceContext{_buildTerm = buildTerm} = do
  (TeAttribute attr) <- buildTerm "random-tau" [] substEmpty
  pure attr

opening :: Judgment -> ReduceContext -> IO ReduceContext
opening judgment ctx
  | ctx._opened == Just (ctx._nesting, judgment, ctx._site) = pure ctx{_judgment = judgment}
  | otherwise = do
      ctx._saveEval (EvStarted ctx._nesting judgment ctx._site)
      pure
        ctx
          { _judgment = judgment
          , _nesting = ctx._nesting + 1
          , _opened = Just (ctx._nesting + 1, judgment, ctx._site)
          }

settled :: Expression -> Expression -> State -> ReduceContext -> IO (Expression, State)
settled term univ state ctx = do
  (normal, _, raiser) <- resolvingWith state._raiser term ((univ, Nothing) :| []) ctx
  ((morphed, _), state') <- morph' (normal, (univ, Nothing) :| []) univ state{_raiser = raiser} ctx
  pure (morphed, state')

held :: (T.Text -> Maybe Expression) -> [Expression] -> Expression -> Bool
held look = held' (parts look) look

held' ::
  (Expression -> [Expression]) -> (T.Text -> Maybe Expression) -> [Expression] -> Expression -> Bool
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
lending expr ctx
  | ctx._acyclic = do
      look <- resolver ctx._sides
      pure
        ctx
          { _lent =
              ctx._lent
                ++ [ before
                   | before@(ExFormation bds) <- ctx._entered
                   , isJust (sited ctx._symbolic bds)
                   , before `notElem` ctx._lent
                   , any (held look (unread ctx._symbolic bds)) (peeled expr : taken (peeled expr))
                   ]
          }
  | otherwise = pure ctx
  where
    taken :: Expression -> [Expression]
    taken (ExDispatch (ExFormation bds) attr) = [peeled body | BiTau attr' body <- bds, attr' == attr]
    taken _ = []
    peeled :: Expression -> Expression
    peeled (ExApplication inner (ArTau AtRho _)) = peeled inner
    peeled term = term

morphing :: Expression -> ReduceContext -> Expression -> State -> IO (Expression, State)
morphing univ ctx expr state = do
  (universe, aiming, raiser) <- insideUniverse expr univ =<< lending expr ctx
  normal <- locatedExpression aiming._locator universe
  unparked $ do
    opened <- opening Morphing =<< universed universe aiming
    ((lazy, _), state') <-
      morph'
        (normal, (universe, Nothing) :| [])
        universe
        state{_copies = [], _raiser = if expr == ExTermination then state._raiser else raiser}
        opened
    morphed <- ripened opened lazy
    recurring morphed state'{_copies = state._copies ++ state'._copies} opened
  where
    recurring :: Expression -> State -> ReduceContext -> IO (Expression, State)
    recurring term@(ExFormation bds) state' opened
      | opened._acyclic && boxed bds = do
          echoed term opened >>= mapM_ (passing opened term)
          again <- echoed term opened{_maxLoops = 0}
          pure (term, if isNothing again then state' else state'{_copies = state'._copies ++ [term]})
    recurring term state' _ = pure (term, state')

carried :: State -> ReduceContext -> (State, ReduceContext)
carried state ctx =
  (state{_copies = []}, if ctx._acyclic then ctx{_entered = state._copies ++ ctx._entered} else ctx)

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
  ((morphed, _), state') <-
    morph'' (ctx._judgment /= Morphing) (expr, (univ, Nothing) :| []) univ state ctx
  pure (morphed, state')
