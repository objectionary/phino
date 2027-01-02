{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module Deps where

import AST
import Bytes (btsSize, btsToNum)
import Control.Applicative ((<|>))
import Control.Exception (evaluate, mask_)
import Control.Monad (foldM, guard, mfilter, unless, when, zipWithM)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict
  ( StateT
  , evalState
  , get
  , gets
  , modify
  , modify'
  , put
  , runStateT
  )
import qualified Control.Monad.Trans.State.Strict as Strict
import Data.Bifunctor (bimap, first, second)
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Lazy as L
import Data.Char (isAlphaNum, isSpace)
import Data.Either (lefts, rights)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.IntMap.Strict as IntMap
import Data.List (intercalate, sort, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, listToMaybe, mapMaybe, maybeToList)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8)
import Data.Time (ZonedTime, defaultTimeLocale, formatTime)
import Data.Word (Word64)
import Files (overwrite)
import Forks (Refusal (..), Side (..))
import GHC.Clock (getMonotonicTime)
import GHC.Stats
  ( GCDetails (gcdetails_live_bytes)
  , RTSStats (gc, max_mem_in_use_bytes)
  , getRTSStats
  , getRTSStatsEnabled
  )
import Logger (LogLevel (DEBUG), logDebug, logInfo, logging)
import Matcher
import Printer (printAttribute, printBinding, printFunction)
import System.Directory (createDirectoryIfMissing)
import System.FilePath
import System.IO (Handle, Newline (CRLF, LF), hPutStrLn, nativeNewline)
import Text.Printf (printf)
import XMIR (escapeXML, escapeXMLText)
import Yaml (ExtraArgument)

data Term
  = TeExpression Expression
  | TeAttribute Attribute
  | TeBytes Bytes
  | TeBindings [Binding]

type BuildTermMethod = [ExtraArgument] -> Subst -> IO Term

data State = State
  { _manufactured :: Maybe Int
  , _stuck :: Maybe T.Text
  , _copies :: [Expression]
  , _raiser :: Maybe Expression
  , _raisers :: Map.Map T.Text Expression
  }

type BuildTermMethodS = [ExtraArgument] -> Subst -> IO (Term, State)

type BuildTermFunc = String -> BuildTermMethod

type SaveStepFunc = Expression -> IO ()

saveStep :: Maybe FilePath -> String -> (Expression -> IO String) -> Int -> SaveStepFunc
saveStep Nothing _ _ _ _ = pure ()
saveStep (Just dir) ext render step expr = do
  createDirectoryIfMissing True dir
  let path = dir </> printf "%05d.%s" step ext
  content <- render expr
  overwrite path content
  logDebug (printf "Saved step '%d' to '%s'" step path)

dontSaveStep :: SaveStepFunc
dontSaveStep = saveStep Nothing "" (\_ -> pure "") 0

type SaveMadeFunc = Expression -> Expression -> IO ()

dontSaveMade :: SaveMadeFunc
dontSaveMade _ _ = pure ()

data Judgment
  = Normalization
  | Morphing
  | Dataization
  | Evaluation
  | Contextualization
  deriving (Eq, Show)

letter :: Judgment -> String
letter Normalization = "𝒩"
letter Morphing = "𝕄"
letter Dataization = "𝔻"
letter Evaluation = "𝔼"
letter Contextualization = "𝒞"

opened :: Judgment -> String
opened Normalization = "normalize"
opened Morphing = "morph"
opened Dataization = "dataize"
opened Evaluation = "evaluate"
opened Contextualization = "contextualize"

data Duration = Duration
  { _given :: String
  , _span :: Double
  }
  deriving (Eq, Show)

refused :: Refusal -> String
refused refusal = case refusal of
  Unnamed -> "the join names no otherwise"
  Unformed side -> printf "the %s side is no formation" (handed side)
  Holding side AtLambda -> printf "the %s side is an atom" (handed side)
  Holding side AtDelta -> printf "the %s side is a datum" (handed side)
  Holding side attr -> printf "the %s side has %s" (handed side) (printAttribute attr)
  Unripe Lefthand path -> printf "%s is void on the left and attached on the right" (pathway path)
  Unripe Righthand path -> printf "%s is void on the right and attached on the left" (pathway path)
  Torn Lefthand path -> printf "%s is both void and attached on the left" (pathway path)
  Torn Righthand path -> printf "%s is both void and attached on the right" (pathway path)
  where
    handed :: Side -> String
    handed Lefthand = "left"
    handed Righthand = "right"

pathway :: [Attribute] -> String
pathway = drop 1 . dotted

dotted :: [Attribute] -> String
dotted = concatMap (('.' :) . printAttribute)

lodged :: [Attribute] -> Expression -> Maybe Binding
lodged [attr] (ExFormation bds) = listToMaybe [bd | bd <- bds, attributeFromBinding bd == Just attr]
lodged (attr : path) (ExFormation bds) = listToMaybe [inner | BiTau attr' inner <- bds, attr' == attr] >>= lodged path
lodged _ _ = Nothing

data Evaluation
  = EvRun Judgment T.Text
  | EvFiring Int T.Text Judgment Expression
  | EvStarted Int Judgment Expression
  | EvDelta Int Bytes
  | EvManufactured Int Int
  | EvBoxed Int Expression
  | EvShared Int Expression Expression
  | EvUndressed Int Expression
  | EvLooped Int Judgment Expression Expression (Maybe (Int, Expression))
  | EvPassed Int Judgment Expression Expression Expression (Maybe Expression)
  | EvStuck Int T.Text Judgment Expression
  | EvOpaque Int Int Judgment Expression
  | EvStall Int T.Text
  | EvStuckOn Int T.Text
  | EvStarved Int Int Judgment Expression
  | EvTimeout Int Duration Judgment Expression
  | EvSpent Int Int Judgment Expression
  | EvExceeded Int Int Judgment Expression
  | EvOversized Int Int Judgment Expression
  | EvBlown Int Int Judgment Expression
  | EvData Int T.Text Expression (Either Int Bytes)
  | EvTerm Int T.Text Judgment Expression Expression
  | EvBound Int Expression Expression
  | EvReshaped Int T.Text T.Text Expression Expression
  | EvSymbolized Int Int Bytes
  | EvCast Int T.Text Expression Expression Expression
  | EvMinted Int Int [Either Int Bytes]
  | EvDeferred Int Int Judgment Expression (Maybe Expression) Expression
  | EvApplied Int Judgment Expression Expression Expression
  | EvBuilt Int Expression
  | EvAnswer Int Expression
  | EvMorphed Int Expression
  | EvNormalized Int Expression Expression
  | EvFed Int Int Expression
  | EvOpaqued Int Int Expression
  | EvJoined
      Int
      (Either T.Text Expression)
      (Either Int Bytes)
      Int
      (Int, Int)
      (Maybe Int)
      (Maybe Expression)
  | EvGuarded
      Int
      (Either T.Text Expression)
      (Expression, Expression)
      (Expression, Expression)
      Side
      (Maybe Expression)
  | EvAssumed Int (Expression, Expression) (Expression, Expression)
  | EvDiverged Int (Expression, Expression) (Expression, Expression) [Attribute] Refusal
  | EvIncomplete Int Attribute Attribute
  | EvUnripe Int (Expression, Expression) (Expression, Expression) Side [Attribute]
  | EvFabricated
      Int
      (Expression, Expression)
      (Expression, Expression)
      [(Expression, Expression)]
      Expression
  | EvTaken Int Expression
  | EvRemembered Int Expression Expression
  | EvMemoized Int Expression Expression
  | EvEvaluated Int Expression Expression
  | EvRecalled Int Expression Expression
  | EvRenamed Int (Maybe Expression) Expression (Maybe Expression) [(Int, Int)]
  | EvEmptied Int Expression Expression
  | EvHeld Expression Expression
  | EvDispatched
  | EvParented
  | EvWorld Expression
  | EvHeader Header Expression Expression

data Header = Header String (Maybe String) ZonedTime [String] World (Maybe (FilePath, Int))

data World = World (Maybe FilePath) Int Int Int Int

type SaveEvalFunc = Evaluation -> IO ()

type DraftEvalFunc = Evaluation -> IO (IO ())

committed :: DraftEvalFunc -> SaveEvalFunc
committed draft report = draft report >>= mask_

resited :: Expression -> Expression -> Evaluation -> Evaluation
resited from to = record
  where
    record :: Evaluation -> Evaluation
    record (EvFiring depth key judgment site) = EvFiring depth key judgment (moved site)
    record (EvStarted depth judgment site) = EvStarted depth judgment (moved site)
    record (EvLooped depth judgment self site answered) = EvLooped depth judgment self (moved site) answered
    record (EvPassed depth judgment self site term call) = EvPassed depth judgment self (moved site) term call
    record (EvStarved depth limit judgment site) = EvStarved depth limit judgment (moved site)
    record (EvTimeout depth limit judgment site) = EvTimeout depth limit judgment (moved site)
    record (EvSpent depth limit judgment site) = EvSpent depth limit judgment (moved site)
    record (EvExceeded depth limit judgment site) = EvExceeded depth limit judgment (moved site)
    record (EvOversized depth limit judgment site) = EvOversized depth limit judgment (moved site)
    record (EvBlown depth limit judgment site) = EvBlown depth limit judgment (moved site)
    record (EvDeferred depth sym judgment copy call site) = EvDeferred depth sym judgment copy call (moved site)
    record (EvApplied depth judgment call object site) = EvApplied depth judgment call object (moved site)
    record other = other
    moved :: Expression -> Expression
    moved site
      | site == from = to
      | otherwise = site

ieee :: Bytes -> Maybe String
ieee bytes
  | btsSize bytes == 8 = Just (show (btsToNum bytes))
  | otherwise = Nothing

tier :: Evaluation -> Int
tier EvRun{} = 0
tier (EvFiring depth _ _ _) = depth
tier (EvStarted depth _ _) = depth
tier (EvDelta depth _) = depth
tier (EvManufactured depth _) = depth
tier (EvBoxed depth _) = depth
tier (EvShared depth _ _) = depth
tier (EvUndressed depth _) = depth
tier (EvLooped depth _ _ _ _) = depth
tier (EvPassed depth _ _ _ _ _) = depth
tier (EvStuck depth _ _ _) = depth
tier (EvOpaque depth _ _ _) = depth
tier (EvStall depth _) = depth
tier (EvStuckOn depth _) = depth
tier (EvStarved depth _ _ _) = depth
tier (EvTimeout depth _ _ _) = depth
tier (EvSpent depth _ _ _) = depth
tier (EvExceeded depth _ _ _) = depth
tier (EvOversized depth _ _ _) = depth
tier (EvBlown depth _ _ _) = depth
tier (EvData depth _ _ _) = depth
tier (EvTerm depth _ _ _ _) = depth
tier (EvBound depth _ _) = depth
tier (EvReshaped depth _ _ _ _) = depth
tier (EvSymbolized depth _ _) = depth
tier (EvCast depth _ _ _ _) = depth
tier (EvMinted depth _ _) = depth
tier (EvDeferred depth _ _ _ _ _) = depth
tier (EvApplied depth _ _ _ _) = depth
tier (EvBuilt depth _) = depth
tier (EvAnswer depth _) = depth
tier (EvMorphed depth _) = depth
tier (EvNormalized depth _ _) = depth
tier (EvFed depth _ _) = depth
tier (EvOpaqued depth _ _) = depth
tier (EvJoined depth _ _ _ _ _ _) = depth
tier (EvGuarded depth _ _ _ _ _) = depth
tier (EvAssumed depth _ _) = depth
tier (EvDiverged depth _ _ _ _) = depth
tier (EvIncomplete depth _ _) = depth
tier (EvUnripe depth _ _ _ _) = depth
tier (EvFabricated depth _ _ _ _) = depth
tier (EvTaken depth _) = depth
tier (EvRemembered depth _ _) = depth
tier (EvMemoized depth _ _) = depth
tier (EvEvaluated depth _ _) = depth
tier (EvRecalled depth _ _) = depth
tier (EvRenamed depth _ _ _ _) = depth
tier (EvEmptied depth _ _) = depth
tier EvHeld{} = maxBound
tier EvDispatched = maxBound
tier EvParented = maxBound
tier EvWorld{} = maxBound
tier EvHeader{} = 0

type Named a = Map.Map Int [(Expression, a)]

type Stated = Named [(Expression, (T.Text, Maybe T.Text, Maybe T.Text))]

namedLookup :: Expression -> Named a -> Maybe a
namedLookup term names = lookup term (Map.findWithDefault [] (hashExpression term) names)

namedInsert :: forall a. Expression -> a -> Named a -> Named a
namedInsert term naming = Map.alter renamed (hashExpression term)
  where
    renamed :: Maybe [(Expression, a)] -> Maybe [(Expression, a)]
    renamed entries = Just ((term, naming) : filter ((/= term) . fst) (fromMaybe [] entries))

namedDelete :: Expression -> Named a -> Named a
namedDelete term = Map.adjust (filter ((/= term) . fst)) (hashExpression term)

namedWithout :: Expression -> Named a -> Named a
namedWithout part names = Map.mapMaybe kept (evalState (traverse (mapM tested) names) IntMap.empty)
  where
    kept :: [(Expression, Maybe a)] -> Maybe [(Expression, a)]
    kept entries = case [(term, naming) | (term, Just naming) <- entries] of
      [] -> Nothing
      left -> Just left
    tested :: (Expression, a) -> Strict.State (IntMap.IntMap [(Expression, Bool)]) (Expression, Maybe a)
    tested (term, naming) = (\holds -> (term, if holds then Nothing else Just naming)) <$> holding part term

holding :: Expression -> Expression -> Strict.State (IntMap.IntMap [(Expression, Bool)]) Bool
holding part term
  | bottomless term = pure False
  | term == part = pure True
  | otherwise =
      gets (lookup term . IntMap.findWithDefault [] (hashExpression term))
        >>= maybe
          ( inside term >>= \holds -> holds <$ modify' (IntMap.insertWith (++) (hashExpression term) [(term, holds)])
          )
          pure
  where
    inside :: Expression -> Strict.State (IntMap.IntMap [(Expression, Bool)]) Bool
    inside (ExFormation bds) = or <$> mapM (holding part) [body | BiTau _ body <- bds]
    inside (ExApplication inner (ArTau _ arg)) = (||) <$> holding part inner <*> holding part arg
    inside (ExDispatch inner _) = holding part inner
    inside _ = pure False

statedWithout :: Expression -> Stated -> Stated
statedWithout part facts = evalState (traverse (mapM faded) facts) IntMap.empty
  where
    faded ::
      (Expression, [(Expression, (T.Text, Maybe T.Text, Maybe T.Text))]) ->
      Strict.State
        (IntMap.IntMap [(Expression, Bool)])
        (Expression, [(Expression, (T.Text, Maybe T.Text, Maybe T.Text))])
    faded (object, entries) = (object,) <$> mapM entry entries
    entry ::
      (Expression, (T.Text, Maybe T.Text, Maybe T.Text)) ->
      Strict.State (IntMap.IntMap [(Expression, Bool)]) (Expression, (T.Text, Maybe T.Text, Maybe T.Text))
    entry (source, (naming, spelling, stem)) =
      (\holds -> (source, (naming, if holds then mfilter (kept source) spelling else spelling, stem)))
        <$> holding part source
    kept :: Expression -> T.Text -> Bool
    kept ExApplication{} _ = False
    kept _ spelling = onlyName spelling

onlyName :: T.Text -> Bool
onlyName spelling =
  not (fragment `T.isPrefixOf` spelling)
    && T.all (\char -> not (isSpace char || char `elem` ("()⟦⟧,↦" :: String))) spelling

namedFormation :: Expression -> a -> Named a -> Named a
namedFormation term naming names
  | nameable term = namedInsert term naming names
  | otherwise = names

nameable :: Expression -> Bool
nameable (ExFormation bds) = all ((`notElem` [Just AtLambda, Just AtDelta]) . attributeFromBinding) bds
nameable _ = False

type Shortening = Strict.State (IntMap.IntMap [(Expression, Expression)])

abbreviated :: Named Expression -> Expression -> Expression
abbreviated names term
  | Map.null names = term
  | otherwise = substituted (`namedLookup` names) term

substituted :: (Expression -> Maybe Expression) -> Expression -> Expression
substituted chosen term = evalState (shortened chosen term) IntMap.empty

substitutedAll :: (Expression -> Maybe Expression) -> [Expression] -> [Expression]
substitutedAll chosen terms = evalState (mapM (shortened chosen) terms) IntMap.empty

lettered :: Named Expression -> Named Expression -> Expression -> Expression
lettered names voids term
  | Map.null names = term
  | otherwise = fromMaybe (letteredInside names voids term) (namedLookup term names)

letteredInside :: Named Expression -> Named Expression -> Expression -> Expression
letteredInside names voids term
  | Map.null names = term
  | otherwise = case versioned voids term of
      ExFormation bds -> ExFormation (map binding bds)
      ExApplication expr (ArTau attr arg) -> ExApplication (lettered names voids expr) (ArTau attr (lettered names voids arg))
      ExDispatch expr attr -> ExDispatch (lettered names voids expr) attr
      other -> other
  where
    binding :: Binding -> Binding
    binding (BiTau attr expr) = BiTau attr (lettered names voids expr)
    binding bd = bd

versioned :: Named Expression -> Expression -> Expression
versioned voids term
  | Map.null voids = term
  | otherwise = fromMaybe term (namedLookup term voids)

defined :: Named Expression -> Expression -> Bool
defined names version = and [isJust (namedLookup part names) | part <- parts version, unfilled part]
  where
    parts :: Expression -> [Expression]
    parts (ExFormation bds) = [body | BiTau _ body <- bds]
    parts (ExApplication _ (ArTau _ arg)) = [arg]
    parts _ = []

founded :: Named Expression -> Expression -> Bool
founded names (ExApplication inner _) = founded names inner
founded names term = not (unfilled term) || isJust (namedLookup term names)

shortened :: (Expression -> Maybe Expression) -> Expression -> Shortening Expression
shortened chosen term = case chosen term of
  Just name -> pure name
  Nothing ->
    gets (lookup term . IntMap.findWithDefault [] (hashExpression term))
      >>= maybe
        ( shortenedInside chosen term >>= \made -> made <$ modify' (IntMap.insertWith (++) (hashExpression term) [(term, made)])
        )
        pure

shortenedInside :: (Expression -> Maybe Expression) -> Expression -> Shortening Expression
shortenedInside chosen term@(ExFormation bds) = intact bds term ExFormation <$> mapM binding bds
  where
    binding :: Binding -> Shortening Binding
    binding bd@(BiTau attr expr) = intact expr bd (BiTau attr) <$> shortened chosen expr
    binding bd = pure bd
shortenedInside chosen term@(ExApplication expr arg@(ArTau attr inner)) =
  intact (expr, arg) term (uncurry ExApplication)
    <$> ((,) <$> shortened chosen expr <*> (intact inner arg (ArTau attr) <$> shortened chosen inner))
shortenedInside chosen term@(ExDispatch expr attr) = intact expr term (`ExDispatch` attr) <$> shortened chosen expr
shortenedInside _ term = pure term

sized :: Int -> String
sized bytes =
  fromMaybe
    (show bytes)
    ( listToMaybe
        [ printf "%d%c" (div bytes scale) unit
        | (unit, scale) <- reverse (zip "KMGT" (iterate (* 1024) 1024))
        , mod bytes scale == 0
        ]
    )

dispatched :: Expression -> ([Attribute], Expression)
dispatched (ExDispatch term attr)
  | (attrs, call@(ExApplication _ _)) <- dispatched term = (attrs ++ [attr], call)
dispatched term = ([], term)

data Protocol = Protocol
  { _fired :: Int
  , _named :: Named T.Text
  , _open :: [(Int, Int)]
  , _begun :: Bool
  , _made :: Named Expression
  , _counted :: Map.Map Int Int
  , _built :: Map.Map Int Int
  , _deltas :: Map.Map Int Int
  , _found :: Maybe (Either Int Bytes, String)
  , _blocks :: [(Int, Maybe (Judgment, String), String, Bool)]
  , _answered :: [(Int, Expression, String)]
  , _unwritten :: Map.Map Int (Named Expression)
  , _stated :: Stated
  , _spelt :: Map.Map Int (Map.Map Bytes String)
  , _lambdas :: Map.Map Int T.Text
  , _emptied :: Named Expression
  }

emptyProtocol :: Protocol
emptyProtocol =
  Protocol
    0
    Map.empty
    []
    False
    Map.empty
    Map.empty
    Map.empty
    Map.empty
    Nothing
    []
    []
    Map.empty
    Map.empty
    Map.empty
    Map.empty
    Map.empty

data Nesting = Nesting
  { _fires :: Int
  , _openedAt :: [(Int, Int)]
  , _closing :: [(Int, String)]
  , _objects :: Named Expression
  , _inscribed :: Named T.Text
  , _numbered :: Map.Map Int Int
  , _parts :: Map.Map Int Int
  , _datums :: Map.Map Int Int
  , _held :: Maybe (Either Int Bytes, String)
  , _heads :: [(Int, (Judgment, Expression))]
  , _pending :: [(Int, Judgment, Expression)]
  , _sources :: [(Int, Expression, String)]
  , _world :: Map.Map Attribute Expression
  , _shapes :: Map.Map [Maybe Attribute] [(Expression, [Binding])]
  , _opaque :: Int
  , _unmarked :: Map.Map Int (Named Expression)
  , _attested :: Stated
  , _statistics :: Statistics
  , _vacant :: Named Expression
  }

data Statistics = Statistics
  { _lambdaCounts :: !(Map.Map T.Text Int)
  , _formationCount :: !Int
  , _applicationCount :: !Int
  , _dispatchCount :: !Int
  , _loopCount :: !Int
  }

emptyStatistics :: Statistics
emptyStatistics = Statistics Map.empty 0 0 0 0

tallied :: Evaluation -> Statistics -> Statistics
tallied (EvFiring _ key _ _) statistics = statistics{_lambdaCounts = Map.insertWith (+) key 1 statistics._lambdaCounts}
tallied EvApplied{} statistics =
  statistics
    { _formationCount = statistics._formationCount + 1
    , _applicationCount = statistics._applicationCount + 1
    }
tallied EvParented statistics = statistics{_formationCount = statistics._formationCount + 1}
tallied EvDispatched statistics = statistics{_dispatchCount = statistics._dispatchCount + 1}
tallied EvLooped{} statistics = statistics{_loopCount = statistics._loopCount + 1}
tallied _ statistics = statistics

type Naming = StateT (Nesting, [String]) IO

emptyNesting :: Nesting
emptyNesting =
  Nesting
    0
    []
    []
    Map.empty
    Map.empty
    Map.empty
    Map.empty
    Map.empty
    Nothing
    []
    []
    []
    Map.empty
    Map.empty
    0
    Map.empty
    Map.empty
    emptyStatistics
    Map.empty

stated :: Expression -> Expression -> String -> String -> Maybe String -> Stated -> Stated
stated object source left right stem facts =
  packed `seq` namedInsert object ((source, packed) : fromMaybe [] (namedLookup object facts)) facts
  where
    packed :: (T.Text, Maybe T.Text, Maybe T.Text)
    packed = (((,,) $! T.pack left) $! (Just $! T.pack right)) $! headed
    headed :: Maybe T.Text
    headed = case stem of
      Just naming | onlyName (T.pack naming) -> Just $! T.pack naming
      _ -> Nothing

statement :: Expression -> Expression -> Stated -> Maybe (String, Maybe String, Maybe String)
statement object source facts =
  (\(naming, spelling, stem) -> (T.unpack naming, fmap T.unpack spelling, fmap T.unpack stem))
    <$> (namedLookup object facts >>= lookup source)

data MinutesFormat = MinutesFormat
  { _minutesLine :: String -> String
  , _minutesStamp :: String -> String
  }

textMinutes :: MinutesFormat
textMinutes = MinutesFormat id (printf "  # %s")

draftEval ::
  Handle ->
  IORef Protocol ->
  (Expression -> IO String) ->
  (Expression -> IO String) ->
  Maybe Profile ->
  DraftEvalFunc
draftEval = draftEvalWith textMinutes

draftEvalWith ::
  MinutesFormat ->
  Handle ->
  IORef Protocol ->
  (Expression -> IO String) ->
  (Expression -> IO String) ->
  Maybe Profile ->
  DraftEvalFunc
draftEvalWith format handle cursor printed printed' profile report = do
  (protocol, made) <-
    fmap (first (forgotten report) . headed)
      . written (tier report) report
      . beside (tier report) report
      . outer (tier report)
      =<< readIORef cursor
  silent <- protocol `seq` evaluate (null made)
  text <-
    L.intercalate (B.toLazyByteString ending)
      <$> mapM (encoded . pure . B.stringUtf8 . format._minutesLine) made
  pure $ do
    writeIORef cursor protocol
    unless silent (saved text . maybe "" format._minutesStamp =<< timed protocol)
  where
    timed :: Protocol -> IO (Maybe String)
    timed protocol = case report of
      EvHeader{} -> pure Nothing
      _ -> traverse (\watch -> stamped watch (tier report) protocol._fired) profile
    forgotten :: Evaluation -> Protocol -> Protocol
    forgotten EvBound{} protocol = protocol
    forgotten EvDelta{} protocol = protocol
    forgotten EvManufactured{} protocol = protocol
    forgotten EvHeld{} protocol = protocol
    forgotten EvDispatched protocol = protocol
    forgotten EvParented protocol = protocol
    forgotten EvWorld{} protocol = protocol
    forgotten _ protocol = protocol{_found = Nothing}
    beside :: Int -> Evaluation -> Protocol -> Protocol
    beside _ EvStarted{} protocol = protocol
    beside _ EvMinted{} protocol = protocol
    beside _ EvBound{} protocol = protocol
    beside at _ protocol = protocol{_blocks = dropWhile (\(level, _, _, _) -> level >= at) protocol._blocks}
    headed :: (Protocol, Maybe String) -> (Protocol, [String])
    headed (protocol, Nothing) = (protocol, [])
    headed (protocol, Just line) =
      ( protocol
          { _blocks = [(level, heading, opening, True) | (level, heading, opening, _) <- protocol._blocks]
          }
      , [opening | (_, _, opening, False) <- reverse protocol._blocks] ++ lines line
      )
    render :: Expression -> IO String
    render term = do
      protocol <- readIORef cursor
      printed (lettered protocol._made protocol._emptied term)
    located :: Protocol -> Expression -> IO String
    located protocol site = case [naming | (_, built, naming) <- protocol._answered, built == site] of
      naming : _ -> pure naming
      [] -> salted (held protocol) site
    context :: Protocol -> Judgment -> Expression -> IO [String]
    context protocol judgment site = do
      locator <- located protocol site
      let said = printf "%s(%s)" (letter judgment) locator
      pure
        [printf "%s(%s)" (letter judgment) (owned protocol site locator) | innermost protocol /= Just said]
    innermost :: Protocol -> Maybe String
    innermost protocol = case protocol._blocks of
      (_, heading, _, _) : _ -> snd <$> heading
      [] -> Nothing
    remarked :: String -> [String] -> String
    remarked line [] = line
    remarked line remarks = printf "%s  # %s" line (intercalate ", " remarks)
    salted :: Named Expression -> Expression -> IO String
    salted unwritten term = do
      protocol <- readIORef cursor
      printed' (lettered protocol._made protocol._emptied (abbreviated unwritten term))
    saved :: L.ByteString -> String -> IO ()
    saved text remark = do
      B.hPutBuilder handle (B.lazyByteString text <> B.stringUtf8 remark <> ending)
      enabled <- logging DEBUG
      when
        enabled
        ( mapM_
            (logDebug . printf "Saved one line of the protocol: %s" . dropWhile (== ' '))
            (lines (T.unpack (decodeUtf8 (L.toStrict text)) ++ remark))
        )
    stating ::
      Int -> String -> String -> Expression -> Expression -> Protocol -> IO (Protocol, Maybe String)
    stating at word arrow object source = stating' at word arrow object source []
    stating' ::
      Int ->
      String ->
      String ->
      Expression ->
      Expression ->
      [String] ->
      Protocol ->
      IO (Protocol, Maybe String)
    stating' at word arrow object source remarks protocol = do
      origin <- render source
      stem <- case source of
        ExApplication inner _ -> Just <$> render inner
        _ -> pure Nothing
      case namedLookup object protocol._made of
        Just _ -> do
          known <- render object
          pure
            ( protocol{_stated = stated object source known origin stem protocol._stated}
            , Just (indented at (remarked (printf "%s %s %s %s" word known arrow origin) remarks))
            )
        Nothing -> do
          let (index, counted) = numbered protocol
              naming :: String
              naming = printf "%s·%d" (labelled protocol answer) index
          body <- printed (letteredInside protocol._made protocol._emptied object)
          pure
            ( counted
                { _made = namedInsert object (alias (opener protocol) index) counted._made
                , _stated = stated object source naming origin stem counted._stated
                }
            , Just (indented at (remarked (printf "%s %s %s %s" word naming arrow origin) (body : remarks)))
            )
    written :: Int -> Evaluation -> Protocol -> IO (Protocol, Maybe String)
    written at event protocol = case event of
      EvRun judgment locator -> writeRun judgment locator
      EvFiring depth key judgment site -> writeFiring depth key judgment site
      EvStarted _ judgment site -> writeStarted judgment site
      EvDelta _ bytes -> writeDelta bytes
      EvManufactured _ symbol -> writeManufactured symbol
      EvBoxed _ term -> taking at "boxed" term protocol
      EvShared _ name term -> writeShared name term
      EvUndressed _ term -> taking at "undressed" term protocol
      EvLooped _ judgment self site answered -> writeLooped judgment self site answered
      EvPassed _ judgment self site term call -> writePassed judgment self site term call
      EvStuck _ key judgment self -> writeStuck key judgment self
      EvOpaque _ symbol judgment self -> writeOpaque symbol judgment self
      EvStall _ key -> pure (protocol, Just (indented at (printf "stall %s" (T.unpack key))))
      EvStuckOn _ key -> pure (protocol, Just (indented at (printf "stuck %s" (T.unpack key))))
      EvStarved _ limit judgment site -> limited "starved" (show limit) judgment site
      EvTimeout _ limit judgment site -> limited "timeout" limit._given judgment site
      EvSpent _ limit judgment site -> limited "spent" (show limit) judgment site
      EvExceeded _ limit judgment site -> limited "exceeded" (show limit) judgment site
      EvOversized _ limit judgment site -> limited "oversized" (show limit) judgment site
      EvBlown _ limit judgment site -> limited "blown" (sized limit) judgment site
      EvData _ spelling operand value -> writeData spelling operand value
      EvTerm _ spelling judgment operand term -> writeTerm spelling judgment operand term
      EvBound _ meta term -> writeBound meta term
      EvReshaped _ spelling block source term -> writeReshaped spelling block source term
      EvSymbolized _ symbol bytes -> writeSymbolized symbol bytes
      EvCast _ spelling source model term -> writeCast spelling source model term
      EvMinted{} -> pure (protocol, Nothing)
      EvDeferred _ symbol judgment copy call site -> writeDeferred symbol judgment copy call site
      EvApplied _ judgment call object site -> writeApplied judgment call object site
      EvBuilt depth term -> writeBuilt depth term
      EvAnswer _ term -> writeAnswer term
      EvMorphed _ term -> concluding at "morphed" term protocol
      EvNormalized _ source term -> writeNormalized source term
      EvFed _ symbol term -> writeFed symbol term
      EvOpaqued _ symbol term -> writeOpaqued symbol term
      EvJoined _ condition _ symbol pair bottom raised -> writeJoined condition symbol pair bottom raised
      EvGuarded _ condition left right side raised -> writeGuarded condition left right side raised
      EvAssumed _ symbol kept -> writeAssumed symbol kept
      EvDiverged _ left right path refusal -> writeDiverged left right path refusal
      EvIncomplete _ branch attr ->
        pure
          ( protocol
          , Just
              ( indented
                  at
                  (printf "incomplete %s  # void search for argument %s" (printAttribute branch) (printAttribute attr))
              )
          )
      EvUnripe _ left right side path -> writeUnripe left right side path
      EvFabricated _ left right names term -> writeFabricated left right names term
      EvTaken _ term -> writeTaken term
      EvRemembered _ object source -> stating at "remembered" "≡" object source protocol
      EvMemoized _ form reply -> stating at "memoized" "⇛" form reply protocol
      EvEvaluated _ form reply -> writeEvaluated form reply
      EvRecalled _ term reply -> writeRecalled term reply
      EvRenamed _ form reply source pairs -> writeRenamed form reply source pairs
      EvEmptied _ name source -> writeEmptied name source
      EvHeld holder version -> writeHeld holder version
      EvDispatched -> pure (protocol, Nothing)
      EvParented -> pure (protocol, Nothing)
      EvWorld world -> pure (protocol{_made = namedInsert world ExRoot protocol._made}, Nothing)
      EvHeader header locator expression -> writeHeader header locator expression
      where
        limited :: String -> String -> Judgment -> Expression -> IO (Protocol, Maybe String)
        limited label limit judgment site = do
          remarks <- context protocol judgment site
          pure (protocol, Just (indented at (remarked (label ++ " " ++ limit) remarks)))
        writeRun :: Judgment -> T.Text -> IO (Protocol, Maybe String)
        writeRun judgment locator =
          pure
            ( protocol{_begun = True, _blocks = [(0, Just (judgment, heading), heading ++ ":", True)]}
            , Just (heading ++ ":")
            )
          where
            heading :: String
            heading = printf "%s(%s)" (letter judgment) (T.unpack locator)
        writeFiring :: Int -> T.Text -> Judgment -> Expression -> IO (Protocol, Maybe String)
        writeFiring depth key judgment site = do
          opening <-
            indented at . remarked (printf "𝔼(%s):" (T.unpack key)) <$> context protocol judgment site
          pure
            ( protocol
                { _fired = firings
                , _open = (depth, firings) : protocol._open
                , _lambdas = Map.insert firings key protocol._lambdas
                , _blocks = (at, Nothing, opening, True) : protocol._blocks
                }
            , Just opening
            )
          where
            firings :: Int
            firings = protocol._fired + 1
        writeStarted :: Judgment -> Expression -> IO (Protocol, Maybe String)
        writeStarted judgment site = do
          locator <- located protocol site
          let heading = printf "%s(%s)" (letter judgment) locator
              inner = dropWhile (\(level, _, _, _) -> level > at) protocol._blocks
          pure $ case inner of
            (level, Just heading', _, _) : _ | level == at && heading' == (judgment, heading) -> (protocol{_blocks = inner}, Nothing)
            _ ->
              ( protocol
                  { _blocks =
                      (at, Just (judgment, heading), indented at (heading ++ ":"), False)
                        : dropWhile (\(level, _, _, _) -> level >= at) inner
                  }
              , Nothing
              )
        writeDelta :: Bytes -> IO (Protocol, Maybe String)
        writeDelta bytes = do
          datum <- render (ExBytes bytes)
          let (naming, protocol') = stored (Right bytes) protocol
          pure
            ( protocol'
            , Just (indented at (remarked (printf "%s ≔ %s" naming datum) (maybe [] pure (ieee bytes))))
            )
        writeManufactured :: Int -> IO (Protocol, Maybe String)
        writeManufactured symbol = do
          datum <- spelt (Left symbol)
          let (naming, protocol') = stored (Left symbol) protocol
          pure (protocol', Just (indented at (printf "%s ≔ %s" naming datum)))
        writeShared :: Expression -> Expression -> IO (Protocol, Maybe String)
        writeShared name term = do
          label <- render name
          value <- printed (letteredInside protocol._made protocol._emptied term)
          pure (protocol, Just (indented at (printf "shared %s ≔ %s" label value)))
        writeLooped ::
          Judgment -> Expression -> Expression -> Maybe (Int, Expression) -> IO (Protocol, Maybe String)
        writeLooped judgment self site answered = do
          form <- render self
          remarks <- context protocol judgment site
          (line, notes) <- maybe (pure (printf "looped %s" form, [])) (severed form) answered
          pure (protocol, Just (indented at (remarked line (remarks ++ notes))))
          where
            severed :: String -> (Int, Expression) -> IO (String, [String])
            severed form (symbol, call) = do
              made <- stood call
              pure (printf "looped %s ≔ %s" (printFunction (FnSymbol symbol)) made, [printf "repeats %s" form])
            stood :: Expression -> IO String
            stood call@(ExFormation _) = borrowed protocol call
            stood call = printed (letteredInside protocol._made protocol._emptied call)
        writePassed ::
          Judgment ->
          Expression ->
          Expression ->
          Expression ->
          Maybe Expression ->
          IO (Protocol, Maybe String)
        writePassed judgment self site term call = do
          form <- render self
          remarks <- context protocol judgment site
          let (index, counted) = numbered protocol
              naming :: String
              naming = printf "%s·%d" (labelled protocol answer) index
          value <-
            maybe (borrowed protocol term) (printed . letteredInside protocol._made protocol._emptied) call
          pure
            ( counted{_made = namedFormation term (alias (opener protocol) index) counted._made}
            , Just
                ( indented
                    at
                    (remarked (printf "passed %s ≔ %s" naming value) (remarks ++ [printf "repeats %s" form]))
                )
            )
        writeStuck :: T.Text -> Judgment -> Expression -> IO (Protocol, Maybe String)
        writeStuck key judgment self = do
          form <- render self
          pure
            ( protocol
            , Just (indented at (printf "unanswered %s  # %s(%s)" (T.unpack key) (letter judgment) form))
            )
        writeOpaque :: Int -> Judgment -> Expression -> IO (Protocol, Maybe String)
        writeOpaque symbol judgment self = do
          form <- render self
          pure
            ( protocol
            , Just
                (indented at (printf "opaque %s  # %s(%s)" (printFunction (FnSymbol symbol)) (letter judgment) form))
            )
        writeData :: T.Text -> Expression -> Either Int Bytes -> IO (Protocol, Maybe String)
        writeData spelling operand value = do
          datum <- maybe (spelt value) pure (found value protocol._found)
          line <- commented protocol (printf "%s ≔ %s" (labelled protocol spelling) datum) Dataization operand
          pure
            ( either
                (const protocol)
                ( \bytes ->
                    protocol
                      { _spelt =
                          Map.insertWith
                            Map.union
                            (opener protocol)
                            (Map.singleton bytes (labelled protocol spelling))
                            protocol._spelt
                      }
                )
                value
            , Just (indented at line)
            )
        writeTerm :: T.Text -> Judgment -> Expression -> Expression -> IO (Protocol, Maybe String)
        writeTerm spelling judgment operand term = do
          let naming = labelled protocol spelling
          (protocol', value) <- inscribed protocol naming term
          line <- commented protocol (printf "%s ≔ %s" naming value) judgment operand
          pure (protocol', Just (indented at line))
        writeBound :: Expression -> Expression -> IO (Protocol, Maybe String)
        writeBound meta term =
          pure
            ( protocol
                { _unwritten =
                    Map.alter (Just . namedInsert meta term . fromMaybe Map.empty) (opener protocol) protocol._unwritten
                }
            , Nothing
            )
        writeReshaped :: T.Text -> T.Text -> Expression -> Expression -> IO (Protocol, Maybe String)
        writeReshaped spelling block source term = do
          let naming = labelled protocol spelling
          (protocol', value) <- inscribed protocol naming term
          line <-
            printf "%s ≔ %s  # %s(%s)" naming value (T.unpack block) . owned protocol source
              <$> salted (held protocol) source
          pure (protocol', Just (indented at line))
        writeSymbolized :: Int -> Bytes -> IO (Protocol, Maybe String)
        writeSymbolized symbol bytes = do
          datum <- render (ExBytes bytes)
          pure
            ( protocol
            , Just
                ( indented
                    at
                    ( remarked
                        (printf "symbolized %s ≔ %s" (printFunction (FnSymbol symbol)) datum)
                        (catMaybes [Map.lookup (opener protocol) protocol._spelt >>= Map.lookup bytes, ieee bytes])
                    )
                )
            )
        writeCast :: T.Text -> Expression -> Expression -> Expression -> IO (Protocol, Maybe String)
        writeCast spelling source model term = do
          let naming = labelled protocol spelling
          (protocol', value) <- inscribed protocol naming term
          one <- spoken protocol source
          two <- spoken protocol model
          pure (protocol', Just (indented at (printf "cast %s ≔ %s  # %s up to %s" naming value one two)))
        writeDeferred ::
          Int -> Judgment -> Expression -> Maybe Expression -> Expression -> IO (Protocol, Maybe String)
        writeDeferred symbol judgment copy call site = do
          form <- maybe (render copy) (printed . letteredInside protocol._made protocol._emptied) call
          remarks <- context protocol judgment site
          pure
            ( protocol
            , Just
                (indented at (remarked (printf "deferred %s ≔ %s" (printFunction (FnSymbol symbol)) form) remarks))
            )
        writeApplied :: Judgment -> Expression -> Expression -> Expression -> IO (Protocol, Maybe String)
        writeApplied judgment call object site = do
          let (index, counted) = numbered protocol
              (index', counted') = numbered counted
              stem :: String
              stem = labelled protocol answer
          form <- printed (letteredInside protocol._made protocol._emptied call)
          body <- printed (letteredInside protocol._made protocol._emptied object)
          remarks <- context protocol judgment site
          pure
            ( counted'
                { _made =
                    namedInsert
                      call
                      (alias (opener protocol) index)
                      (namedInsert object (alias (opener protocol) index') counted'._made)
                }
            , Just
                ( unlines
                    [ indented at (remarked (printf "%s·%d ≔ %s" stem index form) remarks)
                    , indented at (printf "%s·%d ≔ %s" stem index' body)
                    ]
                )
            )
        writeBuilt :: Int -> Expression -> IO (Protocol, Maybe String)
        writeBuilt depth term = do
          let (index, counted) = numbered protocol
          value <- borrowed protocol term
          let naming = printf "%s·%d" (labelled protocol answer) index
          pure
            ( counted
                { _built = Map.insert (opener protocol) index counted._built
                , _answered = (depth, term, naming) : counted._answered
                }
            , Just (indented at (printf "%s ≔ %s  # %s" naming value (entered protocol (T.unpack answer))))
            )
        writeAnswer :: Expression -> IO (Protocol, Maybe String)
        writeAnswer term = do
          let (index, counted) = numbered protocol
              stem :: String
              stem = labelled protocol answer
              naming :: String
              naming = printf "%s·%d" stem index
          (protocol', value) <- valued counted naming term
          pure
            ( protocol'{_made = namedFormation term (alias (opener protocol) index) protocol'._made}
            , Just
                ( indented
                    at
                    ( printf
                        "%s ≔ %s  # 𝕄(%s·%d)"
                        naming
                        value
                        stem
                        (Map.findWithDefault 1 (opener protocol) protocol._built)
                    )
                )
            )
        writeNormalized :: Expression -> Expression -> IO (Protocol, Maybe String)
        writeNormalized source term
          | isJust (namedLookup term protocol._named) || isJust (namedLookup term protocol._made) =
              pure (protocol, Nothing)
          | otherwise = do
              origin <- render source
              second (fmap (`remarked` [origin])) <$> concluding at "normalized" term protocol
        writeFed :: Int -> Expression -> IO (Protocol, Maybe String)
        writeFed symbol term = do
          fresh <- render (ExFormation [BiLambda (FnSymbol symbol)])
          origin <- render term
          pure (protocol, Just (indented at (printf "fed %s ≔ %s" fresh origin)))
        writeOpaqued :: Int -> Expression -> IO (Protocol, Maybe String)
        writeOpaqued symbol term = do
          fresh <- render (ExFormation [BiLambda (FnSymbol symbol)])
          origin <- render term
          pure (protocol, Just (indented at (printf "opaque %s ≔ %s" fresh origin)))
        writeJoined ::
          Either T.Text Expression ->
          Int ->
          (Int, Int) ->
          Maybe Int ->
          Maybe Expression ->
          IO (Protocol, Maybe String)
        writeJoined condition symbol (left, right) bottom raised = do
          on <- weighed protocol condition
          termination <- render ExTermination
          raiser <- traverse (salted Map.empty) (mfilter (founded protocol._made) raised)
          pure
            ( protocol
            , Just
                ( indented
                    at
                    ( remarked
                        ( printf
                            "joined %s ≔ %s ? %s : %s"
                            (printFunction (FnSymbol symbol))
                            on
                            (printFunction (FnSymbol left))
                            (printFunction (FnSymbol right))
                        )
                        [ printf
                            "where %s is %s%s"
                            (printFunction (FnSymbol idx))
                            termination
                            (maybe "" (printf " raised by %s") raiser :: String)
                        | Just idx <- [bottom]
                        , idx `elem` [left, right]
                        ]
                    )
                )
            )
        writeGuarded ::
          Either T.Text Expression ->
          (Expression, Expression) ->
          (Expression, Expression) ->
          Side ->
          Maybe Expression ->
          IO (Protocol, Maybe String)
        writeGuarded condition left right side raised = do
          on <- weighed protocol condition
          one <- sided protocol left
          two <- sided protocol right
          termination <- render ExTermination
          raiser <- traverse (salted Map.empty) (mfilter (founded protocol._made) raised)
          pure
            ( protocol
            , Just
                ( indented
                    at
                    ( remarked
                        (printf "guarded %s ? %s : %s" on one two)
                        [ printf
                            "where %s is %s%s"
                            (if side == Lefthand then one else two)
                            termination
                            (maybe "" (printf " raised by %s") raiser :: String)
                        ]
                    )
                )
            )
        writeAssumed :: (Expression, Expression) -> (Expression, Expression) -> IO (Protocol, Maybe String)
        writeAssumed symbol kept = do
          bare <- sided protocol symbol
          other <- sided protocol kept
          pure (protocol, Just (indented at (printf "assumed %s ≡ %s" bare other)))
        writeDiverged ::
          (Expression, Expression) ->
          (Expression, Expression) ->
          [Attribute] ->
          Refusal ->
          IO (Protocol, Maybe String)
        writeDiverged left right path refusal = do
          one <- sided protocol left
          two <- sided protocol right
          differed <- explained protocol path (snd left) (snd right)
          pure
            ( protocol
            , Just
                ( indented
                    at
                    ( printf
                        "diverged %s vs %s  # cannot join: %s; cannot fabricate: %s"
                        one
                        two
                        differed
                        (refused refusal)
                    )
                )
            )
        writeUnripe ::
          (Expression, Expression) ->
          (Expression, Expression) ->
          Side ->
          [Attribute] ->
          IO (Protocol, Maybe String)
        writeUnripe left right side path = do
          one <- sided protocol left
          two <- sided protocol right
          pure
            (protocol, Just (indented at (printf "unripe %s vs %s  # %s" one two (refused (Unripe side path)))))
        writeFabricated ::
          (Expression, Expression) ->
          (Expression, Expression) ->
          [(Expression, Expression)] ->
          Expression ->
          IO (Protocol, Maybe String)
        writeFabricated left right names term = do
          one <- sided protocol left
          two <- sided protocol right
          body <- printed (letteredInside protocol._made protocol._emptied (unnamed names term))
          let (index, counted) = numbered protocol
          pure
            ( counted{_made = namedInsert term (alias (opener protocol) index) counted._made}
            , Just
                ( indented
                    at
                    (printf "fabricated %s·%d ≔ %s and %s  # %s" (labelled protocol answer) index one two body)
                )
            )
        writeTaken :: Expression -> IO (Protocol, Maybe String)
        writeTaken term = do
          let (index, counted) = numbered protocol
              naming :: String
              naming = printf "%s·%d" (labelled protocol answer) index
          (protocol', value) <- valued counted naming term
          pure
            ( protocol'{_made = namedFormation term (alias (opener protocol) index) protocol'._made}
            , Just (indented at (printf "%s ≔ %s" naming value))
            )
        writeEvaluated :: Expression -> Expression -> IO (Protocol, Maybe String)
        writeEvaluated form reply = do
          origin <- render form
          second (fmap (`remarked` [origin])) <$> concluding at "evaluated" reply protocol
        writeRecalled :: Expression -> Expression -> IO (Protocol, Maybe String)
        writeRecalled term reply = do
          (known, given) <- case statement term reply protocol._stated of
            Just (naming, Just spelling, _) -> pure (naming, spelling)
            Just (naming, Nothing, Just stem)
              | ExApplication _ (ArTau attr argument) <- versioned protocol._emptied reply -> do
                  given <- printed (lettered protocol._made protocol._emptied argument)
                  pure (naming, printf "%s( %s ↦ %s )" stem (printAttribute attr) given)
            Just (naming, Nothing, _) -> (naming,) <$> render reply
            Nothing -> (,) <$> render term <*> render reply
          pure (protocol, Just (indented at (printf "recalled %s ⇒ %s" known given)))
        writeRenamed ::
          Maybe Expression ->
          Expression ->
          Maybe Expression ->
          [(Int, Int)] ->
          IO (Protocol, Maybe String)
        writeRenamed form reply source pairs = do
          origins <- mapM (fmap ("from " ++) . render) (maybeToList source)
          maybe
            (nameless reply)
            (\call -> stating' at "renamed" "⇛" call reply)
            form
            ( origins
                ++ [ printf "%s as %s" (printFunction (FnSymbol old)) (printFunction (FnSymbol new))
                   | (old, new) <- pairs
                   ]
            )
            protocol
          where
            nameless :: Expression -> [String] -> Protocol -> IO (Protocol, Maybe String)
            nameless term remarks protocol' = do
              value <- render term
              pure (protocol', Just (indented at (remarked (printf "renamed %s" value) remarks)))
        writeEmptied :: Expression -> Expression -> IO (Protocol, Maybe String)
        writeEmptied name source
          | not (founded protocol._made source) || isJust (namedLookup name protocol._made) =
              pure (protocol, Nothing)
        writeEmptied name source = do
          let (index, counted) = numbered protocol
          form <- printed (letteredInside protocol._made protocol._emptied source)
          bottom <- printed ExTermination
          pure
            ( counted{_made = namedInsert name (alias (opener protocol) index) counted._made}
            , Just (indented at (printf "emptied %s·%d ≔ %s  # %s" (labelled protocol answer) index form bottom))
            )
        writeHeld :: Expression -> Expression -> IO (Protocol, Maybe String)
        writeHeld holder version
          | fromMaybe holder (namedLookup holder protocol._emptied) == version = pure (protocol, Nothing)
          | isJust (namedLookup holder protocol._emptied) =
              pure
                ( protocol
                    { _emptied =
                        (if defined protocol._made version then namedInsert holder version else namedDelete holder)
                          protocol._emptied
                    , _made = namedWithout holder protocol._made
                    , _named = namedWithout holder protocol._named
                    , _stated = statedWithout holder protocol._stated
                    }
                , Nothing
                )
          | defined protocol._made version =
              pure
                ( protocol
                    { _emptied = namedInsert holder version protocol._emptied
                    , _made = namedDelete holder protocol._made
                    , _named = namedDelete holder protocol._named
                    }
                , Nothing
                )
          | otherwise = pure (protocol, Nothing)
        writeHeader :: Header -> Expression -> Expression -> IO (Protocol, Maybe String)
        writeHeader (Header release revision dated command (World file count size tops bindings) table) locator expression = do
          place <- printed locator
          body <- printed expression
          pure
            ( protocol
            , Just (unlines (map ("# " ++) (told ++ ["Locator: " ++ place, "Expression: " ++ body]) ++ [""]))
            )
          where
            told :: [String]
            told =
              [ printf
                  "Written by phino %s on %s"
                  (maybe release (printf "%s (%s)" release) revision)
                  (formatTime defaultTimeLocale "%Y-%m-%d %H:%M:%S %Ez" dated)
              , "Command: " ++ commanded command
              , printf
                  "World: %s, %s"
                  (fromMaybe "stdin" file)
                  ( intercalate
                      ", "
                      [ amount count "line" "lines"
                      , amount size "byte" "bytes"
                      , amount tops "object" "objects" ++ " at the top"
                      , amount bindings "binding" "bindings"
                      ]
                  )
              ]
                ++ ["Symbolic: " ++ path ++ ", " ++ amount entries "entry" "entries" | Just (path, entries) <- [table]]
            amount :: Int -> String -> String -> String
            amount 1 one _ = "1 " ++ one
            amount many _ several = show many ++ " " ++ several
    weighed :: Protocol -> Either T.Text Expression -> IO String
    weighed protocol (Left spelling) = pure (labelled protocol spelling)
    weighed _ (Right (ExFormation [BiLambda (FnSymbol symbol)])) = pure (printFunction (FnSymbol symbol))
    weighed _ (Right (ExFormation [BiDelta bytes])) = render (ExBytes bytes)
    weighed _ (Right path) = salted Map.empty path
    spelt :: Either Int Bytes -> IO String
    spelt (Left symbol) = printf "𝔻(%s)" <$> render (standing symbol)
    spelt (Right bytes) = render (ExBytes bytes)
    valued :: Protocol -> String -> Expression -> IO (Protocol, String)
    valued protocol naming term = case denoted term of
      Nothing -> (,) protocol <$> render term
      Just _ -> do
        value <- maybe (render term) (pure . T.unpack) (namedLookup term protocol._named)
        pure (protocol{_named = namedInsert term (T.pack naming) protocol._named}, value)
    inscribed :: Protocol -> String -> Expression -> IO (Protocol, String)
    inscribed protocol naming term = do
      (protocol', value) <- valued protocol naming term
      pure
        ( maybe
            protocol'{_made = namedFormation term (ExMeta (T.pack ('n' : drop 1 naming))) protocol'._made}
            (const protocol')
            (namedLookup term protocol._made)
        , value
        )
    borrowed :: Protocol -> Expression -> IO String
    borrowed protocol term = case (namedLookup term protocol._named, namedLookup term protocol._made) of
      (Just naming, _) -> pure (T.unpack naming)
      (Nothing, Just meta) -> render meta
      (Nothing, Nothing) -> render term
    explained :: Protocol -> [Attribute] -> Expression -> Expression -> IO String
    explained protocol path one two = case reverse path of
      [] ->
        printf "the left side is %s and the right side is %s"
          <$> borrowed protocol one
          <*> borrowed protocol two
      attr : _ -> printf "at %s the left side %s and the right side %s" (dotted path) <$> had one <*> had two
        where
          had :: Expression -> IO String
          had side =
            maybe
              (pure (printf "has no %s" (printAttribute attr)))
              (fmap ("has " ++) . bound)
              (lodged path side)
          bound :: Binding -> IO String
          bound (BiTau attr' term) = printf "%s ↦ %s" (printAttribute attr') <$> borrowed protocol term
          bound (BiVoid attr') = pure (printf "%s ↦ ∅" (printAttribute attr'))
          bound (BiDelta bytes) = printf "Δ ⤍ %s" <$> render (ExBytes bytes)
          bound (BiLambda func) = pure (printf "λ ⤍ %s" (printFunction func))
          bound bd = pure (printBinding bd)
    sided :: Protocol -> (Expression, Expression) -> IO String
    sided _ (_, term@(ExFormation [BiLambda (FnSymbol _)])) = render term
    sided protocol (side@(ExMeta _), _) = spoken protocol side
    sided protocol (_, term) = borrowed protocol term
    spoken :: Protocol -> Expression -> IO String
    spoken protocol meta =
      maybe
        (labelled protocol . T.pack <$> salted Map.empty meta)
        (borrowed protocol)
        (namedLookup meta (held protocol))
    commented :: Protocol -> String -> Judgment -> Expression -> IO String
    commented protocol line judgment operand =
      printf "%s  # %s(%s)" line (letter judgment) . owned protocol operand
        <$> salted (held protocol) operand
    owned :: Protocol -> Expression -> String -> String
    owned protocol term spelling = case fromMaybe term (namedLookup term (held protocol)) of
      ExMeta meta | not (T.any (== '·') meta) -> entered protocol spelling
      _ -> spelling
    entered :: Protocol -> String -> String
    entered protocol spelling =
      maybe
        spelling
        (printf "%s of %s" spelling . T.unpack)
        (Map.lookup (opener protocol) protocol._lambdas)
    held :: Protocol -> Named Expression
    held protocol = Map.findWithDefault Map.empty (opener protocol) protocol._unwritten
    outer :: Int -> Protocol -> Protocol
    outer depth protocol =
      protocol
        { _open = dropWhile ((>= depth) . fst) protocol._open
        , _answered = dropWhile (\(level, _, _) -> level > depth) protocol._answered
        , _unwritten =
            foldr (Map.delete . snd) protocol._unwritten (takeWhile ((>= depth) . fst) protocol._open)
        , _spelt = foldr (Map.delete . snd) protocol._spelt (takeWhile ((>= depth) . fst) protocol._open)
        , _lambdas = foldr (Map.delete . snd) protocol._lambdas (takeWhile ((>= depth) . fst) protocol._open)
        }
    labelled :: Protocol -> T.Text -> String
    labelled protocol spelling = printf "%s·%d" (T.unpack spelling) (opener protocol)
    opener :: Protocol -> Int
    opener protocol = maybe 0 snd (listToMaybe protocol._open)
    stored :: Either Int Bytes -> Protocol -> (String, Protocol)
    stored value protocol =
      ( naming
      , protocol
          { _deltas = Map.insert (opener protocol) index protocol._deltas
          , _found = Just (value, naming)
          }
      )
      where
        index :: Int
        index = maybe 1 (+ 1) (Map.lookup (opener protocol) protocol._deltas)
        naming :: String
        naming = printf "%s·%d" (labelled protocol sigil) index
    numbered :: Protocol -> (Int, Protocol)
    numbered protocol = (index, protocol{_counted = Map.insert (opener protocol) index protocol._counted})
      where
        index :: Int
        index = maybe 1 (+ 1) (Map.lookup (opener protocol) protocol._counted)
    concluding :: Int -> String -> Expression -> Protocol -> IO (Protocol, Maybe String)
    concluding at word term protocol = do
      let (index, counted) = numbered protocol
          naming :: String
          naming = printf "%s·%d" (labelled protocol answer) index
      (protocol', value) <- case (namedLookup term protocol._made, namedLookup term protocol._named) of
        (Nothing, Nothing) -> valued counted naming term
        _ -> (,) counted <$> borrowed protocol term
      pure
        ( protocol'{_made = namedFormation term (alias (opener protocol) index) protocol'._made}
        , Just (indented at (printf "%s %s ≔ %s" word naming value))
        )
    taking :: Int -> String -> Expression -> Protocol -> IO (Protocol, Maybe String)
    taking at word term protocol = do
      let (index, counted) = numbered protocol
      taken <- printed (letteredInside protocol._made protocol._emptied term)
      pure
        ( counted{_made = namedInsert term (alias (opener protocol) index) counted._made}
        , Just (indented at (printf "%s %s·%d ≔ %s" word (labelled protocol answer) index taken))
        )

data Profile = Profile
  { _start :: Double
  , _previous :: IORef Double
  }

profiling :: IO Profile
profiling = do
  now <- getMonotonicTime
  Profile now <$> newIORef now

stamped :: Profile -> Int -> Int -> IO String
stamped watch depth firings = do
  now <- getMonotonicTime
  before <- atomicModifyIORef' watch._previous (now,)
  printf
    "+%d ms, at %d ms, depth %d, firings %d%s"
    (milliseconds before now)
    (milliseconds watch._start now)
    depth
    firings
    <$> memory
  where
    memory :: IO String
    memory = do
      enabled <- getRTSStatsEnabled
      if enabled
        then do
          stats <- getRTSStats
          pure
            ( printf
                ", heap %s, peak %s"
                (megabytes (gcdetails_live_bytes (gc stats)))
                (megabytes (max_mem_in_use_bytes stats))
            )
        else pure (mempty :: String)
    megabytes :: Word64 -> String
    megabytes bytes = printf "%.1f MB" (fromIntegral bytes / 1048576 :: Double)

endEval :: Handle -> IORef Protocol -> Double -> IO ()
endEval = endEvalWith textMinutes

endEvalWith :: MinutesFormat -> Handle -> IORef Protocol -> Double -> IO ()
endEvalWith format handle cursor began = do
  protocol <- readIORef cursor
  when protocol._begun $ do
    now <- getMonotonicTime
    let taken = milliseconds began now
    mapM_
      (hPutStrLn handle . format._minutesLine)
      [ printf "msec %d" taken
      , printf "firings %d" protocol._fired
      , printf "fps %d" (perSecond protocol._fired taken)
      ]

milliseconds :: Double -> Double -> Int
milliseconds began now = round ((now - began) * 1000)

perSecond :: Int -> Int -> Int
perSecond firings taken = round (fromIntegral firings * 1000 / fromIntegral (max 1 taken) :: Double)

draftEvalXml :: Handle -> IORef Nesting -> (Expression -> IO String) -> DraftEvalFunc
draftEvalXml handle cursor printed report = do
  (nesting, written) <-
    opened' (tier report)
      =<< flushed . beside (tier report) report . outer (tier report) . counting
      =<< readIORef cursor
  text <- nesting `seq` encoded [B.stringUtf8 line <> ending | line <- written]
  pure $ do
    writeIORef cursor nesting
    L.hPut handle text
    logDebug (printf "Saved %d line(s) of the XML protocol" (L.count 10 text))
  where
    counting :: Nesting -> Nesting
    counting nesting = statistics `seq` nesting{_statistics = statistics}
      where
        statistics :: Statistics
        statistics = tallied report nesting._statistics
    opened' :: Int -> (Nesting, [String]) -> IO (Nesting, [String])
    opened' at (nesting, openings) = bimap (forgotten report) (openings ++) <$> elements at report nesting
    beside :: Int -> Evaluation -> Nesting -> Nesting
    beside _ EvStarted{} nesting = nesting
    beside _ EvBound{} nesting = nesting
    beside at _ nesting =
      nesting
        { _heads = dropWhile ((>= at) . fst) nesting._heads
        , _pending = dropWhile (\(level, _, _) -> level >= at) nesting._pending
        }
    flushed :: Nesting -> IO (Nesting, [String])
    flushed nesting
      | silent report || skipped nesting report = pure (nesting, [])
      | otherwise = foldM pended (nesting{_pending = []}, []) (reverse nesting._pending)
    pended :: (Nesting, [String]) -> (Int, Judgment, Expression) -> IO (Nesting, [String])
    pended (nesting, openings) (level, judgment, site) = do
      (nesting', lines') <-
        staged level nesting (printf "<%s at=\"%s\">" (opened judgment) . escapeXML <$> located level site)
      pure (nesting'{_closing = (level, opened judgment) : nesting'._closing}, openings ++ lines')
    skipped :: Nesting -> Evaluation -> Bool
    skipped nesting (EvNormalized _ _ term) = echoed nesting term
    skipped _ _ = False
    silent :: Evaluation -> Bool
    silent EvStarted{} = True
    silent EvHeld{} = True
    silent EvDispatched = True
    silent EvParented = True
    silent EvWorld{} = True
    silent EvBound{} = True
    silent _ = False
    forgotten :: Evaluation -> Nesting -> Nesting
    forgotten EvBound{} nesting = nesting
    forgotten EvDelta{} nesting = nesting
    forgotten EvManufactured{} nesting = nesting
    forgotten EvHeld{} nesting = nesting
    forgotten EvDispatched nesting = nesting
    forgotten EvParented nesting = nesting
    forgotten EvWorld{} nesting = nesting
    forgotten _ nesting = nesting{_held = Nothing}
    staged :: Int -> Nesting -> Naming String -> IO (Nesting, [String])
    staged depth nesting naming = do
      (element, (nesting', records)) <- runStateT naming (nesting, [])
      pure (nesting', map (indentedXml depth) (reverse (element : records)))
    placed :: Int -> Nesting -> Naming String -> IO (Nesting, [String])
    placed depth nesting naming = second (closers ++) <$> staged depth nesting{_closing = kept} naming
      where
        (kept, closers) = closed depth nesting._closing
    elements :: Int -> Evaluation -> Nesting -> IO (Nesting, [String])
    elements at event nesting = case event of
      EvRun judgment locator -> emitRun judgment locator
      EvHeader header locator _ -> emitHeader header locator
      EvFiring depth key judgment site -> emitFiring depth key judgment site
      EvStarted _ judgment site -> emitStarted judgment site
      EvLooped depth judgment self site repeatCall -> emitLooped depth judgment self site repeatCall
      EvPassed depth judgment self site term call -> emitPassed depth judgment self site term call
      EvStuck depth key judgment self -> emitStuck depth key judgment self
      EvOpaque depth symbol judgment self -> emitOpaque depth symbol judgment self
      EvStall _ key -> placed at nesting (pure (printf "<stalled λ=\"%s\"/>" (quoted key)))
      EvStuckOn _ key -> placed at nesting (pure (printf "<stuck λ=\"%s\"/>" (quoted key)))
      EvStarved depth limit judgment site -> limited "starved" (show limit) depth judgment site
      EvTimeout depth limit judgment site -> limited "timeout" limit._given depth judgment site
      EvSpent depth limit judgment site -> limited "spent" (show limit) depth judgment site
      EvExceeded depth limit judgment site -> limited "exceeded" (show limit) depth judgment site
      EvOversized depth limit judgment site -> limited "oversized" (show limit) depth judgment site
      EvBlown depth limit judgment site -> limited "blown" (sized limit) depth judgment site
      EvDelta _ bytes -> emitDelta bytes
      EvManufactured _ symbol -> emitManufactured symbol
      EvBoxed depth term -> taken at "boxed" depth term nesting
      EvShared depth name term -> emitShared depth name term
      EvUndressed depth term -> taken at "undressed" depth term nesting
      EvData _ spelling _ value -> emitData spelling value
      EvTerm depth spelling _ _ term -> placed at nesting (bind depth nesting spelling term)
      EvBound _ meta term -> emitBound meta term
      EvReshaped depth spelling _ _ term -> placed at nesting (bind depth nesting spelling term)
      EvSymbolized _ symbol bytes -> emitSymbolized symbol bytes
      EvCast depth spelling source model term -> emitCast depth spelling source model term
      EvMinted _ symbol operands -> emitMinted symbol operands
      EvDeferred depth symbol judgment copy call site -> emitDeferred depth symbol judgment copy call site
      EvApplied depth judgment call object site -> emitApplied depth judgment call object site
      EvBuilt depth term -> emitBuilt depth term
      EvAnswer depth term -> placed at nesting (concluded "answered" "" depth term)
      EvMorphed depth term -> placed at nesting (concluded "morphed" "" depth term)
      EvNormalized depth source term -> emitNormalized depth source term
      EvFed depth symbol term -> emitFed depth symbol term
      EvOpaqued depth symbol term -> emitOpaqued depth symbol term
      EvJoined depth condition _ symbol pair bottom raised -> emitJoined depth condition symbol pair bottom raised
      EvGuarded depth condition left right side raised -> emitGuarded depth condition left right side raised
      EvAssumed depth symbol kept -> emitAssumed depth symbol kept
      EvDiverged depth left right path refusal -> emitDiverged depth left right path refusal
      EvIncomplete _ branch attr ->
        placed
          at
          nesting
          ( pure
              ( printf
                  "<incomplete fork=\"%s\" argument=\"%s\"/>"
                  (escapeXML (printAttribute branch))
                  (escapeXML (printAttribute attr))
              )
          )
      EvUnripe depth left right _ path -> emitUnripe depth left right path
      EvFabricated depth left right names term -> emitFabricated depth left right names term
      EvTaken depth term -> placed at nesting (concluded "answered" "" depth term)
      EvRemembered depth object source -> placed at nesting (attesting "remembered" depth nesting object source)
      EvMemoized depth form reply -> placed at nesting (attesting "memoized" depth nesting form reply)
      EvEvaluated depth form reply -> emitEvaluated depth form reply
      EvRecalled depth term reply -> emitRecalled depth term reply
      EvRenamed depth form reply source pairs -> emitRenamed depth form reply source pairs
      EvEmptied depth name source -> emitEmptied depth name source
      EvHeld holder version -> emitHeld holder version
      EvDispatched -> pure (nesting, [])
      EvParented -> pure (nesting, [])
      EvWorld world -> pure (known world nesting, [])
      where
        limited :: String -> String -> Int -> Judgment -> Expression -> IO (Nesting, [String])
        limited label limit depth judgment site =
          placed
            at
            nesting
            ( printf "<%s limit=\"%s\" by=\"%s\" at=\"%s\"/>" label limit (opened judgment) . escapeXML
                <$> located depth site
            )
        emitRun :: Judgment -> T.Text -> IO (Nesting, [String])
        emitRun judgment locator =
          pure
            ( nesting{_closing = (0, opened judgment) : rooted kept}
            , prologue nesting ++ closers ++ [run]
            )
          where
            (kept, closers) = closed 0 nesting._closing
            run :: String
            run = indentedXml 0 (printf "<%s at=\"%s\">" (opened judgment) (quoted locator))
        emitHeader :: Header -> Expression -> IO (Nesting, [String])
        emitHeader (Header release revision dated command (World file count size tops bindings) table) locator = do
          place <- printed locator
          pure
            ( nesting{_closing = rooted nesting._closing}
            , prologue nesting
                ++ map
                  (indentedXml 0)
                  ( [ printf
                        "<written by=\"phino\" version=\"%s\"%s on=\"%s\"/>"
                        (escapeXML release)
                        (maybe "" (printf " revision=\"%s\"" . escapeXML) revision :: String)
                        (formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S%Ez" dated)
                    , printf "<command>%s</command>" (escapeXMLText (commanded command))
                    , printf
                        "<world%s lines=\"%d\" bytes=\"%d\" objects=\"%d\" bindings=\"%d\"/>"
                        (maybe "" (printf " file=\"%s\"" . escapeXML) file :: String)
                        count
                        size
                        tops
                        bindings
                    ]
                      ++ [ printf "<symbolic file=\"%s\" entries=\"%d\"/>" (escapeXML path) entries
                         | Just (path, entries) <- [table]
                         ]
                      ++ [printf "<locator>%s</locator>" (escapeXMLText place)]
                  )
            )
        emitFiring :: Int -> T.Text -> Judgment -> Expression -> IO (Nesting, [String])
        emitFiring depth key judgment site = do
          (fired, lines') <-
            placed
              at
              nesting
              ( printf "<evaluate λ=\"%s\" by=\"%s\" at=\"%s\">" (quoted key) (opened judgment) . escapeXML
                  <$> located depth site
              )
          pure
            ( fired
                { _fires = fired._fires + 1
                , _openedAt = (depth, fired._fires + 1) : fired._openedAt
                , _closing = (at, "evaluate") : fired._closing
                }
            , lines'
            )
        emitStarted :: Judgment -> Expression -> IO (Nesting, [String])
        emitStarted judgment site =
          pure $ case inner of
            (level, opening) : _ | level == at && opening == (judgment, site) -> (nesting{_heads = inner, _pending = pending}, [])
            _ ->
              ( nesting
                  { _heads = (at, (judgment, site)) : dropWhile ((>= at) . fst) inner
                  , _pending = (at, judgment, site) : dropWhile (\(level, _, _) -> level >= at) pending
                  , _closing = kept
                  }
              , closers
              )
          where
            inner :: [(Int, (Judgment, Expression))]
            inner = dropWhile ((> at) . fst) nesting._heads
            pending :: [(Int, Judgment, Expression)]
            pending = dropWhile (\(level, _, _) -> level > at) nesting._pending
            (kept, closers) = closed at nesting._closing
        emitLooped ::
          Int -> Judgment -> Expression -> Expression -> Maybe (Int, Expression) -> IO (Nesting, [String])
        emitLooped depth judgment self site Nothing =
          placed at nesting $ do
            locator <- located depth site
            origin <- sole depth self
            pure
              ( enclosed
                  "looped"
                  (printf "<looped by=\"%s\" at=\"%s\"" (opened judgment) (escapeXML locator))
                  origin
              )
        emitLooped depth judgment self site (Just (symbol, call)) =
          placed at nesting $ do
            locator <- located depth site
            origin <- leaf depth self
            (object, given) <- called depth call
            pure
              ( printf
                  "<looped symbol=\"%s\" by=\"%s\" at=\"%s\" of=\"%s\" object=\"%s\"%s%s"
                  (sigma symbol)
                  (opened judgment)
                  (escapeXML locator)
                  (escapeXML origin)
                  (escapeXML object)
                  (trailed call)
                  (closing "looped" given)
              )
        emitPassed ::
          Int ->
          Judgment ->
          Expression ->
          Expression ->
          Expression ->
          Maybe Expression ->
          IO (Nesting, [String])
        emitPassed depth judgment self site term call =
          placed at nesting $ do
            locator <- located depth site
            origin <- leaf depth self
            (object, given) <- maybe ((,"") <$> leaf depth term) (called depth) call
            (naming, aliased) <- counted
            modify (first (\nesting' -> nesting'{_objects = namedFormation term aliased nesting'._objects}))
            pure
              ( printf
                  "<passed meta=\"%s\" by=\"%s\" at=\"%s\" of=\"%s\" object=\"%s\"%s%s"
                  (escapeXML naming)
                  (opened judgment)
                  (escapeXML locator)
                  (escapeXML origin)
                  (escapeXML object)
                  (maybe "" trailed call)
                  (closing "passed" given)
              )
        emitStuck :: Int -> T.Text -> Judgment -> Expression -> IO (Nesting, [String])
        emitStuck depth key judgment self =
          placed
            at
            nesting
            ( printf "<unanswered λ=\"%s\" by=\"%s\">%s</unanswered>" (quoted key) (opened judgment)
                . escapeXMLText
                <$> leaf depth self
            )
        emitOpaque :: Int -> Int -> Judgment -> Expression -> IO (Nesting, [String])
        emitOpaque depth symbol judgment self =
          placed
            at
            nesting
            ( printf "<opaque symbol=\"%s\" by=\"%s\">%s</opaque>" (sigma symbol) (opened judgment)
                . escapeXMLText
                <$> leaf depth self
            )
        emitDelta :: Bytes -> IO (Nesting, [String])
        emitDelta bytes = do
          datum <- printed (ExBytes bytes)
          let (naming, nesting') = stored (Right bytes) nesting
          placed
            at
            nesting'
            ( pure
                ( printf
                    "<dataized meta=\"%s\"%s>%s</dataized>"
                    (escapeXML naming)
                    (maybe "" (printf " number=\"%s\"" . escapeXML) (ieee bytes) :: String)
                    (escapeXMLText datum)
                )
            )
        emitManufactured :: Int -> IO (Nesting, [String])
        emitManufactured symbol =
          placed
            at
            nesting'
            (pure (printf "<manufactured meta=\"%s\">%s</manufactured>" (escapeXML naming) (sigma symbol)))
          where
            (naming, nesting') = stored (Left symbol) nesting
        emitShared :: Int -> Expression -> Expression -> IO (Nesting, [String])
        emitShared depth name term =
          placed at nesting $ do
            label <- leaf depth name
            body <- leaf depth term
            pure (printf "<shared meta=\"%s\">%s</shared>" (escapeXML label) (escapeXMLText body))
        emitData :: T.Text -> Either Int Bytes -> IO (Nesting, [String])
        emitData spelling value =
          placed at nesting $ case (found value nesting._held, value) of
            (Just naming, _) -> pure (bound (escapeXMLText naming))
            (Nothing, Left symbol) -> pure (bound (sigma symbol))
            (Nothing, Right bytes) -> bound . escapeXMLText <$> lift (printed (ExBytes bytes))
          where
            bound :: String -> String
            bound = printf "<bound meta=\"%s\">%s</bound>" (escapeXML (labelled nesting spelling))
        emitBound :: Expression -> Expression -> IO (Nesting, [String])
        emitBound meta term =
          pure
            ( nesting
                { _unmarked =
                    Map.alter (Just . namedInsert meta term . fromMaybe Map.empty) (opener nesting) nesting._unmarked
                }
            , []
            )
        emitSymbolized :: Int -> Bytes -> IO (Nesting, [String])
        emitSymbolized symbol bytes = do
          datum <- printed (ExBytes bytes)
          placed
            at
            nesting
            ( pure
                ( printf
                    "<symbolized symbol=\"%s\"%s>%s</symbolized>"
                    (sigma symbol)
                    (maybe "" (printf " number=\"%s\"" . escapeXML) (ieee bytes) :: String)
                    (escapeXMLText datum)
                )
            )
        emitCast :: Int -> T.Text -> Expression -> Expression -> Expression -> IO (Nesting, [String])
        emitCast depth spelling source model term =
          placed at nesting $ do
            one <- spoken depth nesting source
            two <- spoken depth nesting model
            printf
              "<cast meta=\"%s\" of=\"%s\" up-to=\"%s\">%s</cast>"
              (escapeXML (labelled nesting spelling))
              (escapeXML one)
              (escapeXML two)
              . escapeXMLText
              <$> inscribed depth nesting spelling term
        emitMinted :: Int -> [Either Int Bytes] -> IO (Nesting, [String])
        emitMinted symbol operands = do
          spelledOperands <- mapM spelled' operands
          placed at nesting (pure (minted spelledOperands))
          where
            spelled' :: Either Int Bytes -> IO String
            spelled' (Left fresh') = pure (sigma fresh')
            spelled' (Right bytes) = printed (ExBytes bytes)
            minted :: [String] -> String
            minted [] = printf "<minted symbol=\"%s\"/>" (sigma symbol)
            minted spelt = printf "<minted symbol=\"%s\">%s</minted>" (sigma symbol) (escapeXMLText (unwords spelt))
        emitDeferred ::
          Int -> Int -> Judgment -> Expression -> Maybe Expression -> Expression -> IO (Nesting, [String])
        emitDeferred depth symbol judgment copy call site =
          placed at nesting $ do
            locator <- located depth site
            origin <- maybe (sole depth copy) (called depth) call
            pure
              ( enclosed
                  "deferred"
                  ( printf
                      "<deferred symbol=\"%s\" by=\"%s\" at=\"%s\""
                      (sigma symbol)
                      (opened judgment)
                      (escapeXML locator)
                  )
                  origin
              )
        emitApplied :: Int -> Judgment -> Expression -> Expression -> Expression -> IO (Nesting, [String])
        emitApplied depth judgment call object site =
          placed at nesting $ do
            locator <- located depth site
            (origin, given) <- parted depth call
            (naming, aliased) <- counted
            modify
              ( bimap
                  (\nesting' -> nesting'{_objects = namedInsert call aliased nesting'._objects})
                  ( printf
                      "<applied meta=\"%s\" by=\"%s\" at=\"%s\" of=\"%s\">%s</applied>"
                      (escapeXML naming)
                      (opened judgment)
                      (escapeXML locator)
                      (escapeXML origin)
                      given
                      :
                  )
              )
            element <- made depth object
            (naming', aliased') <- counted
            modify (first (\nesting' -> nesting'{_objects = namedInsert object aliased' nesting'._objects}))
            pure (element (escapeXML naming'))
        emitBuilt :: Int -> Expression -> IO (Nesting, [String])
        emitBuilt depth term =
          placed at nesting $ do
            body <- leaf depth term
            (naming, _) <- counted
            modify (first (\nesting' -> nesting'{_sources = (depth, term, naming) : nesting'._sources}))
            pure (printf "<built meta=\"%s\">%s</built>" (escapeXML naming) (escapeXMLText body))
        emitNormalized :: Int -> Expression -> Expression -> IO (Nesting, [String])
        emitNormalized depth source term
          | echoed nesting term = pure (nesting, [])
          | otherwise =
              placed
                at
                nesting
                ( leaf depth source >>= \origin -> concluded "normalized" (printf " of=\"%s\"" (escapeXML origin)) depth term
                )
        emitFed :: Int -> Int -> Expression -> IO (Nesting, [String])
        emitFed depth symbol term =
          placed at nesting $ do
            origin <- leaf depth term
            pure (printf "<fed symbol=\"%s\" of=\"%s\"/>" (sigma symbol) (escapeXML origin))
        emitOpaqued :: Int -> Int -> Expression -> IO (Nesting, [String])
        emitOpaqued depth symbol term =
          placed at nesting $ do
            origin <- leaf depth term
            pure (printf "<opaque symbol=\"%s\" of=\"%s\"/>" (sigma symbol) (escapeXML origin))
        emitJoined ::
          Int ->
          Either T.Text Expression ->
          Int ->
          (Int, Int) ->
          Maybe Int ->
          Maybe Expression ->
          IO (Nesting, [String])
        emitJoined depth condition symbol (left, right) bottom raised =
          placed at nesting $ do
            on <- either (pure . labelled nesting) (lift . traced) condition
            raiser <-
              traverse
                (leaf depth)
                [ term
                | Just idx <- [bottom]
                , idx `elem` [left, right]
                , Just term <- [raised]
                , founded nesting._objects term
                ]
            pure
              ( printf
                  "<joined symbol=\"%s\" on=\"%s\" left=\"%s\" right=\"%s\"%s%s/>"
                  (sigma symbol)
                  (escapeXML on)
                  (sigma left)
                  (sigma right)
                  ( concat
                      [printf " terminator=\"%s\"" (sigma idx) :: String | Just idx <- [bottom], idx `elem` [left, right]]
                  )
                  (concat [printf " raised=\"%s\"" (escapeXML name) :: String | name <- raiser])
              )
        emitGuarded ::
          Int ->
          Either T.Text Expression ->
          (Expression, Expression) ->
          (Expression, Expression) ->
          Side ->
          Maybe Expression ->
          IO (Nesting, [String])
        emitGuarded depth condition left right side raised =
          placed at nesting $ do
            on <- either (pure . labelled nesting) (lift . traced) condition
            one <- sided depth nesting left
            two <- sided depth nesting right
            raiser <- traverse (leaf depth) (maybeToList (mfilter (founded nesting._objects) raised))
            pure
              ( printf
                  "<guarded on=\"%s\" left=\"%s\" right=\"%s\" terminator=\"%s\"%s/>"
                  (escapeXML on)
                  (escapeXML one)
                  (escapeXML two)
                  (if side == Lefthand then "left" else "right" :: String)
                  (concat [printf " raised=\"%s\"" (escapeXML name) :: String | name <- raiser])
              )
        emitAssumed :: Int -> (Expression, Expression) -> (Expression, Expression) -> IO (Nesting, [String])
        emitAssumed depth symbol kept =
          placed at nesting $ do
            bare <- sided depth nesting symbol
            other <- sided depth nesting kept
            pure (printf "<assumed symbol=\"%s\" as=\"%s\"/>" (escapeXML bare) (escapeXML other))
        emitDiverged ::
          Int ->
          (Expression, Expression) ->
          (Expression, Expression) ->
          [Attribute] ->
          Refusal ->
          IO (Nesting, [String])
        emitDiverged depth left right path refusal =
          placed at nesting $ do
            one <- sided depth nesting left
            two <- sided depth nesting right
            places <- mapM (uncurry (lodging depth path)) [("left", snd left), ("right", snd right)]
            pure
              ( printf
                  "<diverged left=\"%s\" right=\"%s\"%s reason=\"%s\">%s</diverged>"
                  (escapeXML one)
                  (escapeXML two)
                  (if null path then "" else printf " at=\"%s\"" (escapeXML (dotted path)) :: String)
                  (escapeXML (refused refusal))
                  (concat places)
              )
        emitUnripe ::
          Int -> (Expression, Expression) -> (Expression, Expression) -> [Attribute] -> IO (Nesting, [String])
        emitUnripe depth left right path =
          placed at nesting $ do
            one <- sided depth nesting left
            two <- sided depth nesting right
            pure
              ( printf
                  "<unripe left=\"%s\" right=\"%s\" at=\"%s\"/>"
                  (escapeXML one)
                  (escapeXML two)
                  (escapeXML (pathway path))
              )
        emitFabricated ::
          Int ->
          (Expression, Expression) ->
          (Expression, Expression) ->
          [(Expression, Expression)] ->
          Expression ->
          IO (Nesting, [String])
        emitFabricated depth left right names term =
          placed at nesting $ do
            one <- sided depth nesting left
            two <- sided depth nesting right
            body <- leaf depth (unnamed names term)
            (naming, aliased) <- counted
            modify (first (\nesting' -> nesting'{_objects = namedInsert term aliased nesting'._objects}))
            pure
              ( printf
                  "<fabricated meta=\"%s\" left=\"%s\" right=\"%s\">%s</fabricated>"
                  (escapeXML naming)
                  (escapeXML one)
                  (escapeXML two)
                  (escapeXMLText body)
              )
        emitEvaluated :: Int -> Expression -> Expression -> IO (Nesting, [String])
        emitEvaluated depth form reply =
          placed
            at
            nesting
            ( leaf depth form >>= \origin -> concluded "evaluated" (printf " of=\"%s\"" (escapeXML origin)) depth reply
            )
        emitRecalled :: Int -> Expression -> Expression -> IO (Nesting, [String])
        emitRecalled depth term reply =
          placed at nesting $ do
            (asked, given) <- case statement term reply nesting._attested of
              Just (naming, Just spelling, _) -> pure (naming, spelling)
              Just (naming, Nothing, Just stem)
                | ExApplication _ arg <- versioned nesting._vacant reply -> do
                    given <- argument depth arg
                    aliased <-
                      recorded
                        reply
                        (\naming' -> printf "<applied meta=\"%s\" of=\"%s\">%s</applied>" naming' (escapeXML stem) given)
                    (naming,) <$> lift (spelled aliased)
              Just (naming, Nothing, _) -> (naming,) <$> leaf depth reply
              Nothing -> (,) <$> leaf depth term <*> leaf depth reply
            pure (printf "<recalled of=\"%s\" as=\"%s\"/>" (escapeXML asked) (escapeXML given))
        emitRenamed ::
          Int ->
          Maybe Expression ->
          Expression ->
          Maybe Expression ->
          [(Int, Int)] ->
          IO (Nesting, [String])
        emitRenamed depth form reply source pairs =
          placed at nesting $ do
            origin <- traverse (leaf depth) source
            told <-
              maybe
                (printf "as=\"%s\"" . escapeXML <$> leaf depth reply)
                (\call -> testified depth nesting call reply)
                form
            pure
              ( printf
                  "<renamed %s%s>%s</renamed>"
                  told
                  (maybe "" (printf " from=\"%s\"" . escapeXML) origin :: String)
                  ( concat
                      [printf "<as symbol=\"%s\" by=\"%s\"/>" (sigma old) (sigma new) :: String | (old, new) <- pairs]
                  )
              )
        emitEmptied :: Int -> Expression -> Expression -> IO (Nesting, [String])
        emitEmptied _ name source
          | not (founded nesting._objects source) || isJust (namedLookup name nesting._objects) =
              pure (nesting, [])
        emitEmptied depth name source =
          placed at nesting $ do
            (form, given) <- vacating depth source
            (naming, aliased) <- counted
            modify (first (\nesting' -> nesting'{_objects = namedInsert name aliased nesting'._objects}))
            pure (printf "<emptied meta=\"%s\" %s%s" (escapeXML naming) form (closing "emptied" given))
        emitHeld :: Expression -> Expression -> IO (Nesting, [String])
        emitHeld holder version
          | fromMaybe holder (namedLookup holder nesting._vacant) == version = pure (nesting, [])
          | isJust (namedLookup holder nesting._vacant) =
              pure
                ( nesting
                    { _vacant =
                        (if defined nesting._objects version then namedInsert holder version else namedDelete holder)
                          nesting._vacant
                    , _objects = namedWithout holder nesting._objects
                    , _inscribed = namedWithout holder nesting._inscribed
                    , _attested = statedWithout holder nesting._attested
                    }
                , []
                )
          | defined nesting._objects version =
              pure
                ( nesting
                    { _vacant = namedInsert holder version nesting._vacant
                    , _objects = namedDelete holder nesting._objects
                    , _inscribed = namedDelete holder nesting._inscribed
                    }
                , []
                )
          | otherwise = pure (nesting, [])
    prologue :: Nesting -> [String]
    prologue nesting
      | null nesting._closing = ["<?xml version=\"1.0\" encoding=\"UTF-8\"?>", "<protocol>"]
      | otherwise = []
    rooted :: [(Int, String)] -> [(Int, String)]
    rooted [] = [(-1, "protocol")]
    rooted open = open
    sided :: Int -> Nesting -> (Expression, Expression) -> Naming String
    sided depth _ (_, term@(ExFormation [BiLambda (FnSymbol _)])) = leaf depth term
    sided depth nesting (side@(ExMeta _), _) = spoken depth nesting side
    sided depth _ (_, term) = leaf depth term
    spoken :: Int -> Nesting -> Expression -> Naming String
    spoken depth nesting meta =
      maybe
        (labelled nesting . T.pack <$> lift (spelled meta))
        (leaf depth)
        (namedLookup meta (held nesting))
    held :: Nesting -> Named Expression
    held nesting = Map.findWithDefault Map.empty (opener nesting) nesting._unmarked
    outer :: Int -> Nesting -> Nesting
    outer depth nesting =
      nesting
        { _openedAt = dropWhile ((>= depth) . fst) nesting._openedAt
        , _sources = dropWhile (\(level, _, _) -> level > depth) nesting._sources
        , _unmarked =
            foldr (Map.delete . snd) nesting._unmarked (takeWhile ((>= depth) . fst) nesting._openedAt)
        }
    labelled :: Nesting -> T.Text -> String
    labelled nesting spelling = printf "%s·%d" (T.unpack spelling) (opener nesting)
    stored :: Either Int Bytes -> Nesting -> (String, Nesting)
    stored value nesting =
      ( naming
      , nesting{_datums = Map.insert (opener nesting) index nesting._datums, _held = Just (value, naming)}
      )
      where
        index :: Int
        index = maybe 1 (+ 1) (Map.lookup (opener nesting) nesting._datums)
        naming :: String
        naming = printf "%s·%d" (labelled nesting sigil) index
    opener :: Nesting -> Int
    opener nesting = maybe 0 snd (listToMaybe nesting._openedAt)
    numbered :: Nesting -> (Int, Nesting)
    numbered nesting = (index, nesting{_numbered = Map.insert (opener nesting) index nesting._numbered})
      where
        index :: Int
        index = maybe 1 (+ 1) (Map.lookup (opener nesting) nesting._numbered)
    attesting :: String -> Int -> Nesting -> Expression -> Expression -> Naming String
    attesting word depth nesting object source = printf "<%s %s/>" word <$> testified depth nesting object source
    testified :: Int -> Nesting -> Expression -> Expression -> Naming String
    testified depth nesting object source = do
      origin <- leaf depth source
      stem <- case source of
        ExApplication inner _ -> do
          (current, _) <- get
          traverse (lift . spelled) (namedLookup inner current._objects <|> settled inner)
        _ -> pure Nothing
      case (namedLookup object nesting._objects, namedLookup object nesting._inscribed) of
        (Just name, _) | numeric name -> leaf depth object >>= knownAs origin stem
        (_, Just binding) | nameable object -> knownAs origin stem (T.unpack binding)
        (Just previous@(ExMeta _), _) -> do
          former <- lift (spelled previous)
          fresh origin stem (printf " of=\"%s\"" (escapeXML former))
        _ -> fresh origin stem ""
      where
        knownAs :: String -> Maybe String -> String -> Naming String
        knownAs origin stem kept = do
          modify
            (first (\nesting' -> nesting'{_attested = stated object source kept origin stem nesting'._attested}))
          pure (printf "of=\"%s\" as=\"%s\"" (escapeXML kept) (escapeXML origin))
        fresh :: String -> Maybe String -> String -> Naming String
        fresh origin stem link = do
          (naming, aliased) <- counted
          modify
            ( first
                ( \nesting' ->
                    nesting'
                      { _objects = namedInsert object aliased nesting'._objects
                      , _attested = stated object source naming origin stem nesting'._attested
                      }
                )
            )
          pure (printf "meta=\"%s\"%s as=\"%s\"" (escapeXML naming) link (escapeXML origin))
        settled :: Expression -> Maybe Expression
        settled term@(ExDispatch _ _) = Just term
        settled term@ExRoot = Just term
        settled term@ExXi = Just term
        settled term@(ExMeta _) = Just term
        settled term@(ExFormation [BiLambda (FnSymbol _)]) = Just term
        settled term@(ExFormation [BiDelta _]) = Just term
        settled _ = Nothing
    counted :: Naming (String, Expression)
    counted = do
      (nesting, records) <- get
      let (index, nesting') = numbered nesting
      put (nesting', records)
      pure (printf "%s·%d" (labelled nesting answer) index, alias (opener nesting) index)
    recorded :: Expression -> (String -> String) -> Naming Expression
    recorded term element = do
      (nesting, records) <- get
      let index = maybe 1 (+ 1) (Map.lookup (opener nesting) nesting._parts)
          aliased = ExMeta (T.pack (printf "e·%d·%d" (opener nesting) index))
      put
        ( nesting
            { _parts = Map.insert (opener nesting) index nesting._parts
            , _objects = namedInsert term aliased nesting._objects
            }
        , element (escapeXML (printf "%s·%d" (labelled nesting fragment) index)) : records
        )
      pure aliased
    opaque :: Expression -> Naming Expression
    opaque term = do
      (nesting, records) <- get
      let meta = ExMeta (T.pack (printf "e%d" (nesting._opaque + 1)))
      put
        (nesting{_opaque = nesting._opaque + 1, _objects = namedInsert term meta nesting._objects}, records)
      pure meta
    located :: Int -> Expression -> Naming String
    located depth site = do
      (nesting, _) <- get
      maybe
        (titled depth (abbreviated (held nesting) site) >>= lift . traced)
        pure
        (listToMaybe [naming | (_, built, naming) <- nesting._sources, built == site])
    taken :: Int -> String -> Int -> Expression -> Nesting -> IO (Nesting, [String])
    taken at tag depth term nesting =
      placed at nesting $ do
        body <- coined depth term >>= lift . spelled
        (naming, aliased) <- counted
        modify (first (\nesting' -> nesting'{_objects = namedInsert term aliased nesting'._objects}))
        pure (printf "<%s meta=\"%s\">%s</%s>" tag (escapeXML naming) (escapeXMLText body) tag)
    concluded :: String -> String -> Int -> Expression -> Naming String
    concluded tag marks depth term = do
      body <- leaf depth term
      (naming, aliased) <- counted
      modify
        ( first
            (\nesting -> credited term naming nesting{_objects = namedFormation term aliased nesting._objects})
        )
      pure (printf "<%s meta=\"%s\"%s>%s</%s>" tag (escapeXML naming) marks (escapeXMLText body) tag)
    echoed :: Nesting -> Expression -> Bool
    echoed nesting term = any numeric (namedLookup term nesting._objects) || isJust (namedLookup term nesting._inscribed)
    numeric :: Expression -> Bool
    numeric (ExMeta name) = "n" `T.isPrefixOf` name
    numeric term = term == ExRoot
    credited :: Expression -> String -> Nesting -> Nesting
    credited term naming nesting
      | isJust (namedLookup term nesting._inscribed) || not (nameable term || isJust (denoted term)) =
          nesting
      | otherwise = name `seq` nesting{_inscribed = namedInsert term name nesting._inscribed}
      where
        name :: T.Text
        name = T.pack naming
    inscribed :: Int -> Nesting -> T.Text -> Expression -> Naming String
    inscribed depth nesting spelling term = do
      body <- leaf depth term
      modify (first (credited term (labelled nesting spelling)))
      pure body
    bind :: Int -> Nesting -> T.Text -> Expression -> Naming String
    bind depth nesting spelling term =
      printf "<bound meta=\"%s\">%s</bound>" (escapeXML (labelled nesting spelling)) . escapeXMLText
        <$> inscribed depth nesting spelling term
    leaf :: Int -> Expression -> Naming String
    leaf depth term = titled depth term >>= lift . spelled
    titled :: Int -> Expression -> Naming Expression
    titled depth term = do
      (nesting, _) <- get
      maybe (coined depth term) pure (namedLookup term nesting._objects)
    coined :: Int -> Expression -> Naming Expression
    coined _ term@(ExFormation [BiLambda (FnSymbol _)]) = pure term
    coined _ term@(ExFormation [BiDelta _]) = pure term
    coined depth term@(ExFormation bds) = do
      (nesting, _) <- get
      case copied nesting bds of
        Just (origin, []) -> do
          path <- coined depth origin
          modify (first (\nesting' -> nesting'{_objects = namedInsert term path nesting'._objects}))
          pure path
        _ -> made depth term >>= recorded term
    coined depth term@(ExDispatch inner attr) = do
      head' <- titled depth inner
      if pathed head' then pure (ExDispatch head' attr) else opaque term
    coined depth term@(ExApplication _ _) = do
      (nesting, _) <- get
      let (head', arguments) = chained nesting term
      origin <- leaf depth head'
      given <- mapM (argument depth) arguments
      recorded
        term
        ( \naming -> printf "<applied meta=\"%s\" of=\"%s\">%s</applied>" naming (escapeXML origin) (concat given)
        )
    coined _ term
      | plain term = pure term
      | otherwise = opaque term
    made :: Int -> Expression -> Naming (String -> String)
    made depth (ExFormation bds) = do
      (nesting, _) <- get
      let bds' = case versioned nesting._vacant (ExFormation bds) of
            ExFormation inner -> inner
            _ -> bds
      maybe (anonymous depth bds') (cloned depth) (copied nesting bds')
    made depth term = cloned depth (term, [])
    cloned :: Int -> (Expression, [(Attribute, Expression)]) -> Naming (String -> String)
    cloned depth (origin, bound) = do
      path <- leaf depth origin
      given <-
        mapM (\(attr, value) -> titled depth value >>= lift . attributed (printAttribute attr)) bound
      pure (\naming -> enclosed "formed" (printf "<formed meta=\"%s\"" naming) (path, concat given))
    anonymous :: Int -> [Binding] -> Naming (String -> String)
    anonymous depth bds = do
      parts <- mapM (part depth) bds
      pure (\naming -> gathered "formed" (printf "formed meta=\"%s\"" naming) parts)
    lodging :: Int -> [Attribute] -> String -> Expression -> Naming String
    lodging depth [] tag side = (\body -> printf "<%s>%s</%s>" tag (escapeXMLText body) tag) <$> leaf depth side
    lodging depth path tag side = gathered tag tag <$> mapM (part depth) (maybeToList (lodged path side))
    gathered :: String -> String -> [Either String String] -> String
    gathered tag opening parts
      | null inner = printf "<%s%s/>" opening marks
      | otherwise = printf "<%s%s>%s</%s>" opening marks inner tag
      where
        marks :: String
        marks = concat (lefts parts)
        inner :: String
        inner = concat (rights parts)
    part :: Int -> Binding -> Naming (Either String String)
    part depth (BiTau attr value) = Right <$> (titled depth value >>= lift . attributed (printAttribute attr))
    part _ (BiVoid attr) = pure (Right (printf "<void attr=\"%s\"/>" (escapeXML (printAttribute attr))))
    part _ (BiLambda func) = pure (Left (printf " λ=\"%s\"" (escapeXML (printFunction func))))
    part _ (BiDelta bytes) = Left . printf " Δ=\"%s\"" . escapeXML <$> lift (printed (ExBytes bytes))
    part _ _ = pure (Right "")
    argument :: Int -> Argument -> Naming String
    argument depth (ArTau attr value) = titled depth value >>= lift . attributed (printAttribute attr)
    attributed :: String -> Expression -> IO String
    attributed name ExTermination = pure (printf "<bottom attr=\"%s\"/>" (escapeXML name))
    attributed name value = tagged (kind value) . escapeXMLText <$> spelled value
      where
        tagged :: String -> String -> String
        tagged tag text = printf "<%s attr=\"%s\">%s</%s>" tag (escapeXML name) text tag
    kind :: Expression -> String
    kind (ExFormation [BiLambda (FnSymbol _)]) = "symbol"
    kind (ExFormation [BiDelta _]) = "datum"
    kind (ExBytes _) = "datum"
    kind (ExMeta _) = "meta"
    kind _ = "ref"
    chained :: Nesting -> Expression -> (Expression, [Argument])
    chained nesting term = case versioned nesting._vacant term of
      ExApplication inner@(ExApplication _ _) arg | Nothing <- namedLookup inner nesting._objects -> second (++ [arg]) (chained nesting inner)
      ExApplication inner arg -> (inner, [arg])
      _ -> (term, [])
    parted :: Int -> Expression -> Naming (String, String)
    parted depth term = do
      (nesting, _) <- get
      case versioned nesting._vacant term of
        ExApplication inner arg -> (,) <$> leaf depth inner <*> argument depth arg
        _ -> (,"") <$> leaf depth term
    vacating :: Int -> Expression -> Naming (String, String)
    vacating depth term = do
      (nesting, _) <- get
      case versioned nesting._vacant term of
        ExApplication inner arg -> do
          (form, given) <- vacating depth inner
          (form,) . (given ++) <$> argument depth arg
        ExDispatch inner attr ->
          (,"")
            . (\origin -> printf "of=\"%s\" attr=\"%s\"" (escapeXML origin) (escapeXML (printAttribute attr)))
            <$> leaf depth inner
        other -> (,"") . printf "of=\"%s\"" . escapeXML <$> leaf depth other
    called :: Int -> Expression -> Naming (String, String)
    called depth term = do
      (nesting, _) <- get
      let (object, arguments) = invoked nesting._vacant term
      path <- leaf depth object
      given <- mapM (passed depth) arguments
      pure (path, printf "<with>%s</with>" (concat given))
    closing :: String -> String -> String
    closing _ "" = "/>"
    closing _ "<with></with>" = "/>"
    closing tag given = printf ">%s</%s>" given tag
    sole :: Int -> Expression -> Naming (String, String)
    sole depth term = (,"") <$> leaf depth term
    enclosed :: String -> String -> (String, String) -> String
    enclosed _ opening (origin, "") = printf "%s of=\"%s\"/>" opening (escapeXML origin)
    enclosed tag opening (origin, inner) = printf "%s of=\"%s\">%s</%s>" opening (escapeXML origin) inner tag
    trailed :: Expression -> String
    trailed call = case fst (dispatched call) of
      [] -> ""
      attrs -> printf " dispatch=\"%s\"" (escapeXML (intercalate "." (map printAttribute attrs)))
    invoked :: Named Expression -> Expression -> (Expression, [(Attribute, Expression)])
    invoked vacant = applied . snd . dispatched
      where
        applied :: Expression -> (Expression, [(Attribute, Expression)])
        applied term = case versioned vacant term of
          ExApplication inner (ArTau attr value) -> second (++ [(attr, value)]) (applied inner)
          _ -> (term, [])
    passed :: Int -> (Attribute, Expression) -> Naming String
    passed depth (attr, value) = valued depth value >>= lift . attributed (printAttribute attr)
    valued :: Int -> Expression -> Naming Expression
    valued depth value = do
      (nesting, _) <- get
      case (namedLookup value nesting._objects, symbolic value) of
        (Nothing, Just symbol) -> pure (standing symbol)
        _ -> titled depth value
    symbolic :: Expression -> Maybe Int
    symbolic (ExFormation [BiLambda (FnSymbol idx)]) = Just idx
    symbolic (ExFormation bds) = listToMaybe [body | BiTau AtPhi body <- bds] >>= symbolic
    symbolic (ExApplication _ (ArTau AtPhi body)) = symbolic body
    symbolic _ = Nothing
    spelled :: Expression -> IO String
    spelled (ExFormation [BiLambda (FnSymbol idx)]) = pure (sigma idx)
    spelled (ExFormation [BiDelta bytes]) = printed (ExBytes bytes)
    spelled (ExDispatch inner attr)
      | sigmatic inner = printf "%s.%s" <$> spelled inner <*> pure (printAttribute attr)
    spelled term = printed term
    traced :: Expression -> IO String
    traced ExXi = pure "ξ"
    traced (ExDispatch inner attr) = printf "%s.%s" <$> traced inner <*> pure (printAttribute attr)
    traced term = spelled term
    sigmatic :: Expression -> Bool
    sigmatic (ExFormation [BiLambda (FnSymbol _)]) = True
    sigmatic (ExDispatch inner _) = sigmatic inner
    sigmatic _ = False
    known :: Expression -> Nesting -> Nesting
    known world@(ExFormation bds) nesting =
      nesting
        { _world = world'
        , _shapes =
            Map.fromListWith
              (flip (++))
              [ (shape kept, [(path, kept)])
              | (path, kept) <-
                  breadth [(ExDispatch ExRoot attr, inner) | (attr, ExFormation inner) <- Map.toList world']
              ]
        , _objects = namedInsert world ExRoot nesting._objects
        }
      where
        world' :: Map.Map Attribute Expression
        world' = Map.union (Map.fromList [(attr, value) | BiTau attr value <- bds]) nesting._world
        breadth :: [(Expression, [Binding])] -> [(Expression, [Binding])]
        breadth [] = []
        breadth level =
          [(path, filter (not . rho) inner) | (path, inner) <- level]
            ++ breadth
              [ (ExDispatch path attr, inner')
              | (path, inner) <- level
              , BiTau attr (ExFormation inner') <- inner
              , attr /= AtRho
              ]
    known _ nesting = nesting
    shape :: [Binding] -> [Maybe Attribute]
    shape = sort . map label
      where
        label :: Binding -> Maybe Attribute
        label (BiTau attr _) = Just attr
        label (BiVoid attr) = Just attr
        label _ = Nothing
    rho :: Binding -> Bool
    rho (BiTau AtRho _) = True
    rho (BiVoid AtRho) = True
    rho _ = False
    copied :: Nesting -> [Binding] -> Maybe (Expression, [(Attribute, Expression)])
    copied nesting bds = snd <$> listToMaybe (sortOn fst (mapMaybe matched candidates))
      where
        own :: [Binding]
        own = filter (not . rho) bds
        parents :: [Expression]
        parents = [value | BiTau AtRho value <- bds]
        candidates :: [(Expression, [Binding])]
        candidates = case parents of
          [] -> Map.findWithDefault [] (shape own) nesting._shapes
          value : _ ->
            [ (ExDispatch value attr, filter (not . rho) origin)
            | BiTau attr (ExFormation origin) <- fromMaybe [] (declared value)
            , attr /= AtRho
            ]
        matched :: (Expression, [Binding]) -> Maybe (Int, (Expression, [(Attribute, Expression)]))
        matched (path, kept) = do
          guard (length kept == length own)
          given <- concat <$> uncurry (zipWithM bound) (aligned kept own)
          guard
            ( or (uncurry (zipWith (==)) (aligned kept own))
                || not (null parents) && length given == length [() | BiVoid _ <- kept]
            )
          pure (length given, (path, given))
        declared :: Expression -> Maybe [Binding]
        declared ExRoot = Just [BiTau attr value | (attr, value) <- Map.toList nesting._world]
        declared (ExFormation inner) = Just inner
        declared (ExApplication target _) = declared target
        declared (ExDispatch target attr) = do
          outer' <- declared target
          listToMaybe [inner | BiTau attr' (ExFormation inner) <- outer', attr' == attr]
        declared _ = Nothing
        bound :: Binding -> Binding -> Maybe [(Attribute, Expression)]
        bound (BiVoid attr) (BiTau attr' value)
          | attr == attr' = Just [(attr, value)]
        bound origin binding
          | origin == binding = Just []
          | otherwise = Nothing
    pathed :: Expression -> Bool
    pathed ExRoot = True
    pathed ExXi = True
    pathed (ExMeta _) = True
    pathed (ExDispatch inner _) = pathed inner
    pathed term = sigmatic term
    plain :: Expression -> Bool
    plain ExRoot = True
    plain ExXi = True
    plain ExTermination = True
    plain (ExMeta _) = True
    plain (ExBytes _) = True
    plain _ = False
    sigma :: Int -> String
    sigma = printFunction . FnSymbol
    quoted :: T.Text -> String
    quoted = escapeXML . T.unpack

endEvalXml :: Handle -> IORef Nesting -> Double -> IO ()
endEvalXml handle cursor began = do
  nesting <- readIORef cursor
  mapM_ (hPutStrLn handle) (snd (closed 0 nesting._closing))
  unless (null nesting._closing) $ do
    now <- getMonotonicTime
    let taken = milliseconds began now
    hPutStrLn handle (indentedXml 0 (printf "<msec>%d</msec>" taken))
    hPutStrLn handle (indentedXml 0 (printf "<firings>%d</firings>" nesting._fires))
    hPutStrLn handle (indentedXml 0 (printf "<fps>%d</fps>" (perSecond nesting._fires taken)))
    mapM_ (hPutStrLn handle) (summary nesting._statistics)
    hPutStrLn handle "</protocol>"
  writeIORef cursor nesting{_closing = []}
  where
    summary :: Statistics -> [String]
    summary statistics =
      [indentedXml 0 "<statistics>"]
        ++ [ indentedXml 1 (printf "<lambda λ=\"%s\" firings=\"%d\"/>" (escapeXML (T.unpack key)) count)
           | (key, count) <- sortOn (negate . snd) (Map.toList statistics._lambdaCounts)
           ]
        ++ [ indentedXml 1 (printf "<formations>%d</formations>" statistics._formationCount)
           , indentedXml 1 (printf "<applications>%d</applications>" statistics._applicationCount)
           , indentedXml 1 (printf "<dispatches>%d</dispatches>" statistics._dispatchCount)
           , indentedXml 1 (printf "<loops>%d</loops>" statistics._loopCount)
           , indentedXml 0 "</statistics>"
           ]

commanded :: [String] -> String
commanded command = unwords (map shelled ("phino" : command))
  where
    shelled :: String -> String
    shelled word
      | not (null word) && all safe word = word
      | otherwise = "'" ++ concatMap escaped word ++ "'"
    safe :: Char -> Bool
    safe char = isAlphaNum char || char `elem` ("-_./=:,+@%" :: String)
    escaped :: Char -> String
    escaped '\'' = "'\\''"
    escaped char = [char]

closed :: Int -> [(Int, String)] -> ([(Int, String)], [String])
closed depth open = (kept, [indentedXml level (printf "</%s>" element) | (level, element) <- shut])
  where
    (shut, kept) = span ((>= depth) . fst) open

indented :: Int -> String -> String
indented depth line = replicate (2 * depth) ' ' ++ line

indentedXml :: Int -> String -> String
indentedXml depth = indented (depth + 1)

standing :: Int -> Expression
standing symbol = ExFormation [BiLambda (FnSymbol symbol)]

answer :: T.Text
answer = "𝑛"

sigil :: T.Text
sigil = "𝛿"

fragment :: T.Text
fragment = "𝑒"

found :: Either Int Bytes -> Maybe (Either Int Bytes, String) -> Maybe String
found value (Just (held, naming))
  | value == held = Just naming
found _ _ = Nothing

alias :: Int -> Int -> Expression
alias firing index = ExMeta (T.pack (printf "n·%d·%d" firing index))

encoded :: [B.Builder] -> IO L.ByteString
encoded parts = whole <$ evaluate (L.length whole)
  where
    whole :: L.ByteString
    whole = B.toLazyByteString (mconcat parts)

ending :: B.Builder
ending = case nativeNewline of
  CRLF -> B.string7 "\r\n"
  LF -> B.char7 '\n'

dontSaveEval :: SaveEvalFunc
dontSaveEval _ = pure ()

dontDraftEval :: DraftEvalFunc
dontDraftEval _ = pure (pure ())

data Progress = Progress
  { _began :: Double
  , _told :: Maybe Double
  , _formations :: Int
  , _firings :: Int
  }

emptyProgress :: Double -> Progress
emptyProgress began = Progress began Nothing 0 0

progressed :: IORef Progress -> Double -> (Expression -> IO String) -> SaveEvalFunc -> SaveEvalFunc
progressed cursor interval render record evaluation = do
  record evaluation
  mapM_ reported (sited evaluation)
  where
    sited :: Evaluation -> Maybe (Progress -> Progress, Expression)
    sited (EvFiring _ _ _ site) = Just (\progress -> progress{_firings = progress._firings + 1}, site)
    sited (EvStarted _ Dataization site) = Just (\progress -> progress{_formations = progress._formations + 1}, site)
    sited _ = Nothing
    reported :: (Progress -> Progress, Expression) -> IO ()
    reported (counted, site) = do
      now <- getMonotonicTime
      progress <- counted <$> readIORef cursor
      if maybe True (\told -> now - told >= interval) progress._told
        then do
          locator <- render site
          logInfo
            ( printf
                "Started %d dataizations and fired %d λ functions in %.0fs, now at %s"
                progress._formations
                progress._firings
                (now - progress._began)
                locator
            )
          writeIORef cursor progress{_told = Just now}
        else writeIORef cursor progress

unnamed :: [(Expression, Expression)] -> Expression -> Expression
unnamed names = goExpr
  where
    goExpr :: Expression -> Expression
    goExpr term@(ExMeta _) = fromMaybe term (lookup term names)
    goExpr (ExFormation bds) = ExFormation (map goBinding bds)
    goExpr (ExApplication term arg) = ExApplication (goExpr term) (goArgument arg)
    goExpr (ExDispatch term attr) = ExDispatch (goExpr term) attr
    goExpr term = term
    goBinding :: Binding -> Binding
    goBinding (BiTau attr term) = BiTau attr (goExpr term)
    goBinding bd = bd
    goArgument :: Argument -> Argument
    goArgument (ArTau attr term) = ArTau attr (goExpr term)
