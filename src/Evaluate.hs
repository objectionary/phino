{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}
{-# OPTIONS_GHC -Wno-name-shadowing #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module Evaluate (evaluation) where

import AST
import Builder (buildExpression, buildExpressionThrows)
import Chains (follow, unfired)
import Control.Exception (Exception, Handler (..), catch, catches, evaluate, throwIO, try)
import Control.Monad (foldM, forM_, unless, void, when, (>=>))
import Data.Bool (bool)
import Data.Either (fromRight)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (nub, partition)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.Text as T
import Deps
  ( Evaluation (..)
  , Judgment (Evaluation, Morphing)
  , State (..)
  , dontSaveEval
  , dontSaveStep
  , resited
  )
import Engine (Engine (..))
import Forks
  ( Fabric
  , Refusal (Unnamed, Unripe)
  , Search (Search)
  , Side (Lefthand, Righthand)
  , asked
  , bared
  , forked
  , joined'
  , pending
  , unsearched
  )
import Lambdas
  ( Ending (..)
  , Lambda (..)
  , Line (..)
  , Meta (..)
  , SymbolId
  , cast
  , cursor
  , emptyLambdas
  , freshSlots
  , ignored
  , matched
  , minted
  , rebuilt
  , retraced
  , rewritten
  , sited
  , stayed
  , supply
  , symbolIndex
  , symbolized
  , terminators
  , thrown
  )
import Matcher (MetaValue (..), Subst (..), combine, substEmpty, substSingle, substSlot)
import qualified Matcher
import Morph
  ( Answer (..)
  , Budget (..)
  , Coin (..)
  , Firing (..)
  , Kept (..)
  , Kindred
  , ReduceContext (..)
  , ReduceException (..)
  , Steps (..)
  , adopted
  , announced
  , answering
  , argued
  , awaited
  , borrowing
  , called
  , charged
  , claim
  , closedSource
  , coined
  , counted
  , culprit
  , declaring
  , deeper
  , doubting
  , echoed
  , effacing
  , ended
  , fired
  , followed
  , forced
  , halted
  , isLambda
  , kindle
  , kindred
  , lambda
  , merging
  , minting
  , morphing
  , noted
  , opening
  , overseen
  , placed
  , planting
  , recalled
  , remember
  , remembered
  , remembering
  , resolvingWith
  , retained
  , retracing
  , rewriting
  , settled
  , shedded
  , silenced
  , sourcing
  , spell
  , starved
  , struck
  , suppliedBy
  , tracking
  , unparked
  , unstated
  , unveiled
  , voided
  , withOrigins
  )
import Printer (printExpression, printFunction)
import Rewriter (RewriteException)
import Rule (RuleContext (RuleContext))
import qualified Sides
import Text.Printf (printf)
import Voids (bottomed, literal, originalName)
import qualified Yaml as Y

evaluation :: ReduceContext -> State -> Expression -> Expression -> IO (Expression, State)
evaluation asked state form univ = case form of
  ExFormation bds
    | not (any isLambda bds) -> pure (form, state)
    | otherwise -> case lambda bds of
        Just (func, args) -> do
          (raw, state') <- symbol func form worked args univ state ctx
          (normal, _, raiser) <- resolvingWith state'._raiser raw ((univ, Nothing) :| []) ctx
          pure (normal, state'{_raiser = raiser})
        Nothing -> case unknown bds of
          Just idx -> opaque idx
          Nothing ->
            throwIO
              (userError "Function evaluate() expects a formation with a single λ binding naming a function")
  _ -> throwIO (userError "Function evaluate() expects a formation")
  where
    ctx :: ReduceContext
    ctx = asked{_working = Nothing}
    worked :: Expression
    worked = fromMaybe form asked._working
    unknown :: [Binding] -> Maybe Int
    unknown bindings = case partition isLambda bindings of
      ([BiLambda (FnSymbol idx)], _) -> Just idx
      _ -> Nothing
    opaque :: Int -> IO (Expression, State)
    opaque idx = do
      unless (name `elem` ctx._parked) (ctx._saveEval (EvOpaque ctx._nesting idx ctx._judgment worked))
      throwIO (Stuck name)
      where
        name :: T.Text
        name = T.pack (printFunction (FnSymbol idx))

data Raise = Raise
  deriving stock (Show)
  deriving anyclass (Exception)

symbol ::
  T.Text ->
  Expression ->
  Expression ->
  Expression ->
  Expression ->
  State ->
  ReduceContext ->
  IO (Expression, State)
symbol func form whole self univ state caller = case matched caller._symbolic func of
  Nothing -> do
    when (func `elem` caller._raising) (throwIO Raise)
    unless
      (func `elem` caller._parked)
      (caller._saveEval (EvStuck caller._nesting func caller._judgment whole))
    throwIO (Stuck func)
  Just entry -> do
    charged caller
    tracking caller (\chains -> unfired chains form self >> unfired chains whole self)
    known <- recalled caller._memo form caller._steps._spent
    maybe (kindred caller form >>= either (made entry) adopting) told known
  where
    carrying :: Answer -> State -> State
    carrying (Answer _ _ shade) current = current{_raiser = shade}
    carrying _ current = current{_raiser = Nothing}
    adopting :: (Kindred, Map Int Int, Map Int [(Expression, Expression)]) -> IO (Expression, State)
    adopting kin = do
      caller._saveEval (EvFiring caller._nesting func caller._judgment caller._site)
      answer <- adopted caller kin form
      let (first', _, _) = kin
      followed caller form first' (ended answer)
      planting
        caller
        (case answer of Fabricated _ -> "*" <> func; _ -> func)
        form
        (ended answer)
        (ended answer)
      let ctx = caller{_nesting = caller._nesting + 1}
      shown ctx._nesting answer
      attributed ctx answer
      closed answer
      pure (ended answer, carrying answer state)
    made :: Lambda -> Maybe Expression -> IO (Expression, State)
    made entry early = do
      stamp <- counted caller._memo
      exhausted <- starved caller._memo
      caller._saveEval (EvFiring caller._nesting func caller._judgment caller._site)
      memo <- borrowing caller._memo
      let ctx = caller{_nesting = caller._nesting + 1, _raising = terminators caller._symbolic, _memo = memo}
      outcome <- try $ overseen ctx $ raised ctx $ do
        (bound, dataized, conditions) <-
          foldM (down ctx) (substEmpty, state{_raisers = Map.empty}, []) entry._dataized
        (bound', morphed, normals) <-
          foldM
            (through ctx (joining entry._ending) "morph" (const (still pure)))
            (bound, dataized, [])
            entry._morphed
        (bound'', undressed, normals') <-
          foldM
            (through ctx (joining entry._ending) "undress" peeled)
            (bound', morphed, normals)
            entry._undressed
        branches <- sides entry._ending
        let firing = Firing func (reverse conditions) (reverse normals' ++ branches) (unread entry)
        known <- remembered caller firing
        (answer, state') <- case known of
          Nothing -> worked ctx entry firing bound'' undressed
          Just (first, answer) -> do
            doubting ctx (form : normals') answer
            suppliedBy ctx (Just form) answer
            maybe
              (claim caller._memo firing (Just form) answer >> shown ctx._nesting answer)
              (\call -> recited ctx._nesting call answer)
              first
            pure (answer, undressed)
        cached <- withOrigins ctx form answer
        when (isNothing known) (remember memo firing (Just form) cached)
        (cached, state') <$ kindle caller._sides memo early form firing cached
      case outcome of
        Right (answer, state') -> do
          retained caller._memo form stamp (Answered answer)
          planting
            caller
            (case answer of Fabricated _ -> "*" <> func; _ -> func)
            form
            (ended answer)
            (ended answer)
          when (isJust caller._memo) (caller._saveEval (EvMemoized (caller._nesting + 1) form (ended answer)))
          closed answer
          pure (ended answer, carrying answer state'{_raisers = state._raisers})
        Left failure -> do
          exhausted' <- starved caller._memo
          mapM_ (retained caller._memo form stamp) (kept (exhausted' /= exhausted) (escaped failure))
          mapM_ (caller._saveEval . EvStuckOn (caller._nesting + 1)) (stranded failure)
          throwIO (escaped failure)
    worked :: ReduceContext -> Lambda -> Firing -> Subst -> State -> IO (Answer, State)
    worked ctx entry firing@(Firing _ operands _ _) bound state' = do
      let fixed =
            Set.fromList
              [ meta._name
              | (meta, source) <- entry._dataized ++ entry._morphed ++ entry._undressed
              , closedSource False source
              ]
      ((lined, state''), _) <- foldM (passing ctx entry) ((bound, state'), fixed) entry._lines
      (answer, state''') <- concluded ctx entry operands lined state''
      minting caller firing answer
      attributed ctx answer
      pure (answer, state''')
    attributed :: ReduceContext -> Answer -> IO ()
    attributed ctx answer = do
      known <- remembering ctx._facts form
      when (known && spoken (ended answer)) (noted ctx (ended answer) form)
    spoken :: Expression -> Bool
    spoken (ExFormation [BiLambda _]) = False
    spoken (ExFormation _) = True
    spoken _ = False
    unread :: Lambda -> Maybe Expression
    unread entry
      | Just _ <- caller._memo
      , Answering template <- entry._ending
      , not (null (freshSlots template))
      , ExFormation bds <- self
      , all ((/= ExXi) . snd) (entry._dataized ++ entry._morphed ++ entry._undressed)
      , bindings@(_ : _) <- ignored entry bds =
          Just (ExFormation bindings)
    unread _ = Nothing
    sides :: Ending -> IO [Expression]
    sides (Answering _) = pure []
    sides (Joining _ left right _) = traverse keyed [left, right]
    keyed :: Expression -> IO Expression
    keyed side@(ExMeta _) = pure side
    keyed side = operand side
    passing ::
      ReduceContext -> Lambda -> ((Subst, State), Set T.Text) -> Line -> IO ((Subst, State), Set T.Text)
    passing caller' entry inputs@(held@(bound, state'), fixed) item = case item of
      Dataized meta source -> (,fixed) <$> lowered (context source) held meta source
      Cast one first two second -> casting caller' inputs (one, first) (two, second)
      Morphed meta source -> using meta source (\ctx -> reduced ctx side held meta source)
      Evaluated meta source -> using meta source (\ctx -> evaluated ctx entry._ending held meta source)
      Deferred meta source -> using meta source (\ctx -> deferred ctx side held meta source)
      Stayed meta source -> using meta source (\ctx -> reshaped ctx side "stay" (still (staying ctx)) meta source held)
      Rewritten meta source rules -> using meta source (\ctx -> reshaped ctx side "rewrite" (ruled ctx rules) meta source held)
      Symbolized meta source -> using meta source (\ctx -> reshaped ctx side "symbolize" (still (masked ctx)) meta source held)
      Undressed meta source -> using meta source (\ctx -> reshaped ctx side "undress" (peeled ctx) meta source held)
      where
        side = joining entry._ending
        context :: Meta -> ReduceContext
        context source = sourcing (Set.member source._name fixed) caller'
        using :: Meta -> Meta -> (ReduceContext -> IO (Subst, State)) -> IO ((Subst, State), Set T.Text)
        using meta source work = do
          let ctx = context source
          term <- buildExpressionThrows (ExMeta source._name) bound
          result <-
            if thrown ctx._raising term
              then do
                ctx._saveEval (EvBound ctx._nesting (ExMeta meta._name) term)
                (,state') <$> bind meta (MvExpression term) bound
              else work ctx
          pure (result, inherit meta [source] fixed)
        staying ctx term = do
          let stay = awaited ctx . evaluate . built . stayed
          made <- stay term
          made <$ rewriting ctx stay term made
    inherit :: Meta -> [Meta] -> Set T.Text -> Set T.Text
    inherit meta sources fixed =
      if all (\source -> Set.member source._name fixed) sources
        then Set.insert meta._name fixed
        else fixed
    shown :: Int -> Answer -> IO ()
    shown depth (Answer built normal _) = do
      caller._saveEval (EvBuilt depth built)
      caller._saveEval (EvAnswer depth normal)
    shown depth (Joined normal) = caller._saveEval (EvTaken depth normal)
    shown depth (Fabricated normal) = caller._saveEval (EvTaken depth normal)
    shown depth Raised = caller._saveEval (EvTaken depth ExTermination)
    raised :: ReduceContext -> IO (Answer, State) -> IO (Answer, State)
    raised ctx work = catch work (\Raise -> (Raised, state) <$ shown ctx._nesting Raised)
    raising :: ReduceContext -> Expression -> IO ()
    raising ctx term = when (maybe False (thrown ctx._raising) (walked term)) (throwIO Raise)
    kept :: Bool -> ReduceException -> Maybe Kept
    kept _ (Looping term) = Just (Looped term)
    kept _ (LoopingAt term _ _) = Just (Looped term)
    kept starving (Stuck name) = Just (Stalled name (least starving))
    kept starving (StuckAt name _ _) = Just (Stalled name (least starving))
    kept _ _ = Nothing
    least :: Bool -> Int
    least True = caller._steps._spent
    least False = 0
    stranded :: ReduceException -> Maybe T.Text
    stranded (Stuck name) = Just name
    stranded (StuckAt name _ _) = Just name
    stranded _ = Nothing
    escaped :: ReduceException -> ReduceException
    escaped (Diverged name) = Stuck name
    escaped failure = failure
    told :: Kept -> IO (Expression, State)
    told (Answered answer) = do
      doubting caller [form] answer
      caller._saveEval (EvFiring caller._nesting func caller._judgment caller._site)
      suppliedBy caller (Just form) answer
      recited (caller._nesting + 1) form answer
      closed answer
      pure (ended answer, carrying answer state)
    told (Looped term) = do
      caller._saveEval (EvFiring caller._nesting func caller._judgment caller._site)
      caller._saveEval (EvLooped (caller._nesting + 1) caller._judgment term caller._site Nothing)
      throwIO (Looping term)
    told (Stalled name _) = do
      caller._saveEval (EvFiring caller._nesting func caller._judgment caller._site)
      caller._saveEval (EvStall (caller._nesting + 1) name)
      throwIO (Stuck name)
    closed :: Answer -> IO ()
    closed answer = caller._saveEval (EvEvaluated (caller._nesting + 1) form (ended answer))
    recited :: Int -> Expression -> Answer -> IO ()
    recited depth term answer = do
      caller._saveEval (EvRecalled depth term (ended answer))
      shown depth answer
    down ::
      ReduceContext ->
      (Subst, State, [Either Int Bytes]) ->
      (Meta, Expression) ->
      IO (Subst, State, [Either Int Bytes])
    down caller' (bound, state', conditions) (meta, term) = do
      let ctx = sourcing (closedSource False term) caller'
      placed <- operand term
      raising ctx placed
      (datum, bound', state'') <- brought ctx bound state' meta term placed
      pure (bound', state'', datum : conditions)
    lowered :: ReduceContext -> (Subst, State) -> Meta -> Meta -> IO (Subst, State)
    lowered ctx (bound, state') meta source = do
      term <- buildExpressionThrows (ExMeta source._name) bound
      raising ctx term
      (_, bound', state'') <- brought ctx bound state' meta (ExMeta source._name) term
      pure (bound', state'')
    brought ::
      ReduceContext ->
      Subst ->
      State ->
      Meta ->
      Expression ->
      Expression ->
      IO (Either Int Bytes, Subst, State)
    brought ctx bound state' meta origin term = do
      (value, came) <-
        unparked
          ( ctx._reduce
              univ
              ctx{_site = origin}
              term
              state'{_manufactured = Nothing, _stuck = Nothing, _copies = []}
          )
      let state'' = came{_copies = state'._copies}
      case value of
        Nothing -> throwIO (Stuck (fromMaybe func state''._stuck))
        Just bytes -> do
          let datum = maybe (Right bytes) Left state''._manufactured
          mapM_ (placed caller._memo (fromMaybe term (walked term))) state''._manufactured
          ctx._saveEval (EvData ctx._nesting meta._spelling origin datum)
          bound' <- bind meta (MvBytes bytes) bound
          pure (datum, bound', state'')
    through ::
      ReduceContext ->
      Bool ->
      T.Text ->
      (ReduceContext -> State -> Expression -> IO (Expression, State)) ->
      (Subst, State, [Expression]) ->
      (Meta, Expression) ->
      IO (Subst, State, [Expression])
    through caller' side block change (bound, state', normals) (meta, term) = do
      let ctx = sourcing (closedSource False term) caller'
      placed <- operand term
      ((normal, shaped), state''') <- blanked side ((ExTermination, ExTermination), unblamed state') $ do
        (normal, state'') <- morphing univ ctx{_site = term} placed (unblamed state')
        (shaped, state''') <- change ctx state'' normal
        pure ((normal, shaped), state''')
      ctx._saveEval
        ( if shaped == normal
            then EvTerm ctx._nesting meta._spelling Morphing term normal
            else EvReshaped ctx._nesting meta._spelling block term shaped
        )
      (bound', state'''') <- hold meta shaped (bound, state''')
      pure (bound', state'''', shaped : normals)
    reduced :: ReduceContext -> Bool -> (Subst, State) -> Meta -> Meta -> IO (Subst, State)
    reduced ctx side (bound, state') meta source = do
      term <- buildExpressionThrows (ExMeta source._name) bound
      (normal, state'') <-
        blanked
          side
          (ExTermination, unblamed state')
          (morphing univ ctx{_site = ExMeta source._name} term (blaming source state'))
      ctx._saveEval (EvTerm ctx._nesting meta._spelling Morphing (ExMeta source._name) normal)
      hold meta normal (bound, state'')
    reshaped ::
      ReduceContext ->
      Bool ->
      T.Text ->
      (State -> Expression -> IO (Expression, State)) ->
      Meta ->
      Meta ->
      (Subst, State) ->
      IO (Subst, State)
    reshaped ctx side block change meta source (bound, state') = do
      kept <- buildExpressionThrows (ExMeta source._name) bound
      (term, state'') <-
        blanked side (ExTermination, unblamed state') (change (blaming source state') kept)
      tracking ctx (\chains -> follow (const Nothing) chains kept term)
      ctx._saveEval
        ( if term == kept
            then EvBound ctx._nesting (ExMeta meta._name) term
            else EvReshaped ctx._nesting meta._spelling block (ExMeta source._name) term
        )
      hold meta term (bound, state'')
    casting ::
      ReduceContext ->
      ((Subst, State), Set T.Text) ->
      (Meta, Meta) ->
      (Meta, Meta) ->
      IO ((Subst, State), Set T.Text)
    casting ctx inputs@((bound, _), _) (one, first) (two, second) = do
      left <- buildExpressionThrows (ExMeta first._name) bound
      right <- buildExpressionThrows (ExMeta second._name) bound
      case (cast left right, cast right left) of
        (Just made, _) -> merging ctx [right] made >> molded one first second made inputs >>= kept two second right
        (_, Just made) -> merging ctx [left] made >> kept one first left inputs >>= molded two second first made
        _ -> kept one first left inputs >>= kept two second right
      where
        kept ::
          Meta -> Meta -> Expression -> ((Subst, State), Set T.Text) -> IO ((Subst, State), Set T.Text)
        kept meta source term ((held, state''), fixed) = do
          ctx._saveEval (EvBound ctx._nesting (ExMeta meta._name) term)
          (,inherit meta [source] fixed) <$> hold meta term (held, blaming source state'')
        molded ::
          Meta ->
          Meta ->
          Meta ->
          Expression ->
          ((Subst, State), Set T.Text) ->
          IO ((Subst, State), Set T.Text)
        molded meta source shape made (held, fixed) = do
          ctx._saveEval (EvCast ctx._nesting meta._spelling (ExMeta source._name) (ExMeta shape._name) made)
          (,inherit meta [source, shape] fixed) <$> hold meta made held
    still :: (Expression -> IO Expression) -> State -> Expression -> IO (Expression, State)
    still change state' term = (,state') <$> change term
    peeled :: ReduceContext -> State -> Expression -> IO (Expression, State)
    peeled ctx state' term@(ExFormation bds)
      | dressed bds = do
          let taken = ExDispatch term AtPhi
          ctx._saveEval (EvUndressed ctx._nesting taken)
          deep <- deeper ctx{_judgment = Morphing, _site = taken}
          (normal, state'') <- morphing univ deep taken state'
          peeled deep state'' normal
    peeled _ state' term = pure (term, state')
    dressed :: [Binding] -> Bool
    dressed bds = case filter ((/= Just AtRho) . attributeFromBinding) bds of
      [BiTau AtPhi _] -> True
      _ -> False
    masked :: ReduceContext -> Expression -> IO Expression
    masked ctx term = do
      declares <- declaring ctx
      (stood, known, spent) <-
        awaited ctx
          . evaluate
          . (\made@(stood, known, _) -> built stood `seq` length known `seq` made)
          . symbolized ctx._symbolic declares term
          =<< readIORef ctx._minted
      writeIORef ctx._minted spent
      mapM_ (\(fresh, bytes) -> ctx._saveEval (EvSymbolized ctx._nesting fresh bytes)) known
      struck ctx._memo [(fresh, Datum bytes) | (fresh, bytes) <- known]
      spell ctx._memo known
      stood <$ merging ctx [term] stood
    ruled :: ReduceContext -> [Y.Rule] -> State -> Expression -> IO (Expression, State)
    ruled ctx rules state' term = do
      (made, trace) <- awaited ctx (rewritten context rules term)
      forM_ trace (rebuilt >=> shedded ctx)
      (made, if isJust trace then unblamed state' else state')
        <$ unless
          (bottomless made)
          ( forM_
              trace
              (\found -> retracing ctx (\plain -> awaited ctx . retraced context plain found term) term)
          )
      where
        context :: RuleContext
        context = RuleContext ctx._buildTerm ctx._universe ctx._engine._normal False
    evaluated :: ReduceContext -> Ending -> (Subst, State) -> Meta -> Meta -> IO (Subst, State)
    evaluated ctx ending (bound, state') meta source = do
      term <- buildExpressionThrows (ExMeta source._name) bound
      (answer, state'') <-
        blanked
          (joining ending)
          (ExTermination, unblamed state')
          (kindled ctx ending (ExMeta source._name) (blaming source state') term)
      ctx._saveEval
        ( if answer == term
            then EvBound ctx._nesting (ExMeta meta._name) term
            else EvTerm ctx._nesting meta._spelling Evaluation (ExMeta source._name) answer
        )
      hold meta answer (bound, state'')
    kindled :: ReduceContext -> Ending -> Expression -> State -> Expression -> IO (Expression, State)
    kindled _ _ _ state' term@(ExFormation [BiLambda (FnSymbol _)]) = pure (term, state')
    kindled _ (Joining _ _ _ (Just _)) _ state' term@(ExFormation bds) | pending bds = pure (term, state')
    kindled ctx _ site state' term@(ExFormation bds) = do
      held <- owned ctx term bds
      if held then pure (term, state') else fire ctx site state' term
    kindled _ Joining{} _ state' term = pure (term, state')
    kindled ctx _ site state' term = fire ctx site state' term
    owned :: ReduceContext -> Expression -> [Binding] -> IO Bool
    owned ctx term bds =
      maybe
        False
        (\voids -> any (`notElem` (AtRho : voids)) [attr | BiTau attr _ <- bds, not (cactus attr)])
        <$> voided ctx term
    cactus :: Attribute -> Bool
    cactus (AtLabel label) = "🌵" `T.isSuffixOf` label
    cactus _ = False
    fire :: ReduceContext -> Expression -> State -> Expression -> IO (Expression, State)
    fire _ _ state' ExTermination = pure (ExTermination, state')
    fire ctx site state' term@(ExFormation _) = fired univ ctx site state' term
    fire _ _ _ _ = throwIO (Stuck func)
    named :: Attribute -> Binding -> Bool
    named attr (BiTau attr' _) = attr == attr'
    named _ _ = False
    deferred :: ReduceContext -> Bool -> (Subst, State) -> Meta -> Meta -> IO (Subst, State)
    deferred ctx side (bound, state') meta source = do
      term <- buildExpressionThrows (ExMeta source._name) bound
      answer <-
        blanked side ExTermination (fromMaybe term <$> postponing ctx state' (ExMeta source._name) term)
      ctx._saveEval (EvBound ctx._nesting (ExMeta meta._name) answer)
      hold meta answer (bound, blaming source state')
    postponing :: ReduceContext -> State -> Expression -> Expression -> IO (Maybe Expression)
    postponing ctx state' site (ExFormation bds)
      | copied bds = do
          voids <- voided (silenced dontSaveEval ctx) (ExFormation bds)
          known <- mapM (\bd -> if argument voids bd then resolved bd else pure bd) bds
          if any bare known
            then bool (Just <$> postponed known) (pure Nothing) =<< recursive
            else pure Nothing
      where
        recursive :: IO Bool
        recursive
          | ctx._acyclic = do
              quiet <- unstated reading
              outcome <- try (settled (ExDispatch (ExFormation bds) AtPhi) univ state' quiet)
              case outcome of
                Right (body, _) | atomic body -> isJust <$> echoed body ctx{_maxLoops = 0}
                Left failure | Just budget <- fatal failure -> halted ctx budget
                _ -> pure False
          | otherwise = pure False
        atomic :: Expression -> Bool
        atomic (ExFormation inner) = any isLambda inner
        atomic _ = False
        copied :: [Binding] -> Bool
        copied bds = boxed bds && not (any void bds) && or [not (formed body) | BiTau AtPhi body <- bds]
          where
            void :: Binding -> Bool
            void (BiVoid _) = True
            void _ = False
            formed :: Expression -> Bool
            formed (ExFormation _) = True
            formed _ = False
        argument :: Maybe [Attribute] -> Binding -> Bool
        argument Nothing _ = True
        argument (Just voids) (BiTau attr _) = attr `elem` voids
        argument _ _ = False
        bare :: Binding -> Bool
        bare (BiTau attr (ExFormation [BiLambda (FnSymbol _)])) = attr /= AtPhi && attr /= AtRho
        bare _ = False
        resolved :: Binding -> IO Binding
        resolved bd@(BiTau attr body)
          | attr /= AtPhi && attr /= AtRho && reducible body = do
              placed <- ctx._engine._contextualize body (ExFormation (filter (not . named attr) bds))
              quiet <- unstated reading
              outcome <- try (settled placed univ state' quiet)
              case outcome of
                Right (sole@(ExFormation [BiLambda (FnSymbol _)]), _) -> pure (BiTau attr sole)
                Left failure | Just budget <- fatal failure -> halted ctx budget
                _ -> pure bd
        resolved bd = pure bd
        reducible :: Expression -> Bool
        reducible (ExDispatch _ _) = True
        reducible (ExApplication _ _) = True
        reducible _ = False
        reading :: ReduceContext
        reading =
          silenced
            sharing
            ctx
              { _symbolic = emptyLambdas
              , _memo = Nothing
              , _tally = Nothing
              , _acyclic = False
              , _saveStep = dontSaveStep
              }
        sharing :: Evaluation -> IO ()
        sharing (EvShared _ name value) = ctx._saveEval (EvShared ctx._nesting name value)
        sharing record@EvHeld{} = ctx._saveEval record
        sharing _ = pure ()
        postponed :: [Binding] -> IO Expression
        postponed known = do
          call <-
            called univ ctx (ExFormation bds) known
              >>= traverse (argued univ ctx state' site (ExFormation bds) known)
          fresh <- coined caller
          let copy = ExFormation known
              origin = ExDispatch site AtPhi
          struck ctx._memo [(fresh, Postponed Morphing copy call origin)]
          ctx._saveEval (EvDeferred ctx._nesting fresh Morphing copy call origin)
          pure (ExFormation [BiLambda (FnSymbol fresh)])
    postponing _ _ _ _ = pure Nothing
    concluded :: ReduceContext -> Lambda -> [Either Int Bytes] -> Subst -> State -> IO (Answer, State)
    concluded ctx entry operands bound state' = case entry._ending of
      Answering template -> answered ctx template operands bound state'
      Joining on left right fallback ->
        merged ctx bound (zip (map (_name . fst) entry._dataized) operands) on left right fallback state'
    answered ::
      ReduceContext -> Expression -> [Either Int Bytes] -> Subst -> State -> IO (Answer, State)
    answered ctx template operands bound state' = do
      spent <- readIORef ctx._minted
      (fresh, next) <- either throwIO pure (supply spent >>= minted template)
      symbolic <- foldM mint bound fresh
      built <- buildExpressionThrows template symbolic
      let indices = map (symbolIndex . snd) fresh
      writeIORef ctx._minted $! cursor next
      mapM_ (\idx -> ctx._saveEval (EvMinted ctx._nesting idx operands)) indices
      struck ctx._memo [(idx, Stamped) | idx <- indices]
      answering ctx [term | let { Subst known = symbolic }, MvExpression term <- Map.elems known] built
      planting caller func form built built
      ctx._saveEval (EvBuilt ctx._nesting built)
      let Subst bindings = symbolic
          shadow (Matcher.Named name) (MvExpression term) = MvExpression (Map.findWithDefault term name state'._raisers)
          shadow _ value = value
          marked = literal template
          shadows =
            Map.insert
              (Matcher.Named originalName)
              (MvExpression (ExMeta originalName))
              (Map.mapWithKey shadow bindings)
          source
            | marked == template && Map.null state'._raisers = Nothing
            | otherwise = either (const Nothing) Just (buildExpression marked (Subst shadows))
      (normal, state'') <-
        settled built univ state'{_raiser = source}
          =<< opening Morphing ctx{_saveEval = ctx._saveEval . resited ctx._site built}
      ctx._saveEval (EvAnswer ctx._nesting normal)
      pure (Answer built normal state''._raiser, state'')
    merged ::
      ReduceContext ->
      Subst ->
      [(T.Text, Either Int Bytes)] ->
      Either Meta Expression ->
      Expression ->
      Expression ->
      Maybe Fabric ->
      State ->
      IO (Answer, State)
    merged ctx bound operands on left right fallback state' = do
      condition <- weighed operands on
      (one, state'') <- reached ctx bound left state'
      (two, state''') <- reached ctx bound right state''
      spent <- readIORef ctx._minted
      let raised = case filter (thrown ctx._raising) [one, two] of
            [side] -> Just side
            _ -> Nothing
          stopped :: Expression -> Expression
          stopped side
            | Just side == raised = ExTermination
            | otherwise = side
      joint <- compared ctx (stopped one) (stopped two) spent
      case joint of
        Right ((spelt, made, bottom, spent'), shown) -> do
          writeIORef ctx._minted spent'
          (term, names) <- Sides.veiled ctx._sides shown spelt
          effacing ctx [] (map snd names)
          merging ctx [stopped one, stopped two] term
          let guarding =
                [ side
                | null made
                , term /= ExTermination
                , (side, ExTermination) <- [(Lefthand, stopped one), (Righthand, stopped two)]
                ]
          blame <- case raised of
            Just side -> pure (Just side)
            Nothing
              | culpable guarding made bottom ->
                  culprit ctx (stopped one, state''._raiser) (stopped two, state'''._raiser)
              | otherwise -> pure Nothing
          mapM_
            ( \(fresh, pair) ->
                ctx._saveEval
                  (EvJoined ctx._nesting (either (Left . _spelling) Right on) condition fresh pair bottom blame)
            )
            made
          struck
            ctx._memo
            [ ( fresh
              , Joint
                  (fromRight (ExFormation [either (BiLambda . FnSymbol) BiDelta condition]) on)
                  condition
                  pair
                  bottom
                  blame
              )
            | (fresh, pair) <- made
            ]
          mapM_ (uncurry (announced ctx)) names
          mapM_
            ( \side ->
                ctx._saveEval
                  ( if side == Lefthand
                      then EvAssumed ctx._nesting (left, one) (right, two)
                      else EvAssumed ctx._nesting (right, two) (left, one)
                  )
            )
            (bared (stopped one) (stopped two))
          mapM_
            ( \side ->
                ctx._saveEval
                  (EvGuarded ctx._nesting (either (Left . _spelling) Right on) (left, one) (right, two) side blame)
            )
            guarding
          ctx._saveEval (EvTaken ctx._nesting term)
          pure (Joined term, state''')
        Left path -> do
          leftName <- Sides.named ctx._sides one
          rightName <- Sides.named ctx._sides two
          fabric <- case fallback of
            Nothing -> pure (Left Unnamed)
            Just names -> do
              look <- leading ctx
              awaited
                ctx
                (forked look names (sited' form) condition (leftName, one) (rightName, two) >>= evaluate . fabricated)
          case fabric of
            Right term -> do
              announced ctx leftName one
              announced ctx rightName two
              ctx._saveEval
                (EvFabricated ctx._nesting (left, one) (right, two) [(leftName, one), (rightName, two)] term)
              pure (Fabricated term, state''')
            Left (Unripe side place) -> do
              ctx._saveEval (EvUnripe ctx._nesting (left, one) (right, two) side place)
              throwIO (Diverged func)
            Left refusal -> do
              ctx._saveEval (EvDiverged ctx._nesting (left, one) (right, two) path refusal)
              throwIO (Diverged func)
    compared ::
      ReduceContext ->
      Expression ->
      Expression ->
      Int ->
      IO (Either [Attribute] ((Expression, [(Int, (Int, Int))], Maybe Int, Int), [Expression]))
    compared ctx one two spent = go ctx._maxCycles
      where
        go ::
          Int -> IO (Either [Attribute] ((Expression, [(Int, (Int, Int))], Maybe Int, Int), [Expression]))
        go rest = do
          worth <- Sides.worths ctx._engine._normal ctx._sides
          joint <- awaited ctx (evaluate (joined' worth one two spent))
          case joint of
            Right (_, waiting@(_ : _), _) -> mapM_ (if rest > 0 then ripening else Sides.shelved ctx._sides) waiting >> go (rest - 1)
            Right (made, [], shown) -> Right (made, shown) <$ awaited ctx (evaluate (sealed made))
            Left path -> Left path <$ evaluate (length path)
        ripening :: T.Text -> IO ()
        ripening name =
          attempted (throwIO . OutOfSteps) (forced ctx{_saveEval = ctx._saveEval . given} (ExMeta name))
            >>= maybe (Sides.barren ctx._sides name) (const (pure ()))
          where
            given :: Evaluation -> Evaluation
            given record@EvExceeded{} = resited ctx._site (ExMeta name) record
            given record@EvOversized{} = resited ctx._site (ExMeta name) record
            given record = record
    leading :: ReduceContext -> IO ((Expression -> Bool) -> Expression -> IO Search)
    leading ctx = sought <$> newIORef Map.empty
      where
        sought ::
          IORef (Map Expression [Expression]) -> (Expression -> Bool) -> Expression -> IO Search
        sought known wanted start = do
          rest <- newIORef ctx._steps._limit
          kept <- newIORef =<< readIORef known
          missing <- newIORef False
          round rest kept missing Map.empty
          where
            round ::
              IORef Int ->
              IORef (Map Expression [Expression]) ->
              IORef Bool ->
              Map Expression [Expression] ->
              IO Search
            round rest kept missing before = do
              current <- newIORef Map.empty
              rings <- newIORef Set.empty
              guesses <- newIORef 0
              found <- walk current rings guesses
              left <- readIORef rest
              if left < 0
                then pure (Search False found)
                else do
                  after <- readIORef current
                  heads <- readIORef rings
                  if all (unchanged after) heads
                    then do
                      stable <- readIORef kept
                      let complete = Set.null heads
                      uncertain <- readIORef missing
                      unless uncertain (writeIORef known (if complete then Map.union after stable else stable))
                      pure (Search (complete && not uncertain) found)
                    else awaited ctx (round rest kept missing after)
              where
                unchanged :: Map Expression [Expression] -> Expression -> Bool
                unchanged after term = Set.fromList (previous term) == Set.fromList (Map.findWithDefault [] term after)
                previous :: Expression -> [Expression]
                previous term = Map.findWithDefault [] term before
                walk ::
                  IORef (Map Expression [Expression]) -> IORef (Set Expression) -> IORef Int -> IO [Expression]
                walk current rings guesses = goTerm Set.empty start >>= goChain Set.empty
                  where
                    goChain :: Set Expression -> [Expression] -> IO [Expression]
                    goChain _ [] = pure []
                    goChain seen (form : forms)
                      | form `Set.member` seen = goChain seen forms
                      | wanted form = (form :) <$> goChain (Set.insert form seen) forms
                      | otherwise =
                          goTerm seen (ExDispatch form AtPhi) >>= \found -> goChain (Set.insert form seen) (found ++ forms)
                    goTerm :: Set Expression -> Expression -> IO [Expression]
                    goTerm _ form@(ExFormation _) = pure [form]
                    goTerm seen term
                      | term `Set.member` seen =
                          previous term <$ modifyIORef' rings (Set.insert term) <* modifyIORef' guesses succ
                      | otherwise = do
                          stable <- Map.lookup term <$> readIORef kept
                          case stable of
                            Just found -> pure found
                            Nothing -> do
                              answer <- Map.lookup term <$> readIORef current
                              maybe (goFresh seen term) (\found -> found <$ modifyIORef' guesses succ) answer
                    goFresh :: Set Expression -> Expression -> IO [Expression]
                    goFresh seen term = do
                      stamp <- readIORef guesses
                      forms <- goParts (Set.insert term seen) term
                      left <- readIORef rest
                      changed <- (/= stamp) <$> readIORef guesses
                      let found = case previous term of
                            [] -> forms
                            prior -> nub (forms ++ prior)
                      found <$ when (left >= 0) (modifyIORef' (if changed then current else kept) (Map.insert term found))
                    goParts :: Set Expression -> Expression -> IO [Expression]
                    goParts _ ExRoot = pure [fromMaybe univ ctx._universe]
                    goParts seen name@(ExMeta _) = Sides.opened ctx._sides name >>= goTerm seen
                    goParts seen (ExDispatch (ExFormation bds) attr) = affordable seen >>= bool (pure []) (goAttribute seen attr bds)
                    goParts seen (ExDispatch base attr) = goTerm seen base >>= every (goTerm seen . (`ExDispatch` attr))
                    goParts seen (ExApplication base (ArTau attr body)) = do
                      forms <- goTerm seen base
                      when (any (isJust . unsearched attr) forms) (writeIORef missing True)
                      pure (concatMap (filled attr body) forms)
                    goParts _ _ = pure []
                    goAttribute :: Set Expression -> Attribute -> [Binding] -> IO [Expression]
                    goAttribute seen attr bds
                      | (body : _) <- [body | BiTau label body <- bds, label == attr] =
                          ( if xiFree body
                              then pure body
                              else ctx._engine._contextualize body (ExFormation (filter (not . named attr) bds))
                          )
                            >>= goTerm seen
                            >>= every (pure . filled AtRho (ExFormation bds))
                      | any isLambda bds = every (goTerm seen) (asked bds) >>= every (goTerm seen . (`ExDispatch` attr))
                      | attr /= AtPhi && BiVoid attr `notElem` bds && any (named AtPhi) bds =
                          goTerm seen (ExDispatch (ExFormation bds) AtPhi) >>= every (goTerm seen . (`ExDispatch` attr))
                      | otherwise = pure []
                    affordable :: Set Expression -> IO Bool
                    affordable seen = do
                      left <- readIORef rest
                      writeIORef rest (left - 1)
                      bearable <-
                        if left > 0 then pure True else or <$> mapM (Sides.hopeless ctx._sides) (Set.toList seen)
                      unless
                        bearable
                        (void (deeper ctx{_site = start, _steps = Steps ctx._steps._limit ctx._steps._limit}))
                      pure (left > 0)
        filled :: Attribute -> Expression -> Expression -> [Expression]
        filled attr body form@(ExFormation bds)
          | BiVoid attr `elem` bds =
              [ExFormation (map (\bd -> if bd == BiVoid attr then BiTau attr body else bd) bds)]
          | attr == AtRho = [form]
        filled _ _ _ = []
        every :: (Expression -> IO [Expression]) -> [Expression] -> IO [Expression]
        every change terms = nub . concat <$> mapM change terms
    attempted :: (Budget -> IO (Maybe result)) -> IO result -> IO (Maybe result)
    attempted cut work =
      (Just <$> work)
        `catches` [ Handler (maybe (pure Nothing) cut . fatal)
                  , Handler (\failure -> Nothing <$ evaluate (failure :: RewriteException))
                  ]
    culpable :: [Side] -> [(Int, (Int, Int))] -> Maybe Int -> Bool
    culpable guarding made bottom = not (null guarding) || or [Just idx == bottom | (_, (lhs, rhs)) <- made, idx <- [lhs, rhs]]
    sealed :: (Expression, [(Int, (Int, Int))], Maybe Int, Int) -> Int
    sealed (term, made, _, _) = built term `seq` length made
    fabricated :: Either Refusal Expression -> Either Refusal Expression
    fabricated result@(Right term) = built term `seq` result
    fabricated result = result
    sited' :: Expression -> Maybe Binding
    sited' (ExFormation bds) = snd <$> sited caller._symbolic bds
    sited' _ = Nothing
    weighed :: [(T.Text, Either Int Bytes)] -> Either Meta Expression -> IO (Either Int Bytes)
    weighed operands (Left meta) =
      maybe
        ( throwIO
            ( userError
                ( printf
                    "The meta '%s' of λ function '%s' is bound by no operand of 'dataize'"
                    (T.unpack meta._spelling)
                    (T.unpack func)
                )
            )
        )
        pure
        (lookup meta._name operands)
    weighed _ (Right path) = operand path >>= maybe (throwIO (Stuck func)) pure . held
      where
        held :: Expression -> Maybe (Either Int Bytes)
        held term = case walked term of
          Just (ExFormation bds) ->
            listToMaybe ([Left idx | BiLambda (FnSymbol idx) <- bds] ++ [Right bytes | BiDelta bytes <- bds])
          _ -> Nothing
    walked :: Expression -> Maybe Expression
    walked (ExDispatch base attr) = case walked base of
      Just (ExFormation bds) -> listToMaybe [term | BiTau attr' term <- bds, attr' == attr]
      _ -> Nothing
    walked term = Just term
    reached :: ReduceContext -> Subst -> Expression -> State -> IO (Expression, State)
    reached _ bound (ExMeta name) state' =
      (,state'{_raiser = Map.lookup name state'._raisers}) <$> buildExpressionThrows (ExMeta name) bound
    reached ctx _ side state' =
      ( \placed ->
          blanked
            True
            (ExTermination, unblamed state')
            (morphing univ ctx{_site = side} placed (unblamed state'))
      )
        =<< operand side
    joining :: Ending -> Bool
    joining Joining{} = True
    joining _ = False
    blanked :: Bool -> result -> IO result -> IO result
    blanked True fallback work = catch work (\failure -> if opaqued failure then pure fallback else throwIO failure)
    blanked False _ work = work
    opaqued :: ReduceException -> Bool
    opaqued (Stuck name) = "𝜎" `T.isPrefixOf` name
    opaqued (StuckAt name _ _) = "𝜎" `T.isPrefixOf` name
    opaqued _ = False
    mint :: Subst -> (Slot, SymbolId) -> IO Subst
    mint bound (slot, fresh) = case combine (substSlot slot (MvFunction (FnSymbol (symbolIndex fresh)))) bound of
      Just bound' -> pure bound'
      Nothing ->
        throwIO
          ( userError
              (printf "A fresh symbol of λ function '%s' clashes with an existing binding" (T.unpack func))
          )
    operand :: Expression -> IO Expression
    operand term = do
      unveiled caller form
      made <- caller._engine._contextualize term self
      made <$ planting caller (func <> ":" <> T.pack (printExpression term)) form term made
    hold :: Meta -> Expression -> (Subst, State) -> IO (Subst, State)
    hold meta term (bound, state') =
      (,state'{_raisers = Map.alter (const raiser) meta._name state'._raisers})
        <$> bind meta (MvExpression term) bound
      where
        raiser :: Maybe Expression
        raiser = case state'._raiser of
          Just source | bottomed source == term -> Just source
          _ -> Nothing
    blaming :: Meta -> State -> State
    blaming source state' = state'{_raiser = Map.lookup source._name state'._raisers}
    unblamed :: State -> State
    unblamed state' = state'{_raiser = Nothing}
    bind :: Meta -> MetaValue -> Subst -> IO Subst
    bind meta (MvExpression term) _
      | not (caller._engine._normal term) =
          throwIO
            ( userError
                ( printf
                    "The meta '%s' of λ function '%s' may hold only a normal form, but got: %s"
                    (T.unpack meta._spelling)
                    (T.unpack func)
                    (printExpression term)
                )
            )
    bind meta value bound = case combine (substSingle meta._name value) bound of
      Just bound' -> pure bound'
      Nothing ->
        throwIO
          ( userError
              ( printf
                  "The meta '%s' of λ function '%s' clashes with an existing binding"
                  (T.unpack meta._spelling)
                  (T.unpack func)
              )
          )

fatal :: ReduceException -> Maybe Budget
fatal (OutOfSteps budget@(Seconds _)) = Just budget
fatal (OutOfSteps budget@(Memory _)) = Just budget
fatal (OutOfStepsAt budget _ _) = fatal (OutOfSteps budget)
fatal _ = Nothing

built :: Expression -> Expression
built term = hashExpression term `seq` term
