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
import Builder (buildExpressionThrows)
import Chains (follow, unfired)
import Control.Exception (Exception, catch, evaluate, throwIO, try)
import Control.Monad (foldM, unless, when)
import Data.Bool (bool)
import Data.Either (fromRight)
import Data.IORef (readIORef, writeIORef)
import Data.List (nub, partition)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import qualified Data.Text as T
import Deps (Evaluation (..), Judgment (Evaluation, Morphing), State (..), dontSaveEval, dontSaveStep, resited)
import Engine (Engine (..))
import Forks (Fabric, Refusal (Unnamed, Unripe), Side (Lefthand, Righthand), bared, forked, joined)
import Lambdas (Ending (..), Lambda (..), Line (..), Meta (..), cast, emptyLambdas, ignored, matched, minted, rewritten, sited, stayed, symbolized, terminators, thrown)
import Matcher (MetaValue (..), Subst (..), combine, substEmpty, substSingle, substSlot)
import Morph (Answer (..), Budget (..), Coin (..), Firing (..), Kept (..), Kindred, ReduceContext (..), ReduceException (..), Steps (..), adopted, announced, answering, argued, awaited, called, charged, claim, coined, counted, culprit, declaring, deeper, doubting, echoed, effacing, ended, expired, fired, followed, isLambda, kindle, kindred, lambda, merging, minting, morphing, normalized, noted, opening, placed, planting, recalled, remember, remembered, remembering, retained, rewriting, settled, spell, starved, struck, tracking, unparked, unstated, unveiled, voided)
import Printer (printExpression, printFunction)
import Rule (RuleContext (RuleContext))
import qualified Sides
import Text.Printf (printf)
import qualified Yaml as Y

evaluation :: ReduceContext -> State -> Expression -> Expression -> IO (Expression, State)
evaluation asked state form univ = case form of
  ExFormation bds
    | not (any isLambda bds) -> pure (form, state)
    | otherwise -> case lambda bds of
        Just (func, args) -> do
          (raw, state') <- symbol func form worked args univ state ctx
          (normal, _) <- normalized raw ((univ, Nothing) :| []) ctx
          pure (normal, state')
        Nothing -> case unknown bds of
          Just idx -> opaque idx
          Nothing -> throwIO (userError "Function evaluate() expects a formation with a single λ binding naming a function")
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

symbol :: T.Text -> Expression -> Expression -> Expression -> Expression -> State -> ReduceContext -> IO (Expression, State)
symbol func form whole self univ state caller = case matched caller._symbolic func of
  Nothing -> do
    when (func `elem` caller._raising) (throwIO Raise)
    unless (func `elem` caller._parked) (caller._saveEval (EvStuck caller._nesting func caller._judgment whole))
    throwIO (Stuck func)
  Just entry -> do
    charged caller
    tracking caller (\chains -> unfired chains form self >> unfired chains whole self)
    known <- recalled caller._memo form caller._steps._spent
    maybe (kindred caller form >>= either (made entry) adopting) told known
  where
    adopting :: (Kindred, Map.Map Int Int, Map.Map Int [(Expression, Expression)]) -> IO (Expression, State)
    adopting kin = do
      caller._saveEval (EvFiring caller._nesting func caller._judgment caller._site)
      answer <- adopted caller kin form
      let (first', _, _) = kin
      followed caller form first' (ended answer)
      planting caller (case answer of Fabricated _ -> "*" <> func; _ -> func) form (ended answer) (ended answer)
      shown (caller._nesting + 1) answer
      closed answer
      pure (ended answer, state)
    made :: Lambda -> Maybe Expression -> IO (Expression, State)
    made entry early = do
      stamp <- counted caller._memo
      exhausted <- starved caller._memo
      caller._saveEval (EvFiring caller._nesting func caller._judgment caller._site)
      let ctx = caller{_nesting = caller._nesting + 1, _raising = terminators caller._symbolic}
      outcome <- try $ raised ctx $ do
        (bound, dataized, conditions) <- foldM (down ctx) (substEmpty, state, []) entry._dataized
        (bound', morphed, normals) <- foldM (through ctx (joining entry._ending) "morph" (still pure)) (bound, dataized, []) entry._morphed
        (bound'', undressed, normals') <- foldM (through ctx (joining entry._ending) "undress" (peeled ctx)) (bound', morphed, normals) entry._undressed
        branches <- sides entry._ending
        let firing = Firing func (reverse conditions) (reverse normals' ++ branches) (unread entry)
        known <- remembered caller firing
        (answer, state') <- maybe (worked ctx entry firing bound'' undressed) (\(first, answer) -> (answer, undressed) <$ doubting caller (form : normals') (ended answer) <* maybe (claim caller._memo firing (Just form) answer >> shown ctx._nesting answer) (\call -> recited ctx._nesting call answer) first) known
        (answer, state') <$ kindle caller._sides caller._memo early form firing answer
      case outcome of
        Right (answer, state') -> do
          retained caller._memo form stamp (Answered answer)
          planting caller (case answer of Fabricated _ -> "*" <> func; _ -> func) form (ended answer) (ended answer)
          when (isJust caller._memo) (caller._saveEval (EvMemoized (caller._nesting + 1) form (ended answer)))
          closed answer
          pure (ended answer, state')
        Left failure -> do
          exhausted' <- starved caller._memo
          mapM_ (retained caller._memo form stamp) (kept (exhausted' /= exhausted) (escaped failure))
          mapM_ (caller._saveEval . EvStuckOn (caller._nesting + 1)) (stranded failure)
          throwIO (escaped failure)
    worked :: ReduceContext -> Lambda -> Firing -> Subst -> State -> IO (Answer, State)
    worked ctx entry firing@(Firing _ operands _ _) bound state' = do
      (lined, state'') <- foldM (passing ctx entry) (bound, state') entry._lines
      (answer, state''') <- concluded ctx entry operands lined state''
      remember caller._memo firing (Just form) answer
      minting caller firing answer
      known <- remembering caller._facts form
      when (known && spoken (ended answer)) (noted ctx (ended answer) form)
      pure (answer, state''')
    spoken :: Expression -> Bool
    spoken (ExFormation [BiLambda _]) = False
    spoken (ExFormation _) = True
    spoken _ = False
    unread :: Lambda -> Maybe Expression
    unread entry
      | Just _ <- caller._memo
      , Answering template <- entry._ending
      , not (null (fst (minted template 0)))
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
    passing :: ReduceContext -> Lambda -> (Subst, State) -> Line -> IO (Subst, State)
    passing ctx entry held@(bound, state') item = case sourced item of
      Just (meta, source) -> do
        term <- buildExpressionThrows (ExMeta source._name) bound
        if thrown ctx._raising term
          then do
            ctx._saveEval (EvBound ctx._nesting (ExMeta meta._name) term)
            (,state') <$> bind meta (MvExpression term) bound
          else line ctx entry._ending held item
      Nothing -> line ctx entry._ending held item
    sourced :: Line -> Maybe (Meta, Meta)
    sourced (Morphed meta source) = Just (meta, source)
    sourced (Undressed meta source) = Just (meta, source)
    sourced (Evaluated meta source) = Just (meta, source)
    sourced (Deferred meta source) = Just (meta, source)
    sourced (Stayed meta source) = Just (meta, source)
    sourced (Rewritten meta source _) = Just (meta, source)
    sourced (Symbolized meta source) = Just (meta, source)
    sourced _ = Nothing
    line :: ReduceContext -> Ending -> (Subst, State) -> Line -> IO (Subst, State)
    line ctx _ held (Dataized meta source) = lowered ctx held meta source
    line ctx ending held (Morphed meta source) = reduced ctx (joining ending) held meta source
    line ctx ending held (Evaluated meta source) = evaluated ctx ending held meta source
    line ctx ending (bound, state') (Deferred meta source) = (,state') <$> deferred ctx (joining ending) state' meta source bound
    line ctx ending held (Stayed meta source) = reshaped ctx (joining ending) "stay" (still (\term -> staying term >>= \made -> made <$ rewriting ctx staying term made)) meta source held
      where
        staying :: Expression -> IO Expression
        staying = awaited ctx . evaluate . built . stayed
    line ctx ending held (Rewritten meta source rules) = reshaped ctx (joining ending) "rewrite" (still (ruled ctx rules)) meta source held
    line ctx ending held (Symbolized meta source) = reshaped ctx (joining ending) "symbolize" (still (masked ctx)) meta source held
    line ctx ending held (Undressed meta source) = reshaped ctx (joining ending) "undress" (peeled ctx) meta source held
    line ctx _ held (Cast one first two second) = casting ctx held (one, first) (two, second)
    shown :: Int -> Answer -> IO ()
    shown depth (Answer built normal) = do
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
      doubting caller [form] (ended answer)
      caller._saveEval (EvFiring caller._nesting func caller._judgment caller._site)
      recited (caller._nesting + 1) form answer
      closed answer
      pure (ended answer, state)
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
    down :: ReduceContext -> (Subst, State, [Either Int Bytes]) -> (Meta, Expression) -> IO (Subst, State, [Either Int Bytes])
    down ctx (bound, state', conditions) (meta, term) = do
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
    brought :: ReduceContext -> Subst -> State -> Meta -> Expression -> Expression -> IO (Either Int Bytes, Subst, State)
    brought ctx bound state' meta origin term = do
      (value, came) <- unparked (ctx._reduce univ ctx{_site = origin} term state'{_manufactured = Nothing, _stuck = Nothing, _copies = []})
      let state'' = came{_copies = state'._copies}
      case value of
        Nothing -> throwIO (Stuck (fromMaybe func state''._stuck))
        Just bytes -> do
          let datum = maybe (Right bytes) Left state''._manufactured
          mapM_ (placed caller._memo (fromMaybe term (walked term))) state''._manufactured
          ctx._saveEval (EvData ctx._nesting meta._spelling origin datum)
          bound' <- bind meta (MvBytes bytes) bound
          pure (datum, bound', state'')
    through :: ReduceContext -> Bool -> T.Text -> (State -> Expression -> IO (Expression, State)) -> (Subst, State, [Expression]) -> (Meta, Expression) -> IO (Subst, State, [Expression])
    through ctx side block change (bound, state', normals) (meta, term) = do
      placed <- operand term
      ((normal, shaped), state''') <- blanked side ((ExTermination, ExTermination), state') $ do
        (normal, state'') <- morphing univ ctx{_site = term} placed state'
        (shaped, state''') <- change state'' normal
        pure ((normal, shaped), state''')
      ctx._saveEval
        ( if shaped == normal
            then EvTerm ctx._nesting meta._spelling Morphing term normal
            else EvReshaped ctx._nesting meta._spelling block term shaped
        )
      bound' <- bind meta (MvExpression shaped) bound
      pure (bound', state''', shaped : normals)
    reduced :: ReduceContext -> Bool -> (Subst, State) -> Meta -> Meta -> IO (Subst, State)
    reduced ctx side (bound, state') meta source = do
      term <- buildExpressionThrows (ExMeta source._name) bound
      (normal, state'') <- blanked side (ExTermination, state') (morphing univ ctx{_site = ExMeta source._name} term state')
      ctx._saveEval (EvTerm ctx._nesting meta._spelling Morphing (ExMeta source._name) normal)
      bound' <- bind meta (MvExpression normal) bound
      pure (bound', state'')
    reshaped :: ReduceContext -> Bool -> T.Text -> (State -> Expression -> IO (Expression, State)) -> Meta -> Meta -> (Subst, State) -> IO (Subst, State)
    reshaped ctx side block change meta source (bound, state') = do
      kept <- buildExpressionThrows (ExMeta source._name) bound
      (term, state'') <- blanked side (ExTermination, state') (change state' kept)
      tracking ctx (\chains -> follow (const Nothing) chains kept term)
      ctx._saveEval
        ( if term == kept
            then EvBound ctx._nesting (ExMeta meta._name) term
            else EvReshaped ctx._nesting meta._spelling block (ExMeta source._name) term
        )
      (,state'') <$> bind meta (MvExpression term) bound
    casting :: ReduceContext -> (Subst, State) -> (Meta, Meta) -> (Meta, Meta) -> IO (Subst, State)
    casting ctx (bound, state') (one, first) (two, second) = do
      left <- buildExpressionThrows (ExMeta first._name) bound
      right <- buildExpressionThrows (ExMeta second._name) bound
      (,state') <$> case (cast left right, cast right left) of
        (Just made, _) -> merging ctx [right] made >> molded one first second made bound >>= kept two right
        (_, Just made) -> merging ctx [left] made >> kept one left bound >>= molded two second first made
        _ -> kept one left bound >>= kept two right
      where
        kept :: Meta -> Expression -> Subst -> IO Subst
        kept meta term held = do
          ctx._saveEval (EvBound ctx._nesting (ExMeta meta._name) term)
          bind meta (MvExpression term) held
        molded :: Meta -> Meta -> Meta -> Expression -> Subst -> IO Subst
        molded meta source shape made held = do
          ctx._saveEval (EvCast ctx._nesting meta._spelling (ExMeta source._name) (ExMeta shape._name) made)
          bind meta (MvExpression made) held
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
      (stood, known, spent) <- awaited ctx . evaluate . (\made@(stood, known, _) -> built stood `seq` length known `seq` made) . symbolized ctx._symbolic declares term =<< readIORef ctx._minted
      writeIORef ctx._minted spent
      mapM_ (\(fresh, bytes) -> ctx._saveEval (EvSymbolized ctx._nesting fresh bytes)) known
      spell ctx._memo known
      stood <$ merging ctx [term] stood
    ruled :: ReduceContext -> [Y.Rule] -> Expression -> IO Expression
    ruled ctx rules term = do
      made <- change term
      made <$ if all blind rules then rewriting ctx change term made else when (made /= term) (effacing ctx [term] made)
      where
        change :: Expression -> IO Expression
        change = awaited ctx . rewritten (RuleContext ctx._buildTerm ctx._universe ctx._engine._normal False) rules
        blind :: Y.Rule -> Bool
        blind rule = isNothing rule.when && isNothing rule.having && isNothing rule.where_ && maybe False (\names -> nub names == names) (spots rule.pattern)
        spots :: Expression -> Maybe [T.Text]
        spots ExTermination = Nothing
        spots (ExMeta name) = Just [name]
        spots (ExFormation bds) = concat <$> mapM spotted bds
        spots (ExApplication expr (ArTau _ arg)) = (++) <$> spots expr <*> spots arg
        spots (ExDispatch expr _) = spots expr
        spots (ExPhiMeet _ _ expr) = spots expr
        spots (ExPhiAgain _ _ expr) = spots expr
        spots _ = Just []
        spotted :: Binding -> Maybe [T.Text]
        spotted (BiTau _ expr) = spots expr
        spotted (BiMeta name) = Just [name]
        spotted _ = Just []
    evaluated :: ReduceContext -> Ending -> (Subst, State) -> Meta -> Meta -> IO (Subst, State)
    evaluated ctx ending (bound, state') meta source = do
      term <- buildExpressionThrows (ExMeta source._name) bound
      (answer, state'') <- blanked (joining ending) (ExTermination, state') (kindled ctx ending (ExMeta source._name) state' term)
      ctx._saveEval
        ( if answer == term
            then EvBound ctx._nesting (ExMeta meta._name) term
            else EvTerm ctx._nesting meta._spelling Evaluation (ExMeta source._name) answer
        )
      bound' <- bind meta (MvExpression answer) bound
      pure (bound', state'')
    kindled :: ReduceContext -> Ending -> Expression -> State -> Expression -> IO (Expression, State)
    kindled _ _ _ state' term@(ExFormation [BiLambda (FnSymbol _)]) = pure (term, state')
    kindled ctx _ site state' term@(ExFormation bds) = do
      held <- owned ctx term bds
      if held then pure (term, state') else fire ctx site state' term
    kindled _ Joining{} _ state' term = pure (term, state')
    kindled ctx _ site state' term = fire ctx site state' term
    owned :: ReduceContext -> Expression -> [Binding] -> IO Bool
    owned ctx term bds = maybe False (\voids -> any (`notElem` (AtRho : voids)) [attr | BiTau attr _ <- bds, not (cactus attr)]) <$> voided ctx term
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
    deferred :: ReduceContext -> Bool -> State -> Meta -> Meta -> Subst -> IO Subst
    deferred ctx side state' meta source bound = do
      term <- buildExpressionThrows (ExMeta source._name) bound
      answer <- blanked side ExTermination (postponing ctx state' (ExMeta source._name) term >>= maybe (kept term) pure)
      bind meta (MvExpression answer) bound
      where
        kept :: Expression -> IO Expression
        kept term = term <$ ctx._saveEval (EvBound ctx._nesting (ExMeta meta._name) term)
    postponing :: ReduceContext -> State -> Expression -> Expression -> IO (Maybe Expression)
    postponing ctx state' site (ExFormation bds)
      | copied bds = do
          voids <- voided ctx{_saveEval = dontSaveEval} (ExFormation bds)
          known <- mapM (\bd -> if argument voids bd then resolved bd else pure bd) bds
          if any bare known then bool (Just <$> postponed known) (pure Nothing) =<< recursive else pure Nothing
      where
        recursive :: IO Bool
        recursive
          | ctx._acyclic = do
              quiet <- unstated reading
              outcome <- try (settled (ExDispatch (ExFormation bds) AtPhi) univ state' quiet)
              case outcome of
                Right (body, _) | atomic body -> isJust <$> echoed body ctx{_maxLoops = 0}
                Left (OutOfSteps (Seconds cap)) -> expired ctx cap
                Left (OutOfStepsAt (Seconds cap) _ _) -> expired ctx cap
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
              outcome <- try (settled placed univ state' reading)
              case outcome of
                Right (sole@(ExFormation [BiLambda (FnSymbol _)]), _) -> pure (BiTau attr sole)
                Left (OutOfSteps (Seconds cap)) -> expired ctx cap
                Left (OutOfStepsAt (Seconds cap) _ _) -> expired ctx cap
                _ -> pure bd
        resolved bd = pure bd
        reducible :: Expression -> Bool
        reducible (ExDispatch _ _) = True
        reducible (ExApplication _ _) = True
        reducible _ = False
        reading :: ReduceContext
        reading = ctx{_symbolic = emptyLambdas, _memo = Nothing, _tally = Nothing, _acyclic = False, _saveStep = dontSaveStep, _saveEval = sharing}
        sharing :: Evaluation -> IO ()
        sharing (EvShared _ name value) = ctx._saveEval (EvShared ctx._nesting name value)
        sharing _ = pure ()
        postponed :: [Binding] -> IO Expression
        postponed known = do
          call <- called univ ctx (ExFormation bds) known >>= traverse (argued univ ctx state' site (ExFormation bds) known)
          fresh <- coined caller
          ctx._saveEval (EvDeferred ctx._nesting fresh Morphing (ExFormation known) call (ExDispatch site AtPhi))
          pure (ExFormation [BiLambda (FnSymbol fresh)])
    postponing _ _ _ _ = pure Nothing
    concluded :: ReduceContext -> Lambda -> [Either Int Bytes] -> Subst -> State -> IO (Answer, State)
    concluded ctx entry operands bound state' = case entry._ending of
      Answering template -> answered ctx template operands bound state'
      Joining on left right fallback -> merged ctx bound (zip (map (_name . fst) entry._dataized) operands) (entry._morphed ++ entry._undressed) on left right fallback state'
    answered :: ReduceContext -> Expression -> [Either Int Bytes] -> Subst -> State -> IO (Answer, State)
    answered ctx template operands bound state' = do
      (fresh, spent) <- minted template <$> readIORef ctx._minted
      writeIORef ctx._minted spent
      mapM_ (\idx -> ctx._saveEval (EvMinted ctx._nesting idx operands)) [idx | (_, FnSymbol idx) <- fresh]
      struck ctx._memo [(idx, Stamped) | (_, FnSymbol idx) <- fresh]
      symbolic <- foldM mint bound fresh
      built <- buildExpressionThrows template symbolic
      answering ctx [term | let { Subst known = symbolic }, MvExpression term <- Map.elems known] built
      planting caller func form built built
      ctx._saveEval (EvBuilt ctx._nesting built)
      (normal, state'') <- settled built univ state' =<< opening Morphing ctx{_saveEval = ctx._saveEval . resited ctx._site built}
      ctx._saveEval (EvAnswer ctx._nesting normal)
      pure (Answer built normal, state'')
    merged :: ReduceContext -> Subst -> [(T.Text, Either Int Bytes)] -> [(Meta, Expression)] -> Either Meta Expression -> Expression -> Expression -> Maybe Fabric -> State -> IO (Answer, State)
    merged ctx bound operands sources on left right fallback state' = do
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
      joint <- awaited ctx (evaluate (sealed (joined (stopped one) (stopped two) spent)))
      case joint of
        Right (term, made, bottom, spent') -> do
          writeIORef ctx._minted spent'
          merging ctx [stopped one, stopped two] term
          let guarding = [side | null made, term /= ExTermination, (side, ExTermination) <- [(Lefthand, stopped one), (Righthand, stopped two)]]
          blame <- case raised of
            Just side -> pure (Just side)
            Nothing
              | culpable guarding made bottom -> accused ctx sources (left, stopped one) (right, stopped two)
              | otherwise -> pure Nothing
          mapM_ (\(fresh, pair) -> ctx._saveEval (EvJoined ctx._nesting (either (Left . _spelling) Right on) condition fresh pair bottom blame)) made
          struck ctx._memo [(fresh, Joint (fromRight (ExFormation [either (BiLambda . FnSymbol) BiDelta condition]) on) condition pair bottom blame) | (fresh, pair) <- made]
          mapM_ (\side -> ctx._saveEval (if side == Lefthand then EvAssumed ctx._nesting (left, one) (right, two) else EvAssumed ctx._nesting (right, two) (left, one))) (bared (stopped one) (stopped two))
          mapM_ (\side -> ctx._saveEval (EvGuarded ctx._nesting (either (Left . _spelling) Right on) (left, one) (right, two) side blame)) guarding
          ctx._saveEval (EvTaken ctx._nesting term)
          pure (Joined term, state''')
        Left path -> do
          leftName <- Sides.named ctx._sides one
          rightName <- Sides.named ctx._sides two
          fabric <- awaited ctx (evaluate (fabricated (maybe (Left Unnamed) (\names -> forked names (sited' form) condition (leftName, one) (rightName, two)) fallback)))
          case fabric of
            Right term -> do
              announced ctx leftName one
              announced ctx rightName two
              ctx._saveEval (EvFabricated ctx._nesting (left, one) (right, two) [(leftName, one), (rightName, two)] term)
              pure (Fabricated term, state''')
            Left (Unripe side attr) -> do
              ctx._saveEval (EvUnripe ctx._nesting (left, one) (right, two) side attr)
              throwIO (Diverged func)
            Left refusal -> do
              ctx._saveEval (EvDiverged ctx._nesting (left, one) (right, two) path refusal)
              throwIO (Diverged func)
    culpable :: [Side] -> [(Int, (Int, Int))] -> Maybe Int -> Bool
    culpable guarding made bottom = not (null guarding) || or [Just idx == bottom | (_, (lhs, rhs)) <- made, idx <- [lhs, rhs]]
    accused :: ReduceContext -> [(Meta, Expression)] -> (Expression, Expression) -> (Expression, Expression) -> IO (Maybe Expression)
    accused ctx sources (left, one) (right, two) = culprit ctx form (origin sources left, one) (origin sources right, two)
    origin :: [(Meta, Expression)] -> Expression -> Maybe Expression
    origin sources (ExMeta name) = lookup name [(meta._name, path) | (meta, path) <- sources]
    origin _ path = Just path
    sealed :: Either [Attribute] (Expression, [(Int, (Int, Int))], Maybe Int, Int) -> Either [Attribute] (Expression, [(Int, (Int, Int))], Maybe Int, Int)
    sealed result@(Right (term, made, _, _)) = built term `seq` length made `seq` result
    sealed result@(Left path) = length path `seq` result
    fabricated :: Either Refusal Expression -> Either Refusal Expression
    fabricated result@(Right term) = built term `seq` result
    fabricated result = result
    sited' :: Expression -> Maybe Binding
    sited' (ExFormation bds) = snd <$> sited caller._symbolic bds
    sited' _ = Nothing
    weighed :: [(T.Text, Either Int Bytes)] -> Either Meta Expression -> IO (Either Int Bytes)
    weighed operands (Left meta) =
      maybe
        (throwIO (userError (printf "The meta '%s' of λ function '%s' is bound by no operand of 'dataize'" (T.unpack meta._spelling) (T.unpack func))))
        pure
        (lookup meta._name operands)
    weighed _ (Right path) = operand path >>= maybe (throwIO (Stuck func)) pure . held
      where
        held :: Expression -> Maybe (Either Int Bytes)
        held term = case walked term of
          Just (ExFormation bds) -> listToMaybe ([Left idx | BiLambda (FnSymbol idx) <- bds] ++ [Right bytes | BiDelta bytes <- bds])
          _ -> Nothing
    walked :: Expression -> Maybe Expression
    walked (ExDispatch base attr) = case walked base of
      Just (ExFormation bds) -> listToMaybe [term | BiTau attr' term <- bds, attr' == attr]
      _ -> Nothing
    walked term = Just term
    reached :: ReduceContext -> Subst -> Expression -> State -> IO (Expression, State)
    reached _ bound (ExMeta name) state' = (,state') <$> buildExpressionThrows (ExMeta name) bound
    reached ctx _ side state' = (\placed -> blanked True (ExTermination, state') (morphing univ ctx{_site = side} placed state')) =<< operand side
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
    mint :: Subst -> (Slot, Function) -> IO Subst
    mint bound (slot, fresh) = case combine (substSlot slot (MvFunction fresh)) bound of
      Just bound' -> pure bound'
      Nothing -> throwIO (userError (printf "A fresh symbol of λ function '%s' clashes with an existing binding" (T.unpack func)))
    operand :: Expression -> IO Expression
    operand term = do
      unveiled caller form
      made <- caller._engine._contextualize term self
      made <$ planting caller (func <> ":" <> T.pack (printExpression term)) form term made
    bind :: Meta -> MetaValue -> Subst -> IO Subst
    bind meta (MvExpression term) _
      | not (caller._engine._normal term) =
          throwIO (userError (printf "The meta '%s' of λ function '%s' may hold only a normal form, but got: %s" (T.unpack meta._spelling) (T.unpack func) (printExpression term)))
    bind meta value bound = case combine (substSingle meta._name value) bound of
      Just bound' -> pure bound'
      Nothing ->
        throwIO
          (userError (printf "The meta '%s' of λ function '%s' clashes with an existing binding" (T.unpack meta._spelling) (T.unpack func)))

built :: Expression -> Expression
built term = hashExpression term `seq` term
