{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE ViewPatterns #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module MorphSpec (spec) where

import AST
import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, evaluate)
import Control.Monad
import Data.Aeson (FromJSON)
import Data.Either (isRight)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Int (Int64)
import Data.List (find, isInfixOf, nub)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text qualified as T
import Data.Yaml qualified as Decode
import Dataize (Outcome (..), dataize)
import Deps
  ( Duration (..)
  , Evaluation
    ( EvDeferred
    , EvDispatched
    , EvEmptied
    , EvExceeded
    , EvFed
    , EvFiring
    , EvJoined
    , EvLooped
    , EvMorphed
    , EvNormalized
    , EvOpaqued
    , EvParented
    , EvRecalled
    , EvRenamed
    , EvShared
    , EvWorld
    )
  , Judgment (..)
  , State
  , Term (TeExpression)
  )
import Engine (Engine (_cheats, _matching, _normal, _normalization))
import Engine qualified
import Files (allPathsIn)
import Fixtures
  ( defaultReduceContext
  , documentContext
  , fixtureLambdas
  , frugal
  , linked
  , overdue
  , primitives
  , withLambdasOf
  , yielded
  )
import GHC.Clock (getMonotonicTime)
import GHC.Generics (Generic)
import GHC.Stats (GCDetails (gcdetails_live_bytes), RTSStats (gc), getRTSStats)
import Grown (reversed)
import Inference (Conclusion (Answered), Premises (Concludes, Morphs), direct)
import Lambdas (Lambdas, emptyLambdas, readLambdas)
import Matcher (substEmpty)
import Morph
  ( Answer (..)
  , Budget (Cycles)
  , Coin (..)
  , Deadline (..)
  , Firing (..)
  , ReduceContext (..)
  , ReduceException (OutOfSteps)
  , Yield (..)
  , adopted
  , awaited
  , declared
  , emptyState
  , ended
  , enter
  , execBuildTerm
  , factual
  , fired
  , forced
  , inferred
  , insideUniverse
  , kindle
  , kindred
  , memoized
  , minting
  , morph
  , morph'
  , normalized
  , noted
  , placed
  , remember
  , salvaged
  , shared
  , silenced
  , spell
  , starting
  , struck
  , supervised
  , voided
  )
import Parser (Form (MONOFORM), parseExpressionThrows, parseExpressionThrows')
import Rewriter (Rewritten, every)
import Rule (RuleContext (RuleContext), Step (..), matchFirst)
import Sides (named, separate)
import System.FilePath (makeRelative)
import System.Mem (performMajorGC)
import System.Timeout (timeout)
import Test.Hspec
import Yaml (ExtraArgument (..))
import Yaml qualified

test' ::
  (Eq a, Show a) =>
  ( (Expression, NonEmpty Rewritten) ->
    Expression ->
    State ->
    ReduceContext ->
    IO ((a, NonEmpty Rewritten), State)
  ) ->
  [(String, Expression, Expression, a)] ->
  Spec
test' func useCases =
  forM_ useCases $ \(desc, input, expr, output) ->
    it desc $ do
      ((res, _), _) <- func (input, (expr, Nothing) :| []) expr emptyState =<< defaultReduceContext ExRoot
      res `shouldBe` output

data MorphPack = MorphPack
  { location :: Maybe String
  , input :: String
  , model :: Maybe Bool
  , symbolic :: Maybe Bool
  , partial :: Maybe Bool
  , cheat :: Maybe Bool
  , megabytes :: Maybe Int64
  , result :: Maybe String
  , fails :: Maybe String
  }
  deriving (Generic, Show, FromJSON)

testMorph ::
  (Expression -> Expression) ->
  (Expression -> Expression -> Expectation) ->
  Lambdas ->
  FilePath ->
  Expectation
testMorph turn check known pth = do
  MorphPack{..} <- Decode.decodeFileThrow pth
  expr <-
    turn <$> parseExpressionThrows' MONOFORM (if model == Just True then primitives input else input)
  loc <- parseExpressionThrows' MONOFORM (fromMaybe "Q" location)
  base <- documentContext expr loc
  let ctx =
        base
          { _partial = partial == Just True
          , _symbolic = if symbolic == Just True then known else emptyLambdas
          , _engine = if cheat == Just True then Engine.cheat base._engine else base._engine
          }
  maybe id frugal megabytes $ case (result, fails) of
    (Just res, Nothing) -> do
      expected <- parseExpressionThrows' MONOFORM res
      (yielded -> morphed, _, _) <- morph expr emptyState ctx
      check morphed expected
    (Nothing, Just message) ->
      morph expr emptyState ctx `shouldThrow` (\err -> message `isInfixOf` show (err :: SomeException))
    _ -> expectationFailure "The pack holds neither a single 'result' nor a single 'fails'"

spec :: Spec
spec = do
  known <- runIO fixtureLambdas

  normalizationCandidates
  morphingRules known
  inferredSteps
  ruleOrdering
  resourceLimits
  kindredFirings
  adoptedSymbols
  adoptedBranches
  cachedReads
  loopFacts
  worldObjects
  where
    ruleOrdering = do
      describe "insideUniverse" $ do
        let universe = "[[ y -> [[ D> 02- ]] ]]"
            reduced src = do
              univ <- parseExpressionThrows universe
              target <- parseExpressionThrows src
              (extended, ctx, _) <- insideUniverse target univ =<< defaultReduceContext ExRoot
              (outcome, _, _) <- dataize extended emptyState ctx
              pure outcome
        it "reduces an expression the program does not contain" $ do
          value <- reduced "Q.y"
          value `shouldBe` Dataized (BtOne "02")
        it "normalizes what it is handed before 𝔻 sees it" $ do
          value <- reduced "[[ x -> [[ D> 01- ]] ]].x"
          value `shouldBe` Dataized (BtOne "01")
        it "keeps the site the caller names what it reduces by" $ do
          univ <- parseExpressionThrows universe
          target <- parseExpressionThrows "Q.y"
          ctx <- defaultReduceContext ExRoot
          (_, aiming, _) <- insideUniverse target univ ctx{_site = ExDispatch ExXi (AtLabel "ψ")}
          aiming._site `shouldBe` ExDispatch ExXi (AtLabel "ψ")
        it "refuses a universe which is not a formation" $ do
          target <- parseExpressionThrows "Q.y"
          (insideUniverse target ExRoot =<< defaultReduceContext ExRoot)
            `shouldThrow` (\e -> "not a formation" `isInfixOf` show (e :: SomeException))

      describe "morphing is order-independent under --shuffle" $ do
        let cases =
              [ ("a byte formation", ExFormation [BiDelta (BtOne "00")], ExRoot, ExFormation [BiDelta (BtOne "00")])
              , ("termination", ExTermination, ExRoot, ExTermination)
              , ("xi", ExXi, ExRoot, ExTermination)
              , ("the global object", ExRoot, ExRoot, ExTermination)
              ,
                ( "a dispatch over a formation"
                , ExDispatch ExRoot (AtLabel "x")
                , ExFormation [BiTau (AtLabel "x") (ExFormation [BiVoid AtRho])]
                , ExFormation [BiTau AtRho ExRoot]
                )
              ]
        forM_ cases $ \(desc, input, univ, expected) ->
          it ("morphs " ++ desc ++ " to the same form across 100 random rule orders") $ do
            results <-
              replicateM
                100
                ( fst . fst
                    <$> (morph' (input, (univ, Nothing) :| []) univ emptyState =<< defaultReduceContext ExRoot)
                )
            nub results `shouldBe` [expected]

      describe "morphing 'md' is disjoint from 'ml'" $ do
        ctx <- runIO (defaultReduceContext ExRoot)
        let rctx = RuleContext (execBuildTerm ExRoot ctx) Nothing (_normal linked) False
            morphRule :: String -> Yaml.MorphRule
            morphRule nm =
              fromMaybe (error ("no morphing rule named " ++ nm)) (find (\r -> r.name == nm) Yaml.morphingRules)
            asRule :: Yaml.MorphRule -> Yaml.Rule
            asRule r = Yaml.Rule r.name Nothing Nothing r.match ExRoot r.when Nothing Nothing
            lambdaFormation = ExFormation [BiLambda (Function "L_dummy"), BiVoid AtRho]
        it "does not fire on a λ-bearing formation dispatch" $ do
          subst <-
            matchFirst [substEmpty] (ExDispatch lambdaFormation (AtLabel "x")) (asRule (morphRule "md")) rctx
          subst `shouldBe` Nothing
        it "still fires on a non-λ-formation dispatch" $ do
          subst <- matchFirst [substEmpty] (ExDispatch ExXi (AtLabel "x")) (asRule (morphRule "md")) rctx
          isJust subst `shouldBe` True
        it "drills a chained λ-formation dispatch down to the base 'ml'" $ do
          let base = ExFormation [BiLambda (Function "F")]
              chain = ExDispatch (ExDispatch (ExDispatch base (AtLabel "a")) (AtLabel "b")) (AtLabel "c")
          (morph' (chain, (ExRoot, Nothing) :| []) ExRoot emptyState =<< defaultReduceContext ExRoot)
            `shouldThrow` (\e -> "No entry of --symbolic answers the λ function 'F'" `isInfixOf` show (e :: SomeException))

normalizationCandidates :: Spec
normalizationCandidates =
  describe "normalization candidates" $ do
    skipped <- runIO (parseExpressionThrows "⟦ x ↦ ∅ ⟧(ρ ↦ Φ).x")
    exposed <- runIO (parseExpressionThrows "⟦ x ↦ ∅ ⟧.x")
    unread <- runIO (parseExpressionThrows "⟦ x ↦ ∅, φ ↦ ⟦⟧ ⟧(ρ ↦ Φ)(x ↦ ⟦ a ↦ ∅ ⟧.a)")
    let rules = [step | name <- ["null", "skip"], step <- linked._normalization, step._name == name]
        using steps = linked{_normalization = steps, _matching = every steps}
        cheating = Engine.cheat (using (filter ((== "skip") . (._name)) rules))
        setup = do
          ctx <- defaultReduceContext ExRoot
          facts <- factual False
          events <- newIORef []
          steps <- newIORef []
          map (._name) rules `shouldBe` ["null", "skip"]
          pure
            ( ctx
                { _engine = using rules
                , _facts = Just facts
                , _saveEval = \e -> modifyIORef' events (e :)
                , _saveStep = \s -> modifyIORef' steps (s :)
                }
            , reverse <$> readIORef events
            , reverse <$> readIORef steps
            )
        run ctx term = normalized term ((term, Nothing) :| []) ctx
        exceeded (OutOfSteps (Cycles 1)) = True
        exceeded _ = False
        emptied events = [(name, source) | EvEmptied _ name source <- events]
    before setup $ do
      it "reports the cycle limit without emptying the void exposed by skip" $ \(ctx, events, steps) -> do
        run ctx{_maxCycles = 1} skipped `shouldThrow` exceeded
        steps `shouldReturn` [exposed]
        records <- events
        [limit | EvExceeded _ limit _ _ <- records] `shouldBe` [1]
        emptied records `shouldBe` []
      it "leaves the first void name for the next accepted step after a probe" $ \(ctx, events, _) -> do
        other <- parseExpressionThrows "⟦ y ↦ ∅ ⟧.y"
        run ctx{_maxCycles = 1} skipped `shouldThrow` exceeded
        (answer, _, name) <- run ctx other
        (answer, name) `shouldBe` (ExTermination, Just (ExMeta "n·⊥0"))
        (emptied <$> events) `shouldReturn` [(ExMeta "n·⊥0", other)]
      it "empties the exposed void once when the second cycle is allowed" $ \(ctx, events, steps) -> do
        (answer, _, name) <- run ctx{_maxCycles = 2} skipped
        (answer, name) `shouldBe` (ExTermination, Just (ExMeta "n·⊥0"))
        steps `shouldReturn` [exposed, ExTermination]
        records <- events
        emptied records `shouldBe` [(ExMeta "n·⊥0", exposed)]
        [limit | EvExceeded _ limit _ _ <- records] `shouldBe` []

      it "does not commit a no-op or the probes that follow a failed rule" $ \(ctx, events, steps) -> do
        let idle = Step "idle" (\_ expr -> pure (Just (expr, [(expr, ExTermination)])))
            broken = Step "broken" (\_ _ -> ioError (userError "failed probe"))
        (unchanged, _, name) <- run ctx{_engine = using [idle]} exposed
        (unchanged, name) `shouldBe` (exposed, Nothing)
        let probing = ctx{_engine = using (broken : rules)}
        run probing{_maxCycles = 0} exposed
          `shouldThrow` (\err -> "--max-cycles=0" `isInfixOf` show (err :: SomeException))
        run probing{_maxCycles = 0, _depthSensitive = True} exposed
          `shouldThrow` (\err -> "failed probe" `isInfixOf` show (err :: IOError))
        steps `shouldReturn` []
        (emptied <$> events) `shouldReturn` []
      it "does not postpone an argument just to check a skip at the depth limit" $ \(ctx, events, steps) -> do
        run ctx{_engine = cheating, _maxDepth = 0, _depthSensitive = True} unread
          `shouldThrow` (\err -> "--max-depth=0" `isInfixOf` show (err :: SomeException))
        steps `shouldReturn` []
        records <- events
        [name | EvShared _ name _ <- records] `shouldBe` []
        named ctx._sides ExRoot `shouldReturn` ExMeta "n·1"

      it "publishes the first postponed name once when retrying a rejected skip" $ \(ctx, events, steps) -> do
        callee <- parseExpressionThrows "⟦ x ↦ ∅, φ ↦ ⟦⟧ ⟧"
        body <- parseExpressionThrows "⟦ a ↦ ∅ ⟧.a"
        let trial = ctx{_engine = cheating}
            first = ExMeta "n·1"
            expected = ExApplication callee (ArTau (AtLabel "x") first)
        run trial{_maxCycles = 0} unread
          `shouldThrow` (\err -> "--max-cycles=0" `isInfixOf` show (err :: SomeException))
        beforeRetry <- events
        [name | EvShared _ name _ <- beforeRetry] `shouldBe` []
        steps `shouldReturn` []
        (answer, _, _) <- run trial unread
        answer `shouldBe` expected
        steps `shouldReturn` [expected]
        records <- events
        [(name, source) | EvShared _ name source <- records] `shouldBe` [(first, body)]
        named ctx._sides ExRoot `shouldReturn` ExMeta "n·2"

morphingRules :: Lambdas -> Spec
morphingRules known = do
  describe "cached voids" $ do
    let observe action = do
          ctx <- defaultReduceContext ExRoot
          facts <- factual False
          events <- newIORef []
          let record (EvEmptied _ _ origin) = modifyIORef' events (origin :)
              record _ = pure ()
              loud = ctx{_engine = Engine.cheat linked, _facts = Just facts, _saveEval = record}
          _ <- action loud (silenced (const (pure ())) loud)
          reverse <$> readIORef events
    it "names an origin once when the outer alias is opened before the inner one" $ do
      origin <- parseExpressionThrows "⟦ missing ↦ ∅ ⟧.missing"
      events <- observe $ \loud quiet -> do
        inner <- separate loud._sides origin
        outer <- separate loud._sides inner
        mapM_ (forced quiet) [inner, outer]
        mapM_ (forced loud) [outer, outer]
      events `shouldBe` [origin]
    it "keeps the original void when a second cached argument applies it" $ do
      origin <- parseExpressionThrows "⟦ missing ↦ ∅ ⟧.missing"
      let argument = ArTau (AtLabel "held") ExRoot
      events <- observe $ \loud quiet -> do
        inner <- separate loud._sides origin
        outer <- separate loud._sides (ExApplication inner argument)
        mapM_ (forced quiet) [inner, outer]
        void (forced loud outer)
      events `shouldBe` [origin, ExApplication (ExMeta "n·⊥0") argument]
    it "keeps a void in an unused cached argument separate from a literal bottom" $ do
      origin <- parseExpressionThrows "⟦ missing ↦ ∅ ⟧.missing"
      events <- observe $ \loud quiet -> do
        unused <- separate loud._sides origin
        literal <- separate loud._sides ExTermination
        mapM_ (forced quiet) [unused, literal]
        void (forced loud literal)
      events `shouldBe` []

    it "keeps a discarded read silent when the cached answer is a literal bottom" $ do
      origin <- parseExpressionThrows "⟦ missing ↦ ∅ ⟧.missing"
      hidden <- newIORef []
      events <- observe $ \loud _ -> do
        let discard = Step "discard" $ \_ expr -> pure $ case expr of
              ExApplication ExRoot (ArTau _ body) | body == ExTermination || unfilled body -> Just (ExTermination, [(expr, ExTermination)])
              _ -> Nothing
            rules = filter ((== "null") . (._name)) linked._normalization ++ [discard]
            engine = linked{_normalization = rules, _matching = every rules}
            record (EvEmptied _ _ source) = modifyIORef' hidden (source :)
            record _ = pure ()
        side <- separate loud._sides (ExApplication ExRoot (ArTau (AtLabel "held") origin))
        void (forced (silenced record loud{_engine = engine}) side)
        void (forced loud side)
      quiet <- readIORef hidden
      (quiet, events) `shouldBe` ([origin], [])

  describe "morph" $ do
    let resources = "test-resources/morph-packs"
    packs <- runIO (allPathsIn resources)
    morphingPacks resources packs
    protocolAttributes
  where
    morphingPacks resources packs = do
      forM_ packs (\pth -> it (makeRelative resources pth) (testMorph id shouldBe known pth))
      forM_
        packs
        ( \pth ->
            it
              (makeRelative resources pth ++ " with the bindings of every formation reversed")
              (testMorph reversed (\morphed expected -> morphed `shouldSatisfy` alike expected) known pth)
        )

      it "reports the chain of steps oldest first" $ do
        expr <- parseExpressionThrows "[[ D> 00- ]]"
        (yielded -> morphed, chain, _) <- morph expr emptyState =<< defaultReduceContext ExRoot
        morphed `shouldBe` expr
        map snd chain `shouldBe` [Just (Morphing, "mf"), Nothing]
        map fst chain `shouldBe` [expr, expr]

      it "resolves Φ to the world it has already normalized" $ do
        expr <- parseExpressionThrows "[[ w -> [[ ]](^ -> [[ ]]), y -> Q.w ]]"
        loc <- parseExpressionThrows "Q.y"
        saved <- newIORef (0 :: Int)
        ctx <- defaultReduceContext loc
        _ <- morph expr emptyState ctx{_saveStep = const (modifyIORef' saved (+ 1))}
        readIORef saved `shouldReturn` 2

      it "tells the protocol the world it has normalized" $ do
        expr <- parseExpressionThrows "[[ ezh -> [[ D> 0E- ]] ]]"
        told <- newIORef []
        ctx <- defaultReduceContext ExRoot
        _ <- morph expr emptyState ctx{_saveEval = \record -> modifyIORef' told (record :)}
        records <- readIORef told
        [world | EvWorld world <- records] `shouldBe` [expr]

      it "tells the protocol the term it came to as its last record" $ do
        expr <- parseExpressionThrows "[[ wz -> [[ kq -> [[ D> 1F- ]] ]], y -> Q.wz.kq ]]"
        loc <- parseExpressionThrows "Q.y"
        told <- newIORef []
        ctx <- defaultReduceContext loc
        (yielded -> morphed, _, _) <-
          morph expr emptyState ctx{_saveEval = \record -> modifyIORef' told (record :)}
        records <- readIORef told
        [term | EvMorphed _ term <- take 1 records] `shouldBe` [morphed]

      it "tells the protocol nothing of the premises it morphed inside its own block" $ do
        expr <- parseExpressionThrows "[[ ox -> [[ ty -> [[ gu -> [[ D> 2A- ]] ]] ]], y -> Q.ox.ty.gu ]]"
        loc <- parseExpressionThrows "Q.y"
        told <- newIORef []
        ctx <- defaultReduceContext loc
        _ <- morph expr emptyState ctx{_saveEval = \record -> modifyIORef' told (record :)}
        records <- readIORef told
        length [term | EvMorphed _ term <- records] `shouldBe` 1

      it "tells the protocol the term a normalize premise came from beside the term it came to" $ do
        expr <- parseExpressionThrows "⟦ wy ↦ ⟦ kx ↦ ∅ ⟧, y ↦ Φ.wy( kx ↦ Φ.vu ) ⟧"
        loc <- parseExpressionThrows "Q.y"
        told <- newIORef []
        ctx <- defaultReduceContext loc
        _ <- morph expr emptyState ctx{_saveEval = \record -> modifyIORef' told (record :)}
        records <- readIORef told
        head' <- parseExpressionThrows "⟦ kx ↦ ∅ ⟧( kx ↦ Φ.vu )"
        [source | EvNormalized _ source _ <- records] `shouldContain` [head']

      it
        "tells the protocol nothing of a normalize premise that only dropped the arguments of the term it came to"
        $ do
          expr <- parseExpressionThrows "⟦ zq ↦ ⊥, y ↦ Φ.zq( ab ↦ Φ.zq ) ⟧"
          loc <- parseExpressionThrows "Q.y"
          told <- newIORef []
          ctx <- defaultReduceContext loc
          _ <- morph expr emptyState ctx{_saveEval = \record -> modifyIORef' told (record :)}
          records <- readIORef told
          [source | EvNormalized _ source@(ExApplication _ _) _ <- records] `shouldBe` []
    protocolAttributes = do
      it "counts both the initial dispatch and the sibling it reads" $ do
        expr <- parseExpressionThrows "[[ v -> [[ D> 3F- ]], r -> $.v ]].r"
        told <- newIORef []
        ctx <- defaultReduceContext ExRoot
        _ <- morph expr emptyState ctx{_saveEval = \record -> modifyIORef' told (record :)}
        records <- readIORef told
        length [() | EvDispatched <- records] `shouldBe` 2

      it "tells the protocol every attribute morphing took off a formation" $ do
        expr <- parseExpressionThrows "[[ yk -> [[ ub -> [[ zo -> [[ D> 3C- ]] ]] ]], y -> Q.yk.ub.zo ]]"
        loc <- parseExpressionThrows "Q.y"
        told <- newIORef []
        ctx <- defaultReduceContext loc
        _ <- morph expr emptyState ctx{_saveEval = \record -> modifyIORef' told (record :)}
        records <- readIORef told
        length [() | EvDispatched <- records] `shouldBe` 3

      it "tells the protocol no dispatch of an attribute the formation lacks" $ do
        expr <- parseExpressionThrows "[[ yk -> [[ ]], y -> Q.yk.ub ]]"
        loc <- parseExpressionThrows "Q.y"
        told <- newIORef []
        ctx <- defaultReduceContext loc
        _ <- morph expr emptyState ctx{_saveEval = \record -> modifyIORef' told (record :)}
        records <- readIORef told
        length [() | EvDispatched <- records] `shouldBe` 1

      it "tells the protocol of a formation that took its void ρ from the one it was dispatched from" $ do
        expr <-
          parseExpressionThrows
            "[[ hu -> [[ fi -> [[ ^ -> ?, D> 4B- ]], ox -> [[ D> 5D- ]] ]], y -> Q.hu.fi ]]"
        loc <- parseExpressionThrows "Q.y"
        told <- newIORef []
        ctx <- defaultReduceContext loc
        _ <- morph expr emptyState ctx{_saveEval = \record -> modifyIORef' told (record :)}
        records <- readIORef told
        length [() | EvParented <- records] `shouldBe` 1

inferredSteps :: Spec
inferredSteps = do
  describe "morph'" $
    test'
      morph'
      [
        ( "[[ D> 00- ]] => [[ D> 00- ]]"
        , ExFormation [BiDelta (BtOne "00")]
        , ExRoot
        , ExFormation [BiDelta (BtOne "00")]
        )
      , ("T => T", ExTermination, ExRoot, ExTermination)
      , ("$ => X", ExXi, ExRoot, ExTermination)
      , ("Q => X", ExRoot, ExRoot, ExTermination)
      ,
        ( "Q.x (Q -> [[ x -> [[]] ]]) => [[]]"
        , ExDispatch ExRoot (AtLabel "x")
        , ExFormation [BiTau (AtLabel "x") (ExFormation [])]
        , ExFormation []
        )
      ,
        ( "Q.x (Q -> [[ x -> [[ ^ -> ? ]] ]]) => [[ ρ -> Q ]]"
        , ExDispatch ExRoot (AtLabel "x")
        , ExFormation [BiTau (AtLabel "x") (ExFormation [BiVoid AtRho])]
        , ExFormation [BiTau AtRho ExRoot]
        )
      ,
        ( "[[ x -> ? ]](x -> $.foo) => T"
        , ExApplication
            (ExFormation [BiVoid (AtLabel "x")])
            (ArTau (AtLabel "x") (ExDispatch ExXi (AtLabel "foo")))
        , ExRoot
        , ExTermination
        )
      ,
        ( "Q => [[]] (a universe distinct from Φ) => [[]]"
        , ExRoot
        , ExFormation []
        , ExFormation []
        )
      ]

  describe "inferred" $
    it "morphs a premise in the universe it names, not in the one the frame is in" $ do
      world <- parseExpressionThrows "[[ x -> [[ ]] ]]"
      ctx <- defaultReduceContext ExRoot
      Just (Answered _ answer, _) <-
        inferred
          ExRoot
          ExRoot
          emptyState
          ctx
          [direct (\_ _ -> [Morphs ExRoot world (pure . Concludes . Answered (Morphing, "premise"))])]
      answer `shouldBe` world

  describe "morph' fails when no morphing rule matches the term" $
    it "throws instead of looping when handed a bare, unmatched meta" $
      (morph' (ExMeta "unbound", (ExRoot, Nothing) :| []) ExRoot emptyState =<< defaultReduceContext ExRoot)
        `shouldThrow` (\e -> "Morphing expects a normal form" `isInfixOf` show (e :: SomeException))

  describe "execBuildTerm 'morph'" $ do
    let univ = ExFormation []
    it "throws when not given exactly one expression argument" $ do
      ctx <- defaultReduceContext ExRoot
      execBuildTerm univ ctx "morph" [] substEmpty
        `shouldThrow` (\e -> "requires exactly 1 expression argument" `isInfixOf` show (e :: SomeException))
    it "morphs a single expression argument to its already-normal form" $ do
      ctx <- defaultReduceContext ExRoot
      result <-
        execBuildTerm univ ctx "morph" [ArgExpression (ExFormation [BiDelta (BtOne "00")])] substEmpty
      case result of
        TeExpression expr -> expr `shouldBe` ExFormation [BiDelta (BtOne "00")]
        _ -> expectationFailure "expected TeExpression"

resourceLimits :: Spec
resourceLimits = do
  describe "stops by the clock of --max-seconds" $ do
    it "fails a morphing that fires nothing once the deadline has passed" $ do
      expr <- parseExpressionThrows "[[ k -> [[ D> 3F- ]] ]]"
      deadline <- overdue 17
      ctx <- defaultReduceContext ExRoot
      morph expr emptyState ctx{_deadline = Just deadline}
        `shouldThrow` (\e -> "--max-seconds=17" `isInfixOf` show (e :: SomeException))
    it "leaves a partial morphing in place once the deadline has passed" $ do
      expr <- parseExpressionThrows "[[ q -> [[ D> 5A- ]] ]]"
      deadline <- overdue 23
      ctx <- defaultReduceContext ExRoot
      (residue, _, _) <- morph expr emptyState ctx{_deadline = Just deadline, _partial = True}
      residue `shouldBe` Unfinished expr
    it "fails a normalization once the deadline has passed" $ do
      expr <- parseExpressionThrows "[[ w -> [[ y -> ? ]]( y -> [[ ]] ) ]]"
      deadline <- overdue 19
      ctx <- defaultReduceContext ExRoot
      normalized expr ((expr, Nothing) :| []) ctx{_deadline = Just deadline}
        `shouldThrow` (\e -> "--max-seconds=19" `isInfixOf` show (e :: SomeException))

  describe "stops a shared term by --max-nodes" $
    it "rejects a term exceeding a million nodes even if the count exceeds a machine integer" $ do
      let doubled inner = ExFormation [BiTau AtRho inner, BiTau (AtLabel "qa") inner]
          deep = iterate doubled (ExFormation [BiLambda (FnSymbol 3)]) !! 60
      ctx <- defaultReduceContext ExRoot
      timeout 10000000 (normalized deep ((deep, Nothing) :| []) ctx{_maxNodes = Just 1000000})
        `shouldThrow` (\e -> "--max-nodes=1000000" `isInfixOf` show (e :: SomeException))

  describe "stops pure work by --max-memory" $
    it "fails a walk whose heap outgrows the limit before it finishes" $ do
      performMajorGC
      live <- gcdetails_live_bytes . gc <$> getRTSStats
      ctx <- defaultReduceContext ExRoot
      let cap = Just (fromIntegral live + 64000000)
      timeout
        20000000
        ( supervised
            ctx{_maxMemory = cap}
            ( awaited
                ctx{_maxMemory = cap}
                (evaluate (Map.size (Map.fromList [(key, show key) | key <- [1 .. 1500000 :: Int]])))
            )
        )
        `shouldThrow` (\e -> "limit of memory" `isInfixOf` show (e :: SomeException))

  describe "salvaged" $ do
    let salvaging :: (Expression -> Bool) -> IO (Expression, Maybe Expression)
        salvaging normal = do
          expr <- parseExpressionThrows "[[ ye -> [[ to -> [[ D> 6B- ]] ]].to ]]"
          deadline <- overdue 43
          ctx <- defaultReduceContext ExRoot
          (expr,)
            <$> timeout
              10000000
              ( salvaged
                  ctx{_deadline = Just deadline, _engine = ctx._engine{_cheats = True, _normal = normal}}
                  expr
                  <* threadDelay 200000
              )
    it "leaves a residue as it is once the clock has cut a step of finishing it" $ do
      (expr, residue) <- salvaging (const False)
      residue `shouldBe` Just expr
    it "leaves a residue as it is once the watch has cut the work that takes no step" $ do
      (expr, residue) <-
        salvaging
          ( \term ->
              even
                (length (show (product (map fromIntegral [unNodeCount (countNodes term) .. 3000000]) :: Integer)))
          )
      residue `shouldBe` Just expr

  describe "stops the bookkeeping of the places of copies" $
    it "ends a walk that takes no step once the deadline has passed" $ do
      deadline <- overdue 31
      facts <- factual True
      ctx <- defaultReduceContext ExRoot
      let grown :: Int -> Int -> Expression
          grown 0 leaf = ExDispatch ExRoot (AtLabel (T.pack ("nu" <> show leaf)))
          grown depth leaf =
            ExApplication
              (grown (depth - 1) (2 * leaf))
              (ArTau (AtLabel "om") (grown (depth - 1) (2 * leaf + 1)))
      supervised ctx{_deadline = Just deadline} (starting ctx{_facts = Just facts} (grown 18 1))
        `shouldThrow` (\e -> "--max-seconds=31" `isInfixOf` show (e :: SomeException))

kindredFirings :: Spec
kindredFirings = do
  describe "looks for kindred firings with a shared operand" $ do
    it "does not abstract the entire operand for each call" $ do
      memo <- memoized True
      ctx <- defaultReduceContext ExRoot
      let operand =
            ExFormation
              [BiTau (AtLabel (T.pack (show idx))) (ExFormation [BiLambda (FnSymbol idx)]) | idx <- [1 .. 5000]]
          call idx = do
            let argument = ExDispatch ExRoot (AtLabel (T.pack (show idx)))
            _ <- kindred ctx{_memo = memo} (ExApplication operand (ArTau AtRho argument))
            placed memo argument idx
      timeout 2000000 (mapM_ call [1 .. 3000]) `shouldReturn` Just ()

    it "uses the new symbol of a nested operand after a lookup" $ withLambdasOf "- λ: L_f\n  dataize:\n    𝛿1: $.x\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n" $ \file -> do
      memo <- memoized True
      entries <- readLambdas file
      ctx <- (\base -> base{_symbolic = entries}) <$> defaultReduceContext ExRoot
      let foot = ExDispatch ExRoot (AtLabel "foot")
          top = ExDispatch ExRoot (AtLabel "top")
          form term = ExFormation [BiTau (AtLabel "x") term, BiLambda (Function "L_f")]
      first <- named ctx._sides (form foot)
      next <- named ctx._sides (form top)
      placed memo foot 16
      kindle ctx._sides memo Nothing first (Firing "L_f" [Left 16] [] Nothing) (Joined foot)
      _ <- kindred ctx{_memo = memo} next
      placed memo top 9
      kin <- kindred ctx{_memo = memo} next
      either (const Map.empty) (\(_, pairing, _) -> pairing) kin `shouldBe` Map.singleton 16 9

  describe "looks for a kindred firing in a term holding the level below it twice" $
    it "walks every distinct term once" $ do
      let doubled :: T.Text -> Expression -> Expression
          doubled label inner = ExFormation [BiTau AtRho inner, BiTau (AtLabel label) inner]
          leaf = ExFormation [BiDelta (BtOne "01")]
          deep :: T.Text -> Expression
          deep label = iterate (doubled label) leaf !! 60
      memo <- memoized True
      ctx <- defaultReduceContext ExRoot
      placed memo leaf 1
      found <- timeout 10000000 $ do
        kindle
          ctx._sides
          memo
          Nothing
          (deep "x")
          (Firing "L_f" [] [] Nothing)
          (Joined (ExFormation [BiLambda (FnSymbol 2)]))
        kin <- kindred ctx{_memo = memo} (deep "y")
        pure (either (const []) (\(_, _, swaps) -> concat swaps) kin)
      found `shouldBe` Just []

  describe "takes the answer of a kindred firing holding the level below it twice" $
    it "renames every distinct term once" $ do
      let doubled :: Expression -> Expression
          doubled inner = ExFormation [BiTau AtRho inner, BiTau (AtLabel "zo") inner]
          deep :: Int -> Expression
          deep idx = iterate doubled (ExFormation [BiLambda (FnSymbol idx)]) !! 60
          form :: Int -> Expression
          form idx =
            ExFormation
              [BiTau (AtLabel "on") (ExFormation [BiLambda (FnSymbol idx)]), BiLambda (Function "L_f")]
          kept :: Expression
          kept = deep 1
      memo <- memoized True
      ctx <- defaultReduceContext ExRoot
      renamed <- timeout 10000000 $ do
        kindle ctx._sides memo Nothing (form 1) (Firing "L_f" [Left 1] [kept] Nothing) (Joined kept)
        kin <- kindred ctx{_memo = memo} (form 2)
        answer <- either (const (pure Raised)) (\found -> adopted ctx{_memo = memo} found (form 2)) kin
        evaluate (hashExpression (ended answer))
      renamed `shouldBe` Just (hashExpression (deep 2))

adoptedSymbols :: Spec
adoptedSymbols =
  describe "defines fresh symbols when adopting an answer" $ do
    let symbol idx = ExFormation [BiLambda (FnSymbol idx)]
        form idx = ExFormation [BiLambda (Function "L_outer"), BiTau AtPhi (symbol idx)]
        owned coin = replay (Firing "L_outer" [Left 7] [] Nothing) (Joined (symbol 19)) [(19, coin)]
        side coin =
          replay
            (Firing "L_outer" [] [symbol 19] Nothing)
            (Joined (symbol 20))
            [(19, coin), (20, Joint (symbol 7) (Left 7) (19, 3) Nothing Nothing)]
        replay firing answer coins = do
          memo <- memoized True
          base <- defaultReduceContext ExRoot
          spent <- newIORef 31
          records <- newIORef []
          let ctx = base{_memo = memo, _minted = spent, _saveEval = \record -> modifyIORef' records (record :)}
          struck memo coins
          minting ctx firing answer
          kindle ctx._sides memo Nothing (form 7) firing answer
          Right kin <- kindred ctx (form 13)
          _ <- adopted ctx kin (form 13)
          readIORef records
        together first second =
          replay
            (Firing "L_outer" [Left 7] [] Nothing)
            (Answer (symbol 20) (symbol 19) Nothing)
            [(20, first), (19, second)]
        dispatch idx = ExDispatch (symbol idx) AtPhi
    it "defines the owned symbol referenced by an earlier opaque result" $ do
      events <- together (Opaqued (dispatch 19)) (Opaqued (dispatch 7))
      let definitions = [(idx, term) | EvOpaqued _ idx term <- reverse events]
      [(normal, definitions) | EvRenamed _ _ normal _ _ <- events]
        `shouldBe` [(symbol 33, [(32, dispatch 33), (33, dispatch 13)])]
    it "keeps both sides of a joint definition tied to the returned symbols" $ do
      events <- together (Joint (symbol 7) (Left 7) (20, 19) Nothing Nothing) (Opaqued (dispatch 7))
      [ (joined, left, right, idx)
        | EvJoined _ _ _ joined (left, right) _ _ <- events
        , EvOpaqued _ idx _ <- events
        ]
        `shouldBe` [(32, 32, 33, 33)]
    it "keeps a cycle tied to the opaque symbol that refers back to it" $ do
      events <- together (Cycle Dataization (symbol 7) (symbol 20) (dispatch 19)) (Opaqued (dispatch 20))
      [ (idx, call, other, term)
        | EvLooped _ _ _ _ (Just (idx, call)) <- events
        , EvOpaqued _ other term <- events
        ]
        `shouldBe` [(32, dispatch 33, 33, dispatch 32)]
    it "renames the application that fed a symbol" $ do
      records <- owned (Fed (ExApplication (symbol 7) (ArTau AtPhi (symbol 7))))
      [(idx, term) | EvFed _ idx term <- records]
        `shouldBe` [(32, ExApplication (symbol 13) (ArTau AtPhi (symbol 13)))]
    it "renames the origin, site and call of a loop" $ do
      records <- owned (Cycle Dataization (form 7) (symbol 7) (ExDispatch (symbol 7) AtPhi))
      [(judgment, origin, site, call) | EvLooped _ judgment origin site call <- records]
        `shouldBe` [(Dataization, form 13, symbol 13, Just (32, ExDispatch (symbol 13) AtPhi))]

    it "renames a fed symbol used only as a side of a join" $ do
      events <- side (Fed (form 7))
      [term | EvJoined _ _ _ _ (left, _) _ _ <- events, EvFed _ idx term <- events, idx == left]
        `shouldBe` [form 13]
    it "renames a deferred copy used only as a side of a join" $ do
      events <- side (Postponed Morphing (form 7) (Just (symbol 7)) (ExDispatch (symbol 7) AtPhi))
      [ (copy, call, site)
        | EvJoined _ _ _ _ (left, _) _ _ <- events
        , EvDeferred _ idx Morphing copy call site <- events
        , idx == left
        ]
        `shouldBe` [(form 13, Just (symbol 13), ExDispatch (symbol 13) AtPhi)]

adoptedBranches :: Spec
adoptedBranches =
  describe "adopts a branch using one field of a fork" $ do
    let replay :: Maybe Int -> Int -> [Int] -> IO ([T.Text], [Int], [Int])
        replay argument source sites = do
          let symbol :: Int -> Expression
              symbol idx = ExFormation [BiLambda (FnSymbol idx)]
              form :: Int -> Expression
              form idx = ExFormation [BiLambda (Function "L_outer"), BiTau AtPhi (symbol idx)]
              side :: Int -> Expression
              side idx = ExFormation [BiTau AtPhi (symbol idx), BiTau (AtLabel "other") (symbol 4)]
              fork = Firing "L_fork" [Left 1] [side 6, side 3] Nothing
              literal = BtOne "1B"
              result =
                Answer
                  (symbol 6)
                  (ExFormation [BiTau AtPhi (symbol 6), BiTau (AtLabel "unused") (ExFormation [BiDelta literal])])
                  Nothing
          memo <- memoized True
          base <- defaultReduceContext ExRoot
          spent <- newIORef 100
          records <- newIORef []
          body <- maybe (pure ExXi) (named base._sides . symbol) argument
          let ctx = base{_memo = memo, _minted = spent, _saveEval = \record -> modifyIORef' records (record :)}
              plus = Firing "L_plus" [Left 2] [] (Just (ExFormation [BiTau (AtLabel "body") body]))
          spell
            memo
            ([(1, BtOne "FF"), (13, BtOne "00"), (51, BtOne "42")] ++ [(idx, literal) | idx <- [2, 17, 26, 39]])
          struck memo [(6, Stamped), (5, Joint (symbol 1) (Left 1) (6, 3) Nothing Nothing)]
          remember memo plus (Just (form 2)) result
          minting ctx plus result
          remember memo fork (Just (side 6)) (Joined (side 5))
          minting ctx fork (Joined (side 5))
          kindle
            ctx._sides
            memo
            Nothing
            (form source)
            (Firing "L_outer" [] [] (Just (form source)))
            (Joined (symbol 5))
          answers <- forM sites $ \idx -> do
            Right kin <- kindred ctx (form idx)
            adopted ctx kin (form idx)
          events <- reverse <$> readIORef records
          pure
            ( [func | EvFiring _ func _ _ <- events]
            , [idx | EvJoined _ (Right (ExFormation [BiLambda (FnSymbol idx)])) _ _ _ _ _ <- events]
            , concatMap (symbols . ended) answers
            )
    it "does not replay the producer as more sites change an unrelated field" $
      replay Nothing 4 [13, 27, 38] `shouldReturn` ([], [], [5, 5, 5])
    it "does not replay the chain when more sites name the same bytes" $
      replay Nothing 2 [17, 26, 39] `shouldReturn` ([], [], [5, 5, 5])
    it "replays the producer for each different condition" $
      replay Nothing 1 [13, 27, 38] `shouldReturn` (replicate 3 "L_fork", [13, 27, 38], [101, 102, 103])
    it "replays both producers when a data operand changes" $
      replay Nothing 2 [51, 79]
        `shouldReturn` (["L_fork", "L_plus", "L_fork", "L_plus"], [1, 1], [102, 104])
    it "returns to the original result after a different operand" $
      replay Nothing 2 [17, 51, 39] `shouldReturn` (["L_fork", "L_plus"], [1], [5, 102, 5])
    it "does not share a result when a named argument changes" $
      replay (Just 8) 8 [43] `shouldReturn` (["L_fork", "L_plus"], [1], [102])

cachedReads :: Spec
cachedReads = do
  describe "stops a renaming by the clock of --max-seconds" $
    it "fails an adoption once the deadline has passed" $ do
      let kept =
            ExFormation
              [ BiTau (AtLabel "qe") (ExFormation [BiLambda (FnSymbol 3)])
              , BiTau AtRho (ExFormation [BiLambda (FnSymbol 3)])
              ]
          form :: Int -> Expression
          form idx =
            ExFormation
              [BiTau (AtLabel "on") (ExFormation [BiLambda (FnSymbol idx)]), BiLambda (Function "L_g")]
      memo <- memoized True
      ctx <- defaultReduceContext ExRoot
      kindle ctx._sides memo Nothing (form 3) (Firing "L_g" [Left 3] [kept] Nothing) (Joined kept)
      kin <- kindred ctx{_memo = memo} (form 8)
      deadline <- overdue 29
      either
        (const (pure Raised))
        (\found -> adopted ctx{_memo = memo, _deadline = Just deadline} found (form 8))
        kin
        `shouldThrow` (\e -> "--max-seconds=29" `isInfixOf` show (e :: SomeException))

  describe "keeps no kindred firing that read a term the memo saw come down to two symbols" $
    it "finds no kin for a firing on another term" $
      withLambdasOf "- λ: L_mul\n  dataize:\n    𝛿1: $.b\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n" $ \file -> do
        let foot = ExDispatch (ExDispatch ExRoot (AtLabel "rq")) (AtLabel "foot")
            top = ExDispatch (ExDispatch ExRoot (AtLabel "rq")) (AtLabel "top")
            form :: Expression -> Expression
            form arg = ExFormation [BiTau (AtLabel "b") arg, BiLambda (Function "L_mul")]
        memo <- memoized True
        entries <- readLambdas file
        ctx <- (\base -> base{_symbolic = entries}) <$> defaultReduceContext ExRoot
        placed memo foot 16
        placed memo top 9
        placed memo top 24
        kindle
          ctx._sides
          memo
          Nothing
          (form top)
          (Firing "L_mul" [Left 24] [] Nothing)
          (Joined (ExFormation [BiLambda (FnSymbol 25)]))
        kin <- kindred ctx{_memo = memo} (form foot)
        isRight kin `shouldBe` False

  describe "looks for no kindred firing of a term the memo saw come down to two symbols" $
    it "finds no kin for a firing on that term" $
      withLambdasOf "- λ: L_mul\n  dataize:\n    𝛿1: $.b\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n" $ \file -> do
        let foot = ExDispatch (ExDispatch ExRoot (AtLabel "wk")) (AtLabel "foot")
            top = ExDispatch (ExDispatch ExRoot (AtLabel "wk")) (AtLabel "top")
            form :: Expression -> Expression
            form arg = ExFormation [BiTau (AtLabel "b") arg, BiLambda (Function "L_mul")]
        memo <- memoized True
        entries <- readLambdas file
        ctx <- (\base -> base{_symbolic = entries}) <$> defaultReduceContext ExRoot
        placed memo foot 16
        kindle
          ctx._sides
          memo
          Nothing
          (form foot)
          (Firing "L_mul" [Left 16] [] Nothing)
          (Joined (ExFormation [BiLambda (FnSymbol 25)]))
        placed memo top 9
        placed memo top 24
        kin <- kindred ctx{_memo = memo} (form top)
        isRight kin `shouldBe` False

loopFacts :: Spec
loopFacts = do
  describe "names a cut by the facts however wide they are" $
    it "names a cut held at the end of a wide fact long before the deadline" $ do
      let looping :: Expression
          looping = ExFormation [BiTau AtPhi (ExDispatch ExRoot (AtLabel "pz"))]
          wide :: Expression
          wide =
            ExFormation
              ( [ BiTau
                    (AtLabel (T.pack ("w" ++ show index)))
                    (ExFormation [BiTau (AtLabel (T.pack ("v" ++ show index))) (ExFormation [BiDelta (BtOne "5C")])])
                | index <- [1 :: Int .. 30000]
                ]
                  ++ [BiTau (AtLabel "kq") looping]
              )
      facts <- factual True
      told <- newIORef []
      base <- defaultReduceContext ExRoot
      noted base{_facts = Just facts} wide (ExDispatch ExRoot (AtLabel "cq"))
      due <- (+ 2) <$> getMonotonicTime
      ctx <-
        enter
          looping
          base
            { _acyclic = True
            , _maxLoops = 0
            , _facts = Just facts
            , _reckoning = True
            , _deadline = Just (Deadline (Duration "43" 43) due)
            , _saveEval = \record -> modifyIORef' told (record :)
            }
      _ <- timeout 10000000 (fired ExRoot ctx ExRoot emptyState looping)
      records <- readIORef told
      [answered | EvLooped _ _ _ _ (Just (_, answered)) <- records]
        `shouldBe` [ExDispatch (ExDispatch ExRoot (AtLabel "cq")) (AtLabel "kq")]

  describe "enters a formation again as many times as --max-loops allows" $ do
    it "enters twice under --max-loops=1" $ do
      let formation :: Expression
          formation = ExFormation [BiTau (AtLabel "kv") (ExDispatch ExRoot (AtLabel "zu")), BiTau AtPhi ExRoot]
      facts <- factual True
      base <- defaultReduceContext ExRoot
      ctx <- enter formation =<< enter formation base{_acyclic = True, _maxLoops = 1, _facts = Just facts}
      length ctx._entered `shouldBe` 2
    it "cuts the third entrance under --max-loops=1" $ do
      let formation :: Expression
          formation = ExFormation [BiTau (AtLabel "qe") (ExDispatch ExRoot (AtLabel "yo")), BiTau AtPhi ExRoot]
      facts <- factual True
      base <- defaultReduceContext ExRoot
      ( enter formation
          =<< enter formation
          =<< enter formation base{_acyclic = True, _maxLoops = 1, _facts = Just facts}
        )
        `shouldThrow` (\e -> "already inside" `isInfixOf` show (e :: SomeException))
    it "enters a formation that only resembles the one entered above it" $ do
      let formation :: Expression -> Expression
          formation arg = ExFormation [BiTau (AtLabel "t") arg, BiLambda (Function "L_vo")]
      facts <- factual True
      base <- defaultReduceContext ExRoot
      ctx <-
        enter (formation (ExFormation [BiLambda (FnSymbol 4)]))
          =<< enter
            (formation (ExDispatch ExRoot (AtLabel "pu")))
            base{_acyclic = True, _maxLoops = 0, _facts = Just facts}
      length ctx._entered `shouldBe` 2

worldObjects :: Spec
worldObjects = do
  describe "enters a fork by the site its entry names" $ do
    let fork :: Binding -> Expression
        fork rho =
          ExFormation
            [ rho
            , BiLambda (Function "L_fk")
            , BiTau (AtLabel "site🌵") (ExFormation [BiDelta (BtOne "01")])
            , BiTau (AtLabel "on🌵") (ExFormation [BiLambda (FnSymbol 3)])
            ]
        inner :: Expression
        inner = ExFormation [BiTau (AtLabel "ok") (ExFormation [BiLambda (FnSymbol 1)])]
        outer :: Expression
        outer =
          ExFormation
            [BiTau (AtLabel "left🌵") inner, BiTau (AtLabel "ok") (ExFormation [BiLambda (FnSymbol 2)])]
        sited :: (ReduceContext -> IO a) -> IO a
        sited act = withLambdasOf "- λ: L_fk\n  site: $.site🌵\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n" $ \file -> do
          entries <- readLambdas file
          base <- defaultReduceContext ExRoot
          act base{_symbolic = entries, _acyclic = True, _maxLoops = 0}
    it "enters a fork whose ρ is a part of the ρ of the fork above it" $ sited $ \base -> do
      ctx <- enter (fork (BiTau AtRho inner)) =<< enter (fork (BiTau AtRho outer)) base
      length ctx._entered `shouldBe` 2
    it "cuts a fork whose ρ is the ρ of the fork above it" $ sited $ \base ->
      (enter (fork (BiTau AtRho outer)) =<< enter (fork (BiTau AtRho outer)) base)
        `shouldThrow` (\e -> "already inside" `isInfixOf` show (e :: SomeException))
    it "cuts a fork whose ρ holds the ρ of the fork above it" $ sited $ \base ->
      (enter (fork (BiTau AtRho outer)) =<< enter (fork (BiTau AtRho inner)) base)
        `shouldThrow` (\e -> "already inside" `isInfixOf` show (e :: SomeException))
    it "cuts a fork whose ρ is void" $ sited $ \base ->
      (enter (fork (BiVoid AtRho)) =<< enter (fork (BiTau AtRho outer)) base)
        `shouldThrow` (\e -> "already inside" `isInfixOf` show (e :: SomeException))

  describe "places a formation among the objects of the world" $ do
    placedFacts
    circularFacts
    copiedVoids
    unmappedObjects

  describe "shares the arguments of a term holding the level below it twice" $ do
    it "walks every distinct argument once" $ do
      let doubled :: Expression -> Expression
          doubled inner =
            ExApplication
              (ExApplication (ExDispatch ExRoot (AtLabel "kv")) (ArTau (AtLabel "ra") inner))
              (ArTau (AtLabel "zu") inner)
          deep = iterate doubled (ExFormation [BiDelta (BtOne "3B")]) !! 60
      ctx <- defaultReduceContext ExRoot
      found <- timeout 10000000 (evaluate . hashExpression =<< shared ctx deep)
      found `shouldBe` Just (hashExpression deep)
    it "names every distinct argument once" $ do
      let doubled :: Expression -> Expression
          doubled inner =
            ExApplication
              (ExApplication (ExDispatch ExRoot (AtLabel "gw")) (ArTau (AtLabel "ob") inner))
              (ArTau (AtLabel "ef") inner)
          leaf =
            ExDispatch
              (ExApplication (ExDispatch ExRoot (AtLabel "yt")) (ArTau (AtLabel "hu") (ExFormation [])))
              (AtLabel "ik")
          deep =
            ExApplication (ExDispatch ExRoot (AtLabel "pm")) (ArTau (AtLabel "ux") (iterate doubled leaf !! 60))
      told <- newIORef []
      ctx <- defaultReduceContext ExRoot
      _ <- timeout 10000000 (shared ctx{_saveEval = \record -> modifyIORef' told (record :)} deep)
      records <- readIORef told
      length [name | EvShared _ name _ <- records] `shouldBe` 61
  where
    placedFacts = do
      it "places a formation by the object the fact table maps it to" $ do
        let body =
              ExApplication
                (ExDispatch ExRoot (AtLabel "zuq"))
                (ArTau (AtLabel "wo") (ExFormation [BiLambda (FnSymbol 7)]))
        facts <- factual True
        base <- defaultReduceContext ExRoot
        noted base{_facts = Just facts} (ExFormation [BiTau AtPhi body]) (ExDispatch ExRoot (AtLabel "nq"))
        fmap fst
          <$> declared
            ( ExFormation
                [ BiTau (AtLabel "nq") (ExFormation [BiVoid AtPhi])
                , BiTau (AtLabel "kel") (ExFormation [BiTau AtPhi body])
                ]
            )
            base{_facts = Just facts}
            (ExFormation [BiTau AtPhi body])
          `shouldReturn` Just (ExDispatch ExRoot (AtLabel "nq"))
      it "recalls every fact it follows on its way to the world, one by one" $ do
        let head' = ExFormation [BiVoid (AtLabel "ru"), BiTau AtPhi (ExDispatch ExXi (AtLabel "ru"))]
            copy =
              ExFormation
                [ BiTau (AtLabel "ru") (ExFormation [BiLambda (FnSymbol 6)])
                , BiTau AtPhi (ExDispatch ExXi (AtLabel "ru"))
                ]
            applied = ExApplication head' (ArTau (AtLabel "ru") (ExFormation [BiLambda (FnSymbol 6)]))
        facts <- factual True
        told <- newIORef []
        base <- defaultReduceContext ExRoot
        mapM_
          (uncurry (noted base{_facts = Just facts}))
          [(head', ExDispatch ExRoot (AtLabel "vex")), (copy, applied)]
        _ <-
          declared
            (ExFormation [BiTau (AtLabel "vex") head'])
            base{_facts = Just facts, _saveEval = \record -> modifyIORef' told (record :)}
            copy
        records <- readIORef told
        reverse [(term, reply) | EvRecalled _ term reply <- records]
          `shouldBe` [(copy, applied), (head', ExDispatch ExRoot (AtLabel "vex"))]
    circularFacts = do
      it "recalls every fact of a circle of facts once, whatever symbol the copy holds" $ do
        let recalls :: Int -> IO Int
            recalls symbol = do
              let head' = ExFormation [BiVoid (AtLabel "ko"), BiLambda (Function "L_jew")]
                  copy =
                    ExFormation
                      [BiTau (AtLabel "ko") (ExFormation [BiLambda (FnSymbol symbol)]), BiLambda (Function "L_jew")]
                  twin =
                    ExFormation
                      [ BiTau (AtLabel "ko") (ExFormation [BiLambda (FnSymbol symbol)])
                      , BiLambda (Function "L_jew")
                      , BiTau AtRho (ExDispatch ExRoot (AtLabel "jew"))
                      ]
                  answer = ExFormation [BiTau AtPhi twin]
              facts <- factual True
              told <- newIORef []
              base <- defaultReduceContext ExRoot
              mapM_
                (uncurry (noted base{_facts = Just facts}))
                [ (head', ExDispatch ExRoot (AtLabel "jew"))
                , (copy, ExApplication head' (ArTau (AtLabel "ko") (ExFormation [BiLambda (FnSymbol symbol)])))
                , (answer, copy)
                , (twin, ExDispatch answer AtPhi)
                ]
              mapM_
                ( \index ->
                    noted
                      base{_facts = Just facts}
                      (ExFormation [BiLambda (FnSymbol (symbol + index))])
                      (ExDispatch ExRoot (AtLabel "pad"))
                )
                [1 .. 12]
              _ <-
                declared
                  (ExFormation [BiTau (AtLabel "jew") head'])
                  base{_facts = Just facts, _saveEval = \record -> modifyIORef' told (record :)}
                  answer
              (\records -> length [term | EvRecalled _ term _ <- records]) <$> readIORef told
        mapM recalls [3, 17 .. 700] `shouldReturn` replicate 50 3
      it "answers the voids of the first head a chain of remembered copies was applied to" $ do
        let head' = ExFormation [BiVoid (AtLabel "ka"), BiVoid (AtLabel "mu"), BiLambda (Function "L_ozu")]
            half =
              ExFormation
                [ BiTau (AtLabel "ka") (ExFormation [BiLambda (FnSymbol 4)])
                , BiVoid (AtLabel "mu")
                , BiLambda (Function "L_ozu")
                ]
            full =
              ExFormation
                [ BiTau (AtLabel "ka") (ExFormation [BiLambda (FnSymbol 4)])
                , BiTau (AtLabel "mu") (ExFormation [BiLambda (FnSymbol 9)])
                , BiLambda (Function "L_ozu")
                ]
        facts <- factual True
        base <- defaultReduceContext ExRoot
        mapM_
          (uncurry (noted base{_facts = Just facts}))
          [ (head', ExDispatch ExRoot (AtLabel "ozu"))
          , (half, ExApplication head' (ArTau (AtLabel "ka") (ExFormation [BiLambda (FnSymbol 4)])))
          , (full, ExApplication half (ArTau (AtLabel "mu") (ExFormation [BiLambda (FnSymbol 9)])))
          ]
        voided base{_facts = Just facts} full `shouldReturn` Just [AtLabel "ka", AtLabel "mu"]
    copiedVoids = do
      it
        "answers the voids of the head a copy was applied to, though a newer fact says where it was taken from"
        $ do
          let head' = ExFormation [BiVoid (AtLabel "ry"), BiLambda (Function "L_qim")]
              copy =
                ExFormation
                  [BiTau (AtLabel "ry") (ExFormation [BiLambda (FnSymbol 6)]), BiLambda (Function "L_qim")]
              holder = ExFormation [BiTau (AtLabel "zob") copy]
          facts <- factual True
          base <- defaultReduceContext ExRoot
          mapM_
            (uncurry (noted base{_facts = Just facts}))
            [ (head', ExDispatch ExRoot (AtLabel "qim"))
            , (copy, ExApplication head' (ArTau (AtLabel "ry") (ExFormation [BiLambda (FnSymbol 6)])))
            , (copy, ExDispatch holder (AtLabel "zob"))
            ]
          voided base{_facts = Just facts} copy `shouldReturn` Just [AtLabel "ry"]
      it "answers no voids for a formation taken from a void of the copy it was handed to" $ do
        let head' = ExFormation [BiVoid (AtLabel "wex"), BiTau AtPhi (ExDispatch ExXi (AtLabel "wex"))]
            handed =
              ExFormation
                [BiTau (AtLabel "ju") (ExFormation [BiLambda (FnSymbol 11)]), BiLambda (Function "L_dap")]
            copy = ExFormation [BiTau (AtLabel "wex") handed, BiTau AtPhi (ExDispatch ExXi (AtLabel "wex"))]
        facts <- factual True
        base <- defaultReduceContext ExRoot
        mapM_
          (uncurry (noted base{_facts = Just facts}))
          [ (head', ExDispatch ExRoot (AtLabel "nuv"))
          , (copy, ExApplication head' (ArTau (AtLabel "wex") handed))
          , (handed, ExDispatch copy (AtLabel "wex"))
          ]
        voided base{_facts = Just facts} handed `shouldReturn` Nothing
      it "answers no voids for a formation taken from a copy no fact leads to the world from" $ do
        let atom =
              ExFormation
                [BiTau (AtLabel "ko") (ExFormation [BiLambda (FnSymbol 17)]), BiLambda (Function "L_vub")]
            copy = ExFormation [BiTau (AtLabel "ted") atom, BiTau AtPhi (ExDispatch ExXi (AtLabel "ted"))]
            answer = ExFormation [BiTau (AtLabel "rig🌵") copy, BiLambda (Function "L_hox")]
            kindling =
              ExFormation
                [BiTau (AtLabel "pa") (ExFormation [BiLambda (FnSymbol 3)]), BiLambda (Function "L_hox")]
        facts <- factual True
        base <- defaultReduceContext ExRoot
        mapM_
          (uncurry (noted base{_facts = Just facts}))
          [ (answer, kindling)
          , (copy, ExDispatch answer (AtLabel "rig🌵"))
          , (atom, ExDispatch copy (AtLabel "ted"))
          ]
        voided base{_facts = Just facts} atom `shouldReturn` Nothing
      it "answers the voids of a formation taken from an attribute its holder declares no void" $ do
        let taken =
              ExFormation
                [ BiVoid (AtLabel "gi")
                , BiTau (AtLabel "ho") (ExFormation [BiLambda (FnSymbol 13)])
                , BiLambda (Function "L_fy")
                ]
            holder = ExFormation [BiTau (AtLabel "pum") taken, BiTau AtPhi (ExDispatch ExXi (AtLabel "pum"))]
        facts <- factual True
        base <- defaultReduceContext ExRoot
        mapM_
          (uncurry (noted base{_facts = Just facts}))
          [(holder, ExDispatch ExRoot (AtLabel "sal")), (taken, ExDispatch holder (AtLabel "pum"))]
        voided base{_facts = Just facts} taken `shouldReturn` Just [AtLabel "gi"]
      it "answers no voids for a formation the fact table does not hold" $ do
        facts <- factual True
        base <- defaultReduceContext ExRoot
        voided
          base{_facts = Just facts}
          (ExFormation [BiTau (AtLabel "pe") (ExFormation []), BiLambda (Function "L_uv")])
          `shouldReturn` Nothing
    unmappedObjects =
      it "places nothing the fact table does not map" $ do
        let body =
              ExApplication
                (ExDispatch ExRoot (AtLabel "zuq"))
                (ArTau (AtLabel "wo") (ExFormation [BiLambda (FnSymbol 7)]))
        facts <- factual True
        base <- defaultReduceContext ExRoot
        fmap fst
          <$> declared
            (ExFormation [BiTau (AtLabel "kel") (ExFormation [BiTau AtPhi body])])
            base{_facts = Just facts}
            (ExFormation [BiTau AtPhi body])
          `shouldReturn` Nothing
