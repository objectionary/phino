{-# LANGUAGE OverloadedRecordDot #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module Engine (Engine (..), attached, builder, building, cheat, current, dispatch, fresh, ready, stepOf, yaml) where

import AST
import Builder (nameIn)
import Contextualize (contextualize)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe)
import Data.Set (Set)
import Deps (BuildTermFunc, Judgment (Morphing))
import Functions (buildTerm, contextualizing)
import Inference (Conclusion (..), Inference, Premises (..), Way (..), dataizationOf, morphingOf)
import Matcher (sites)
import Replacer (replaceEverywhere)
import Rewriter (cheated, cheating, every, interpreted)
import Rule (RuleContext (RuleContext), Step (Step), normal, normalHeld)
import Tau (freshTau, seedTaus)
import qualified Yaml as Y

data Engine = Engine
  { _normalization :: [Step]
  , _matching :: Maybe Expression -> Expression -> Set Int
  , _rules :: Map String Step
  , _normal :: Expression -> Bool
  , _contextualize :: Expression -> Expression -> IO Expression
  , _morphing :: [(String, Inference Expression)]
  , _dataization :: [Inference Bytes]
  , _sources :: [String]
  , _cheats :: Bool
  }

yaml :: Engine
yaml = Engine steps (every steps) Map.empty normal contextualize [(rule.name, morphingOf rule) | rule <- Y.morphingRules] (map dataizationOf Y.dataizationRules) current False
  where
    steps :: [Step]
    steps = map interpreted Y.normalizationRules

cheat :: Engine -> Engine
cheat engine = engine{_normalization = map cheating engine._normalization, _rules = Map.map cheating engine._rules, _cheats = True}

stepOf :: Engine -> Y.Rule -> Step
stepOf engine rule = fromMaybe (interpreted rule) (Map.lookup (show rule) engine._rules)

current :: [String]
current =
  map show Y.normalizationRules
    ++ map show Y.contextualizationRules
    ++ map show Y.morphingRules
    ++ map show Y.dataizationRules

fresh :: Engine -> Bool
fresh engine = engine._sources == current

builder :: Engine -> Expression -> IO BuildTermFunc
builder engine expr = seedTaus expr >> pure (building engine)

building :: Engine -> BuildTermFunc
building engine "contextualize" = contextualizing engine._contextualize
building _ func = buildTerm freshTau func

dispatch :: Engine -> Step
dispatch engine = Step "dot" applied
  where
    applied ctx@(RuleContext _ universe _ shortcut) term = do
      pairs <- catMaybes <$> mapM taking (dispatches term)
      pure $ case pairs of
        [] -> Nothing
        _ -> Just (replaceEverywhere (term, map fst pairs, map (const . snd) pairs), pairs)
      where
        taking site = do
          found <- rule ctx site (fromMaybe ExRoot universe)
          case found of
            Nothing -> pure Nothing
            Just (Contextualizes body _ _) | not (normalHeld (ready engine) body) -> pure Nothing
            Just (Contextualizes body target next) -> do
              conclusion <- engine._contextualize body target >>= next
              case conclusion of
                Concludes (Onward (Normalized (Morphing, "dot")) (ExApplication placed (ArTau AtRho parent)) _) ->
                  pure (Just (site, attached (shortcut || engine._cheats) universe placed parent))
                _ -> fail "The dot rule did not hand a parent to its contextualized body"
            _ -> fail "The dot rule did not contextualize its body"
    rule = fromMaybe (error "The engine has no dot rule") (lookup "dot" engine._morphing)

attached :: Bool -> Maybe Expression -> Expression -> Expression -> Expression
attached shortcut universe body parent = cheated shortcut (ExApplication body (ArTau AtRho (nameIn universe parent)))

ready :: Engine -> Expression -> Bool
ready engine term = engine._normal term && null (dispatches term)

dispatches :: Expression -> [Expression]
dispatches = map fst . sites True bound
  where
    bound (ExDispatch (ExFormation bds) attr) = [() | BiTau key _ <- bds, key == attr]
    bound _ = []
