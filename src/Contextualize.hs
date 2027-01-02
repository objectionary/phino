{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module Contextualize (concluded, contextualize, premise, tabled, ContextualizeException (..), Known, Recursion, Rules) where

import AST
import Builder (buildExpression)
import Control.Exception (Exception, throwIO)
import Control.Monad (foldM)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT)
import Control.Monad.Trans.State.Strict (State, evalState, gets, modify')
import Data.Bifunctor (first)
import qualified Data.IntMap.Strict as IntMap
import Data.List (intercalate)
import qualified Data.Text as T
import Matcher (MetaValue (..), Subst, combine, matchExpression', substSingle)
import Printer (printExpression)
import Text.Printf (printf)
import qualified Yaml as Y

data ContextualizeException = Uncontextualizable Expression String
  deriving (Exception)

instance Show ContextualizeException where
  show (Uncontextualizable term reason) = printf "Contextualization has no single conclusion, since %s: %s" reason (printExpression term)

type Known =
  State (IntMap.IntMap [((Expression, Expression), Either ContextualizeException Expression)])

type Recursion = Expression -> Expression -> Known (Either ContextualizeException Expression)

type Rules =
  Recursion ->
  Expression ->
  Expression ->
  [(String, Known (Either ContextualizeException Expression))]

concluded ::
  Expression ->
  [(String, Either ContextualizeException Expression)] ->
  Either ContextualizeException Expression
concluded _ [(_, answer)] = answer
concluded term@(ExMeta meta) []
  | isName meta = Right term
concluded term [] = Left (Uncontextualizable term "no contextualization rule matches the term")
concluded term several =
  Left
    ( Uncontextualizable
        term
        (printf "the contextualization rules %s all match the term" (intercalate ", " (map fst several)))
    )

tabled :: Rules -> Expression -> Expression -> Either ContextualizeException Expression
tabled rules expr context = evalState (contextualized expr context) IntMap.empty
  where
    contextualized :: Recursion
    contextualized term around =
      gets (lookup (term, around) . IntMap.findWithDefault [] (hashExpression term))
        >>= maybe (concluding term around) pure
    concluding :: Recursion
    concluding term around = do
      answer <-
        concluded term
          <$> traverse (\(name, conclusion) -> (,) name <$> conclusion) (rules contextualized term around)
      modify' (IntMap.insertWith (++) (hashExpression term) [((term, around), answer)])
      pure answer

premise :: Recursion -> Expression -> Expression -> ExceptT ContextualizeException Known Expression
premise recursion term around = ExceptT (recursion term around)

contextualize :: Expression -> Expression -> IO Expression
contextualize expr context = either throwIO pure (tabled interpreted expr context)
  where
    interpreted :: Rules
    interpreted recursion term around =
      [ ( rule.name
        , runExceptT
            (foldM (premised recursion term rule) subst rule.premises >>= except . built term rule rule.cresult)
        )
      | (rule, subst) <- matching term around
      ]
    matching :: Expression -> Expression -> [(Y.ContextualizeRule, Subst)]
    matching term around =
      [ (rule, subst)
      | rule <- Y.contextualizationRules
      , matched <- matchExpression' rule.match term
      , surrounding <- matchExpression' rule.cmatch around
      , Just subst <- [combine matched surrounding]
      ]
    premised ::
      Recursion ->
      Expression ->
      Y.ContextualizeRule ->
      Subst ->
      Y.Premise ->
      ExceptT ContextualizeException Known Subst
    premised recursion term rule subst (Y.Premise result (Y.OpContextualize inner outer)) = do
      part <- except (built term rule inner subst)
      surrounding <- except (built term rule outer subst)
      answer <- premise recursion part surrounding
      except $
        maybe
          ( Left
              ( Uncontextualizable
                  term
                  ( printf
                      "the premise '%s' of the contextualization rule '%s' clashes with a binding"
                      (T.unpack result)
                      rule.name
                  )
              )
          )
          Right
          (combine (substSingle result (MvExpression answer)) subst)
    premised _ term rule _ other =
      except $
        Left
          ( Uncontextualizable
              term
              ( printf
                  "the premise '%s' of the contextualization rule '%s' is not a contextualization"
                  (T.unpack other.result)
                  rule.name
              )
          )
    built ::
      Expression -> Y.ContextualizeRule -> Expression -> Subst -> Either ContextualizeException Expression
    built term rule template subst =
      first
        (Uncontextualizable term . printf "the contextualization rule '%s' cannot be built, %s" rule.name)
        (buildExpression template subst)
