{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module Terse
  ( Origin (..)
  , Dialect (..)
  , Terse
  , emptyTerse
  , draftTerse
  , endTerse
  , plainly
  ) where

import AST
import Bytes (btsSize)
import Control.Applicative ((<|>))
import Control.Exception (evaluate)
import Control.Monad (when)
import Data.Bifunctor (second)
import Data.Foldable (foldlM)
import Data.IORef (IORef, readIORef, writeIORef)
import qualified Data.IntMap.Strict as IntMap
import Data.List (intercalate, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Text as T
import qualified Data.Text.IO as T
import Deps
  ( DraftEvalFunc
  , Evaluation (..)
  , Named
  , dispatched
  , namedInsert
  , namedLookup
  , standing
  , substituted
  , tier
  )
import System.IO (Handle, hPutStr)
import Text.Printf (printf)

data Origin term
  = Drawn T.Text [term]
  | Chosen term term term
  | Cut term
  | Postponed term
  | Same term
  deriving (Eq, Show, Functor, Foldable, Traversable)

data Dialect = Dialect
  { _prologue :: String
  , _separator :: String
  , _epilogue :: String
  , _headed :: T.Text -> [Expression] -> IO String
  , _lined :: Expression -> Origin Expression -> IO String
  }

data Terse = Terse
  { _begun :: Bool
  , _numbers :: IntMap.IntMap Int
  , _origins :: IntMap.IntMap (Origin Expression)
  , _sharing :: Named Expression
  , _firing :: [(Int, T.Text)]
  , _drafted :: [String]
  }

emptyTerse :: Terse
emptyTerse = Terse False IntMap.empty IntMap.empty Map.empty [] []

draftTerse :: Handle -> IORef Terse -> Dialect -> DraftEvalFunc
draftTerse handle cursor dialect report = do
  terse <- written report . outer =<< readIORef cursor
  text <- evaluate (T.pack (concat (reverse terse._drafted)))
  pure (writeIORef cursor terse{_drafted = []} >> T.hPutStr handle text)
  where
    outer :: Terse -> Terse
    outer terse = terse{_firing = dropWhile ((>= tier report) . fst) terse._firing}
    written :: Evaluation -> Terse -> IO Terse
    written (EvHeader _ _ target) terse = maybe (pure terse) (declared terse) (invoked target)
    written (EvFiring depth key _ _) terse = pure terse{_firing = (depth, key) : terse._firing}
    written (EvShared _ name term) terse = pure terse{_sharing = namedInsert name term terse._sharing}
    written (EvMinted _ symbol operands) terse =
      introduced
        terse
        (symbol, Drawn (maybe "" snd (listToMaybe terse._firing)) (map (either standing datum) operands))
    written (EvSymbolized _ symbol bytes) terse = introduced terse (symbol, Same (datum bytes))
    written (EvJoined _ _ weight symbol (left, right) bottom _) terse = introduced terse (symbol, Chosen (either standing datum weight) (side left) (side right))
      where
        side :: Int -> Expression
        side idx
          | Just idx == bottom = ExTermination
          | otherwise = standing idx
    written (EvLooped _ _ _ _ (Just (symbol, call))) terse = introduced terse (symbol, Cut call)
    written (EvDeferred _ symbol _ copy call _) terse = introduced terse (symbol, Postponed (fromMaybe copy call))
    written (EvFed _ symbol term) terse = introduced terse (symbol, Same term)
    written (EvOpaqued _ symbol term) terse = introduced terse (symbol, Same term)
    written (EvRenamed _ _ _ _ pairs) terse =
      foldlM
        introduced
        terse
        [ (new, substituted (`namedLookup` renaming) <$> origin)
        | (old, new) <- sortOn fst pairs
        , new > old
        , Just origin <- [IntMap.lookup old terse._origins]
        ]
      where
        renaming :: Named Expression
        renaming = foldr (\(old, new) -> namedInsert (standing old) (standing new)) Map.empty pairs
    written _ terse = pure terse
    declared :: Terse -> (T.Text, [Expression]) -> IO Terse
    declared terse (name, operands) = do
      line <- dialect._headed name (map (substituted (`namedLookup` numerals numbers mentioned)) operands)
      appended terse{_numbers = numbers} line
      where
        mentioned :: [Int]
        mentioned = concatMap symbols operands
        numbers :: IntMap.IntMap Int
        numbers = numbered terse._numbers mentioned
    appended :: Terse -> String -> IO Terse
    appended terse line =
      pure
        terse
          { _begun = True
          , _drafted = line : (if terse._begun then dialect._separator else dialect._prologue) : terse._drafted
          }
    numbered :: IntMap.IntMap Int -> [Int] -> IntMap.IntMap Int
    numbered = foldl (\known idx -> IntMap.insertWith (\_ old -> old) idx (IntMap.size known + 1) known)
    numeral :: IntMap.IntMap Int -> Int -> Expression
    numeral numbers idx = ExMeta (T.pack (printf "s%d" (IntMap.findWithDefault idx idx numbers)))
    numerals :: IntMap.IntMap Int -> [Int] -> Named Expression
    numerals numbers = foldr (\idx -> namedInsert (standing idx) (numeral numbers idx)) Map.empty
    introduced :: Terse -> (Int, Origin Expression) -> IO Terse
    introduced terse (symbol, origin)
      | IntMap.member symbol terse._origins = pure terse
      | otherwise = do
          line <-
            dialect._lined
              (numeral numbers symbol)
              (substituted (`namedLookup` numerals numbers mentioned) <$> settled)
          appended terse{_numbers = numbers, _origins = IntMap.insert symbol origin terse._origins} line
      where
        settled :: Origin Expression
        settled = distilled terse._sharing <$> origin
        mentioned :: [Int]
        mentioned = concatMap symbols settled
        numbers :: IntMap.IntMap Int
        numbers = numbered terse._numbers (mentioned ++ [symbol])

endTerse :: Handle -> IORef Terse -> Dialect -> IO ()
endTerse handle cursor dialect = do
  terse <- readIORef cursor
  when terse._begun (hPutStr handle dialect._epilogue)

plainly :: (Expression -> IO String) -> Dialect
plainly printed =
  Dialect
    ""
    "\n"
    "\n"
    (\name operands -> printf "%s(%s):" (T.unpack name) . intercalate ", " <$> traverse printed operands)
    (\symbol origin -> printf "%s ≔ %s" <$> printed symbol <*> (told <$> traverse printed origin))
  where
    told :: Origin String -> String
    told (Drawn key []) = T.unpack key
    told (Drawn key operands) = printf "%s(%s)" (T.unpack key) (intercalate ", " operands)
    told (Chosen on left right) = printf "%s ? %s : %s" on left right
    told (Cut call) = "looped " ++ call
    told (Postponed call) = "deferred " ++ call
    told (Same term) = term

invoked :: Expression -> Maybe (T.Text, [Expression])
invoked (DataObject _ _) = Nothing
invoked (ExFormation bds) | [BiTau AtPhi body] <- filter (/= BiVoid AtRho) bds = invoked body
invoked term = applied (distilled Map.empty (snd (dispatched term))) []
  where
    applied :: Expression -> [Expression] -> Maybe (T.Text, [Expression])
    applied (ExApplication target (ArTau AtRho _)) operands = applied target operands
    applied (ExApplication target (ArTau _ operand)) operands = applied target (operand : operands)
    applied _ [] = Nothing
    applied target operands = (,operands) . T.intercalate "." <$> path target
    path :: Expression -> Maybe [T.Text]
    path (ExDispatch ExRoot attr) = Just [T.pack (show attr)]
    path (ExDispatch target attr) = (++ [T.pack (show attr)]) <$> path target
    path _ = Nothing

datum :: Bytes -> Expression
datum bytes
  | btsSize bytes == 8 = DataNumber bytes
  | otherwise = ExBytes bytes

distilled :: Named Expression -> Expression -> Expression
distilled names = whole
  where
    known :: Named Expression
    known = Map.map (map (second whole)) names
    whole :: Expression -> Expression
    whole term = case term of
      DataObject _ _ -> term
      ExApplication target (ArTau attr arg) -> ExApplication (whole target) (ArTau attr (inner arg))
      ExDispatch target attr -> ExDispatch (inner target) attr
      _ -> inner term
    inner :: Expression -> Expression
    inner = substituted (\term -> namedLookup term known <|> essence term)
    essence :: Expression -> Maybe Expression
    essence term@(ExFormation [BiLambda (FnSymbol _)]) = Just term
    essence term@(ExFormation [BiDelta _]) = Just term
    essence term@(DataObject _ _) = Just term
    essence (ExFormation bds)
      | all attached bds = listToMaybe [body | BiTau AtPhi body <- bds] >>= valued
    essence (ExApplication target (ArTau AtPhi body)) = case essence body of
      Just (ExFormation [BiDelta bytes]) | target == BaseObject "bytes" -> Just (ExFormation [BiDelta bytes])
      Just term@(ExFormation [BiLambda _]) -> Just term
      _ -> Nothing
    essence _ = Nothing
    valued :: Expression -> Maybe Expression
    valued (ExApplication (BaseObject "bytes") (ArTau AtPhi (ExFormation [BiDelta bytes])))
      | btsSize bytes == 8 = Just (DataNumber bytes)
    valued body = essence body
    attached :: Binding -> Bool
    attached (BiTau _ _) = True
    attached (BiVoid AtRho) = True
    attached _ = False
