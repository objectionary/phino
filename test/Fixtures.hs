{-# LANGUAGE OverloadedStrings #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module Fixtures
  ( buildTerm
  , building
  , defaultReduceContext
  , documentContext
  , explainPack
  , fixtureLambdas
  , frugal
  , lambdasFile
  , linked
  , loopingLambdas
  , overdue
  , primitives
  , readProtocol
  , readUtf8
  , recorded
  , recorded'
  , recordedWhole
  , recordedTerse
  , recordedXml
  , recordedXmlWith
  , recording
  , withLambdas
  , withLambdasOf
  , withTemp
  , yielded
  )
where

import AST (Expression (ExRoot))
import CLI.Helpers (withEvalFunc)
import CLI.Types (IOFormat (PHI), PrintContext (PrintCtx, _sugar))
import Compiled (compiled)
import Control.Exception (bracket, bracket_, evaluate)
import Data.Aeson (FromJSON (parseJSON), withObject, (.:))
import Data.ByteString qualified as BS
import Data.Char (toLower)
import Data.IORef (newIORef)
import Data.Int (Int64)
import Data.List (isPrefixOf, stripPrefix)
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Data.Yaml qualified as Yaml
import Dataize (reduction)
import Deps (BuildTermFunc, Duration (..), Judgment (..), SaveEvalFunc, dontSaveEval, dontSaveStep)
import Engine (Engine (_contextualize), builder, yaml)
import Evaluate (evaluation)
import Functions (basic, contextualizing)
import GHC.Clock (getMonotonicTime)
import Lambdas (Lambdas, emptyLambdas, readLambdas)
import Lining (LineFormat (MULTILINE))
import Morph (Deadline (..), ReduceContext (..), Steps (..), Yield (..))
import Sides (sides)
import Sugar (SugarType (SWEET))
import System.Directory (getTemporaryDirectory, removePathForcibly)
import System.FilePath (takeExtension)
import System.IO
  ( Handle
  , IOMode (ReadMode)
  , hClose
  , hGetContents
  , hSetEncoding
  , openBinaryTempFile
  , utf8
  , withFile
  )
import System.Mem (disableAllocationLimit, enableAllocationLimit, setAllocationCounter)
import Watch (watch)
import World (barren)
import XMIR (defaultXmirContext)

buildTerm :: BuildTermFunc
buildTerm = basic

building :: Engine -> BuildTermFunc
building engine "contextualize" = contextualizing (_contextualize engine)
building _ func = buildTerm func

defaultReduceContext :: Expression -> IO ReduceContext
defaultReduceContext = documentContext ExRoot

documentContext :: Expression -> Expression -> IO ReduceContext
documentContext expr loc = do
  build <- builder linked expr
  minted <- newIORef 0
  named <- sides
  sentry <- watch
  pure
    ( ReduceContext
        loc
        loc
        Nothing
        barren
        25
        25
        Nothing
        Nothing
        (Steps 250 0)
        Nothing
        minted
        named
        Nothing
        sentry
        Nothing
        1
        Nothing
        False
        True
        False
        False
        0
        Morphing
        []
        []
        []
        Nothing
        emptyLambdas
        []
        False
        Nothing
        build
        reduction
        evaluation
        dontSaveStep
        dontSaveEval
        linked
    )

linked :: Engine
linked = fromMaybe yaml compiled

withLambdas :: Lambdas -> ReduceContext -> ReduceContext
withLambdas lambdas ctx = ctx{_symbolic = lambdas}

lambdasFile :: FilePath
lambdasFile = "test-resources/atoms.yaml"

fixtureLambdas :: IO Lambdas
fixtureLambdas = readLambdas lambdasFile

loopingLambdas :: (FilePath -> IO a) -> IO a
loopingLambdas = withLambdasOf "- λ: L_loop\n  𝑛: ⟦ λ ⤍ L_loop ⟧\n"

frugal :: Int64 -> IO a -> IO a
frugal megabytes =
  bracket_
    (setAllocationCounter (megabytes * 1048576) >> enableAllocationLimit)
    disableAllocationLimit

yielded :: Yield -> Expression
yielded (Finished term) = term
yielded (Unfinished term) = term

overdue :: Int -> IO Deadline
overdue cap = Deadline (Duration (show cap) (fromIntegral cap)) . subtract 1 <$> getMonotonicTime

withLambdasOf :: T.Text -> (FilePath -> IO a) -> IO a
withLambdasOf lambdas = withTemp "phino-symbolic-.yaml" (encodeUtf8 lambdas)

primitives :: String -> String
primitives src =
  unlines
    [ "[["
    , "  bytes -> [["
    , "    @ -> ?,"
    , "    not -> [[ ^ -> ?, L> L_bytes_not ]],"
    , "    eq -> [[ ^ -> ?, b -> ?, L> L_bytes_eq ]]"
    , "  ]],"
    , "  bool -> [["
    , "    @ -> ?,"
    , "    if -> [[ ^ -> ?, then -> ?, else -> ?, L> L_fork ]]"
    , "  ]],"
    , "  number -> [["
    , "    @ -> ?,"
    , "    as-bytes -> $.@,"
    , "    plus -> [[ ^ -> ?, x -> ?, L> L_number_plus ]],"
    , "    times -> [[ ^ -> ?, x -> ?, L> L_number_times ]],"
    , "    div -> [[ ^ -> ?, x -> ?, L> L_number_div ]],"
    , "    gt -> [[ ^ -> ?, x -> ?, L> L_number_gt ]],"
    , "    eq -> [[ ^ -> ?, x -> ?, @ -> $.^.as-bytes.eq( b -> x.as-bytes ) ]],"
    , "    nope -> [[ ^ -> ?, L> L_number_nope ]]"
    , "  ]],"
    , "  @ -> " ++ src
    , "]]"
    ]

recorded :: (SaveEvalFunc -> IO a) -> IO (a, String)
recorded = recorded' False

recorded' :: Bool -> (SaveEvalFunc -> IO a) -> IO (a, String)
recorded' hidden action =
  withTemp "phino-protocol-.txt" BS.empty $ \path -> do
    answer <- withEvalFunc Nothing (Just path) False False (printing hidden) action
    written <- withoutTotals <$> readUtf8 path
    pure (answer, written)

recordedTerse :: (SaveEvalFunc -> IO a) -> IO (a, String)
recordedTerse action =
  withTemp "phino-protocol-.txt" BS.empty $ \path -> do
    answer <- withEvalFunc Nothing (Just path) False True (printing False) action
    written <- readUtf8 path
    pure (answer, written)

recordedXml :: (SaveEvalFunc -> IO a) -> IO (a, String)
recordedXml = recordedXmlWith SWEET

recordedXmlWith :: SugarType -> (SaveEvalFunc -> IO a) -> IO (a, String)
recordedXmlWith sugar action =
  withTemp "phino-protocol-.xml" BS.empty $ \path -> do
    answer <- withEvalFunc (Just path) Nothing False False ((printing False){_sugar = sugar}) action
    written <- readProtocol path
    pure (answer, written)

recordedWhole :: (SaveEvalFunc -> IO a) -> IO (a, String)
recordedWhole action =
  withTemp "phino-protocol-.xml" BS.empty $ \path -> do
    answer <- withEvalFunc (Just path) Nothing False False (printing False) action
    written <- readUtf8 path
    pure (answer, written)

printing :: Bool -> PrintContext
printing hidden =
  PrintCtx
    SWEET
    hidden
    Nothing
    False
    MULTILINE
    2
    defaultXmirContext
    False
    False
    False
    False
    False
    1
    1
    ExRoot
    Nothing
    Nothing
    Nothing
    PHI

newtype ExplainPack = ExplainPack String

instance FromJSON ExplainPack where
  parseJSON = withObject "ExplainPack" (\pack -> ExplainPack <$> pack .: "latex")

explainPack :: FilePath -> IO String
explainPack path = do
  ExplainPack latex <- Yaml.decodeFileThrow path
  pure latex

readUtf8 :: FilePath -> IO String
readUtf8 path =
  withFile path ReadMode $ \stream -> do
    hSetEncoding stream utf8
    content <- hGetContents stream
    _ <- evaluate (length content)
    pure content

recording :: FilePath -> String
recording path
  | map toLower (takeExtension path) == ".xml" = "--protocol=" ++ path
  | otherwise = "--minutes=" ++ path

readProtocol :: FilePath -> IO String
readProtocol path = sansTotals <$> readUtf8 path
  where
    sansTotals :: String -> String
    sansTotals text
      | "<?xml" `isPrefixOf` text = withoutWrapper text
      | otherwise = withoutTotals (withoutHeader text)

withoutHeader :: String -> String
withoutHeader text = case span ("# " `isPrefixOf`) (lines text) of
  (_ : _, "" : rest) -> unlines rest
  _ -> text

withoutTotals :: String -> String
withoutTotals text
  | [msec, firings, fps] <- drop (length ls - 3) ls
  , "msec " `isPrefixOf` msec
  , "firings " `isPrefixOf` firings
  , "fps " `isPrefixOf` fps =
      unlines (take (length ls - 3) ls)
  | otherwise = text
  where
    ls = lines text

withoutWrapper :: String -> String
withoutWrapper text = case lines text of
  (decl : "<protocol>" : rest)
    | Just kept <- withoutRunTotals (dropWhile told rest) -> unlines (decl : map dedented kept)
  _ -> text
  where
    told :: String -> Bool
    told line =
      any (`isPrefixOf` line) ["  <written ", "  <command>", "  <world ", "  <symbolic ", "  <locator>"]
    withoutRunTotals :: [String] -> Maybe [String]
    withoutRunTotals rest = case reverse (takeWhile (/= "  <statistics>") rest) of
      (fps : firings : msec : kept)
        | "<fps>" `isPrefixOf` dropWhile (== ' ') fps
        , "<firings>" `isPrefixOf` dropWhile (== ' ') firings
        , "<msec>" `isPrefixOf` dropWhile (== ' ') msec ->
            Just (reverse kept)
      _ -> Nothing
    dedented :: String -> String
    dedented line = fromMaybe line (stripPrefix "  " line)

withTemp :: String -> BS.ByteString -> (FilePath -> IO a) -> IO a
withTemp template content action = do
  dir <- getTemporaryDirectory
  bracket (openBinaryTempFile dir template) discarded $ \(path, handle) -> do
    BS.hPut handle content
    hClose handle
    action path
  where
    discarded :: (FilePath, Handle) -> IO ()
    discarded (path, handle) = hClose handle >> removePathForcibly path
