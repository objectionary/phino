{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module CLIHelpersSpec (spec) where

import AST
  ( Attribute (AtLabel)
  , Binding (BiLambda, BiTau)
  , Expression (ExDispatch, ExFormation, ExRoot)
  , Function (FnSymbol)
  , countNodes
  )
import CLI.Helpers
  ( aimed
  , bounded
  , embarked
  , getRules
  , loaded
  , parseInput
  , printExpression
  , readInput
  , withEvalFunc
  )
import CLI.Types (IOFormat (LATEX, PHI, XMIR), PrintContext (PrintCtx))
import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, bracket, evaluate, throwIO, try)
import Control.Monad (forM_)
import Data.ByteString qualified as BS
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (intercalate, isInfixOf)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (getZonedTime)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Deps
  ( Evaluation (EvFed, EvHeader, EvRun, EvTimeout)
  , Header (Header)
  , Judgment (Morphing)
  , World (World)
  )
import Fixtures (defaultReduceContext, overdue, readProtocol)
import Lining (LineFormat (MULTILINE))
import Matcher (Order (Unordered))
import Morph (ReduceContext (..), emptyState, supervised)
import Parser (Form (MONOFORM, POLYFORM))
import Sugar (SugarType (SWEET))
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, removeDirectoryRecursive)
import System.FilePath ((</>))
import System.Mem (getAllocationCounter)
import System.Timeout (timeout)
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn, shouldSatisfy, shouldThrow)
import Text.Printf (printf)
import XMIR (defaultXmirContext)
#ifndef mingw32_HOST_OS
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import System.IO (hClose, stdin)
import System.Posix.IO (createPipe, fdToHandle)
#endif

isLeft :: Either e a -> Bool
isLeft (Left _) = True
isLeft (Right _) = False

withScratchDir :: (FilePath -> IO a) -> IO a
withScratchDir =
  bracket
    ( do
        tmp <- getTemporaryDirectory
        stamp <- getPOSIXTime
        let dir = tmp </> ("phino-cli-helpers-spec-" ++ show (floor (stamp * 1000000) :: Integer))
        createDirectoryIfMissing True dir
        pure dir
    )
    removeDirectoryRecursive

{-# ANN testPrintContext ("HLint: ignore Eta reduce" :: String) #-}
testPrintContext :: IOFormat -> PrintContext
testPrintContext format =
  PrintCtx
    SWEET
    False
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
    format

phi :: Int -> String
phi size =
  "⟦ big ↦ ⟦ "
    ++ intercalate ", " [printf "q%d ↦ ⟦ c ↦ Φ.o.k%d ⟧" idx idx | idx <- [1 .. size]]
    ++ " ⟧ ⟧"

xmir :: Int -> String
xmir size =
  "<object><o name=\"big\">"
    ++ concat [printf "<o name=\"q%d\"><o name=\"c\" base=\"Φ.o.k%d\"/></o>" idx idx | idx <- [1 .. size]]
    ++ "</o></object>"

naming :: String -> SomeException -> Bool
naming text = isInfixOf text . show

silence :: Spec
#ifndef mingw32_HOST_OS
silence =
  it "stops waiting for a silent stdin at the limit" $ do
    deadline <- overdue 73
    timeout 10000000 (silent (bounded (Just deadline) Nothing (readInput Nothing))) `shouldThrow` naming "--max-seconds=73"
  where
    silent :: IO a -> IO a
    silent action =
      bracket (createPipe >>= \(source, sink) -> (,) <$> fdToHandle source <*> fdToHandle sink) (\(source, sink) -> hClose sink >> hClose source) $ \(source, _) ->
        bracket (hDuplicate stdin) (\original -> hDuplicateTo original stdin >> hClose original) $ \_ ->
          hDuplicateTo source stdin >> action
#else
silence = pure ()
#endif

spec :: Spec
spec = do
  commandInput
  executionContext
  inputSelection

commandInput :: Spec
commandInput = do
  describe "parseInput" $ do
    it "fails when asked to parse LaTeX as an input format" $ do
      result <- try (parseInput "whatever" LATEX POLYFORM) :: IO (Either SomeException Expression)
      result `shouldSatisfy` isLeft
    it "fails on a 𝜑-expression mixing ASCII and Unicode symbols under monoform" $ do
      result <- try (parseInput "⟦ x -> ? ]]" PHI MONOFORM) :: IO (Either SomeException Expression)
      result `shouldSatisfy` isLeft
    it "parses a 𝜑-expression mixing ASCII and Unicode symbols without monoform" $
      parseInput "⟦ x -> Q ]]" PHI POLYFORM `shouldReturn` ExFormation [BiTau (AtLabel "x") ExRoot]

  describe "printExpression" $
    forM_
      [
        ( "fails when asked to print with --output=xmir (only --output=phi/latex are supported here)"
        , XMIR
        , isLeft
        )
      , ("succeeds when --output=phi is used", PHI, not . isLeft)
      ]
      ( \(desc, format, predicate) -> it desc $ do
          result <- try (printExpression (testPrintContext format) ExRoot) :: IO (Either SomeException String)
          result `shouldSatisfy` predicate
      )

  describe "getRules" $
    it "deduplicates the same --rule file listed twice" $ do
      rules <-
        getRules
          Unordered
          False
          False
          ["test-resources/cli/rules/simple.yaml", "test-resources/cli/rules/simple.yaml"]
      length rules `shouldBe` 1

  describe "withEvalFunc" $
    forM_
      [
        ( "leaves the text whole when a record is cut in the middle"
        , \path -> withEvalFunc Nothing (Just path) False False
        , "𝕄(Φ):\n  timeout 29\n"
        )
      ,
        ( "leaves the terse text whole when a record is cut in the middle"
        , \path -> withEvalFunc Nothing (Just path) False True
        , ""
        )
      ,
        ( "leaves the markup whole when a record is cut in the middle"
        , \path -> withEvalFunc (Just path) Nothing False False
        , "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<morph at=\"Φ\">\n  <timeout limit=\"29\" by=\"morph\" at=\"Φ\"/>\n</morph>\n"
        )
      ]
      ( \(desc, recording', expected) -> it desc $ withScratchDir $ \dir -> do
          let path = dir </> "cut.txt"
              wide :: Int -> Int -> Expression
              wide 0 leaf = ExFormation [BiLambda (FnSymbol leaf)]
              wide depth leaf =
                ExFormation
                  [ BiTau (AtLabel "зу") (wide (depth - 1) (2 * leaf))
                  , BiTau (AtLabel "ко") (wide (depth - 1) (2 * leaf + 1))
                  ]
          deadline <- overdue 29
          ctx <- defaultReduceContext ExRoot
          _ <-
            try
              ( recording'
                  path
                  (testPrintContext PHI)
                  ( \record ->
                      supervised
                        ctx{_saveEval = record, _deadline = Just deadline}
                        (record (EvRun Morphing "Φ") >> record (EvFed 1 77 (wide 16 1)))
                  )
              ) ::
              IO (Either SomeException ())
          (take 500 <$> readProtocol path) `shouldReturn` expected
      )

executionContext :: Spec
executionContext = do
  describe "bounded" $ do
    it "names the limit of time that has passed" $ do
      deadline <- overdue 61
      timeout 10000000 (bounded (Just deadline) Nothing (threadDelay 20000000))
        `shouldThrow` naming "--max-seconds=61"
    it "names the limit of memory the work has outgrown" $
      timeout 10000000 (bounded Nothing (Just 97) (threadDelay 20000000))
        `shouldThrow` naming "--max-memory=97"
    it "hands over what the work came to" $ do
      deadline <- overdue 67
      bounded (Just deadline) (Just 89) (pure "ґава") `shouldReturn` ("ґава" :: String)

  describe "loaded" $
    forM_ [("a 𝜑-program", PHI, phi), ("an XMIR document", XMIR, xmir)] $ \(kind, format, program) ->
      it ("leaves nothing of " ++ kind ++ " to work out later") $ withScratchDir $ \dir -> do
        BS.writeFile (dir </> "small") (TE.encodeUtf8 (T.pack (program 3000)))
        (_, expr, _) <- loaded (Just (dir </> "small")) format POLYFORM
        before <- getAllocationCounter
        _ <- evaluate (countNodes expr)
        after <- getAllocationCounter
        (before - after) `shouldSatisfy` (< 100000)

  describe "embarked" $ do
    let term = ExFormation [BiTau (AtLabel "зу") (ExFormation [BiLambda (FnSymbol 83)])]
        launched :: Bool -> (ReduceContext -> ReduceContext) -> IO (Either SomeException (Maybe Expression))
        launched partial adjusted = do
          deadline <- overdue 37
          ctx <- defaultReduceContext (ExDispatch ExRoot (AtLabel "зу"))
          try
            ( timeout
                10000000
                ( (\(answer, _, _) -> answer)
                    <$> embarked
                      (adjusted ctx{_partial = partial, _deadline = Just deadline})
                      term
                      id
                      (threadDelay 20000000)
                      (pure (ExRoot, [], emptyState))
                )
            )
    it "leaves the site in place with --partial when a limit cuts the preamble" $
      launched True id >>= either throwIO (`shouldBe` Just (ExFormation [BiLambda (FnSymbol 83)]))
    it "fails without --partial when a limit cuts the preamble" $
      launched False id >>= (`shouldSatisfy` either (isInfixOf "--max-seconds=37" . show) (const False))
    it "records the limit that cut the preamble once" $ do
      records <- newIORef (0 :: Int)
      _ <- launched True (\ctx -> ctx{_saveEval = const (modifyIORef' records (+ 1))})
      readIORef records `shouldReturn` 1

inputSelection :: Spec
inputSelection = do
  describe "aimed" $ do
    forM_ [("a quick", 0), ("a slow", 20000000)] $ \(pace, delay) -> it ("records once the limit that cut the term of --inside, given " ++ pace ++ " header") $ do
      told <- newIORef []
      target <- parseInput "Φ.z🌵" PHI MONOFORM
      now <- getZonedTime
      deadline <- overdue 53
      ctx <- defaultReduceContext ExRoot
      let record :: Evaluation -> IO ()
          record EvHeader{} = threadDelay delay
          record report = modifyIORef' told (report :)
      (announcement, universe, aiming) <-
        aimed
          (testPrintContext PHI)
          Morphing
          (Header "7" Nothing now [] (World Nothing 1 2 3 4) Nothing)
          (Just "⟦ s🌵 ↦ ⟦ ⟧ ⟧.s🌵")
          (ExFormation [BiTau (AtLabel "z🌵") target])
          ctx{_deadline = Just deadline, _partial = True, _saveEval = record}
      _ <- timeout 10000000 (embarked aiming universe id announcement (pure (ExRoot, [], emptyState)))
      records <- readIORef told
      length [() | EvTimeout{} <- records] `shouldBe` 1

    it "stops the reading of a large term of --inside at the limit" $ do
      now <- getZonedTime
      deadline <- overdue 59
      ctx <- defaultReduceContext ExRoot
      timeout
        60000000
        ( aimed
            (testPrintContext PHI)
            Morphing
            (Header "7" Nothing now [] (World Nothing 1 2 3 4) Nothing)
            (Just (phi 30000))
            (ExFormation [])
            ctx{_deadline = Just deadline, _partial = True}
        )
        `shouldThrow` naming "--max-seconds=59"

  describe "readInput" $ do
    silence
    it "strips a leading UTF-8 byte order mark from a file" $ withScratchDir $ \dir -> do
      let path = dir </> "bom.phi"
      BS.writeFile path (TE.encodeUtf8 (T.pack "\xFEFF{⟦ a ↦ ⟦⟧ ⟧}"))
      readInput (Just path) `shouldReturn` "{⟦ a ↦ ⟦⟧ ⟧}"

    it "leaves a file without a byte order mark untouched" $ withScratchDir $ \dir -> do
      let path = dir </> "no-bom.phi"
      BS.writeFile path (TE.encodeUtf8 (T.pack "{⟦ a ↦ ⟦⟧ ⟧}"))
      readInput (Just path) `shouldReturn` "{⟦ a ↦ ⟦⟧ ⟧}"
