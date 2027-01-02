{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -Wno-unused-do-bind #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module CLISpec (spec) where

import CLI (prepareIO, runCLI)
import CLI.Types (CmdException (..), IOFormat (..))
import Control.Concurrent (threadDelay)
import Control.Exception
import Control.Monad (forM_, unless)
import Data.Aeson (FromJSON (parseJSON), withObject, (.:))
import Data.Char (isDigit)
import Data.Int (Int64)
import Data.List (intercalate, isInfixOf, isPrefixOf, nub, sort, stripPrefix)
import Data.String (fromString)
import Data.Text qualified as T
import Data.Time.Clock (addUTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Version (showVersion)
import Data.Yaml qualified as Yaml
import Files (allPathsIn)
import Fixtures
  ( explainPack
  , lambdasFile
  , loopingLambdas
  , readProtocol
  , readUtf8
  , recording
  , withLambdasOf
  )
import GHC.IO.Encoding (TextEncoding (textEncodingName), getFileSystemEncoding)
import GHC.IO.Handle
import Paths_phino (version)
import System.Directory
  ( createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , getTemporaryDirectory
  , listDirectory
  , makeAbsolute
  , removeDirectoryRecursive
  , removeFile
  , removePathForcibly
  , setModificationTime
  , withCurrentDirectory
  )
import System.Exit (ExitCode (ExitFailure))
import System.FilePath (takeFileName, (</>))
import System.IO
import System.Mem (getAllocationCounter)
import System.Timeout (timeout)
import Test.Hspec
import Text.Printf (printf)
import Text.XML qualified as X

data ForkPack = ForkPack [String] String T.Text [String]

instance FromJSON ForkPack where
  parseJSON = withObject "fork fixture" $ \pack ->
    ForkPack
      <$> pack .: fromString "options"
      <*> pack .: fromString "input"
      <*> pack .: fromString "symbolic"
      <*> pack .: fromString "protocol"

withStdin :: String -> IO a -> IO a
withStdin input action =
  bracket (openTempFile "." "stdinXXXXXX.tmp") cleanup $ \(filePath, h) -> do
    hSetEncoding h utf8
    hPutStr h input
    hFlush h
    hClose h
    withFile filePath ReadMode $ \hIn -> do
      hSetEncoding hIn utf8
      bracket (hDuplicate stdin) restoreStdin $ \_ -> do
        hDuplicateTo hIn stdin
        hSetEncoding stdin utf8
        action
  where
    restoreStdin orig = hDuplicateTo orig stdin >> hClose orig
    cleanup (fp, _) = removeFile fp

withStdout :: IO a -> IO (String, a)
withStdout action =
  bracket
    (openTempFile "." "stdoutXXXXXX.tmp")
    cleanup
    ( \(path, hTmp) -> do
        hSetEncoding hTmp utf8
        oldOut <- hDuplicate stdout
        oldErr <- hDuplicate stderr
        hDuplicateTo hTmp stdout
        hDuplicateTo hTmp stderr

        result <-
          action `finally` do
            hFlush stdout
            hFlush stderr
            hDuplicateTo oldOut stdout >> hClose oldOut
            hDuplicateTo oldErr stderr >> hClose oldErr
            hClose hTmp

        captured <- readFile path
        _ <- evaluate (length captured)
        return (captured, result)
    )
  where
    cleanup (fp, _) = removeFile fp

withTempFile :: String -> ((FilePath, Handle) -> IO a) -> IO a
withTempFile pattern =
  bracket
    (openTempFile "." pattern)
    (\(path, _) -> removeFile path)

withTempFileContent :: String -> String -> (FilePath -> IO a) -> IO a
withTempFileContent pattern content action =
  withTempFile pattern $ \(path, h) -> do
    hPutStr h content
    hClose h
    action path

withTempDirectory :: String -> (FilePath -> IO a) -> IO a
withTempDirectory prefix action = do
  tmp <- getTemporaryDirectory
  stamp <- getPOSIXTime
  let dir = tmp </> (prefix ++ "-" ++ show (round (stamp * 1000000) :: Integer))
  bracket (pure dir) removedEventually action
  where
    removedEventually :: FilePath -> IO ()
    removedEventually = retrying (10 :: Int)
      where
        retrying 0 dir = removePathForcibly dir
        retrying left dir =
          removePathForcibly dir `catch` \(_ :: IOException) -> threadDelay 200000 >> retrying (left - 1) dir

testCLI' :: [String] -> [String] -> Either ExitCode () -> Expectation
testCLI' args outputs exit = do
  (out, result) <- withStdout (try (runCLI args) :: IO (Either ExitCode ()))
  if null outputs
    then
      unless (null out) $
        expectationFailure ("Expected that output is empty, but got:\n" ++ out)
    else
      forM_
        outputs
        ( \output ->
            unless (output `isInfixOf` out) $
              expectationFailure
                ("Expected that output contains:\n" ++ output ++ "\nbut got:\n" ++ out)
        )
  result `shouldBe` exit

testCLISucceeded :: [String] -> [String] -> Expectation
testCLISucceeded args outputs = testCLI' args outputs (Right ())

symbolic :: String
symbolic = "--symbolic=" ++ lambdasFile

testCLIFailed :: [String] -> [String] -> Expectation
testCLIFailed args outputs = testCLI' args outputs (Left (ExitFailure 1))

resource :: String -> String
resource file = "test-resources/cli/expressions/" <> file

rule :: String -> String
rule file = "--rule=test-resources/cli/rules/" <> file

spec :: Spec
spec = do
  describe "regex execution limits" $ do
    forM_
      [ ("matches", ["  matches: ['^(a|b)*$', '!e1']"])
      , ("or", ["  or:", "    - matches: ['^(a|b)*$', '!e1']", "    - eq: [1, 1]"])
      ]
      ( \(desc, condition) ->
          it ("fails normally when a " ++ desc ++ " condition exceeds the recursion limit") $
            withTempFileContent
              "regex-limit.yaml"
              ( unlines
                  ( [ "name: mt"
                    , "pattern: '[[ x -> !e1 ]]'"
                    , "result: '[[ y -> !e1 ]]'"
                    , "when:"
                    ]
                      ++ condition
                  )
              )
              ( \path ->
                  withStdin ("[[ x -> \"" ++ replicate 9000 'a' ++ "\" ]]") $
                    testCLIFailed ["rewrite", "--sweet", "--rule=" ++ path] ["Regex execution failed:"]
              )
      )

    forM_ ["(a|b)*", "(ab)+"] $ \pattern ->
      forM_ ["", "g"] $ \flag ->
        it
          ( "fails normally when sed exceeds the recursion limit with "
              ++ pattern
              ++ " and flag '"
              ++ flag
              ++ "'"
          )
          $ withTempFileContent
            "regex-limit.yaml"
            ( unlines
                [ "name: sed-limit"
                , "pattern: '[[ x -> !e1 ]]'"
                , "result: '[[ y -> !e2 ]]'"
                , "where:"
                , "  - meta: '!e2'"
                , "    function: sed"
                , "    args: ['!e1', '\"s/" ++ pattern ++ "/X/" ++ flag ++ "\"']"
                ]
            )
            ( \path ->
                withStdin ("[[ x -> \"" ++ concat (replicate 10000 "ab") ++ "\" ]]") $
                  testCLIFailed ["rewrite", "--sweet", "--rule=" ++ path] ["Regex execution failed:"]
            )

  it "prints version" $
    testCLISucceeded ["--version"] [showVersion version]

  it "prints help" $
    testCLISucceeded
      ["--help"]
      ["Phino - CLI Manipulator of 𝜑-Calculus Expressions", "Usage:"]

  describe "--pin" $
    forM_
      [
        ( "succeeds when --pin matches actual version"
        , ["--pin=" ++ showVersion version, "rewrite", "--sweet"]
        , testCLISucceeded
        , ["⟦⟧"]
        )
      ,
        ( "fails when --pin doesn't match actual version"
        , ["--pin=9.9.9.9", "rewrite"]
        , testCLIFailed
        , ["Version mismatch: --pin requires '9.9.9.9', but this is phino " ++ showVersion version]
        )
      ,
        ( "fails when --pin is empty"
        , ["--pin=", "rewrite"]
        , testCLIFailed
        , ["Version mismatch: --pin requires ''"]
        )
      ]
      (\(desc, args, test, expected) -> it desc (withStdin "[[ ]]" (test args expected)))

  describe "--pin-file" $
    forM_
      [
        ( "succeeds when --pin-file holds actual version among spaces"
        , Just ("  \n" ++ showVersion version ++ " \t\n\n")
        , testCLISucceeded
        , ["⟦⟧"]
        )
      ,
        ( "fails when --pin-file holds another version"
        , Just "7.3.0.41\n"
        , testCLIFailed
        , ["Version mismatch: --pin requires '7.3.0.41', but this is phino " ++ showVersion version]
        )
      ,
        ( "fails when --pin-file is empty"
        , Just " \n"
        , testCLIFailed
        , ["Version mismatch: --pin requires ''"]
        )
      ,
        ( "fails when --pin-file is absent"
        , Nothing
        , testCLIFailed
        , ["does not exist"]
        )
      ]
      ( \(desc, content, test, expected) ->
          it desc $
            withTempDirectory "phino-pin-file" $ \dir -> do
              createDirectoryIfMissing True dir
              let file = dir </> "vérsion.txt"
              forM_ content (writeFile file)
              withStdin "[[ ]]" (test ["--pin-file=" ++ file, "rewrite", "--sweet"] expected)
      )

  describe "pin failure logging follows the current command" $ do
    it "reports a pin mismatch after a silent command" $ do
      _ <- withStdout (withStdin "[[ ]]" (runCLI ["rewrite", "--log-level=NONE"]))
      testCLIFailed ["--pin=9.9.9.9", "rewrite"] ["Version mismatch"]
    it "reports a missing pin-file after a silent command" $
      withTempDirectory "phino-pin-file" $ \dir -> do
        _ <- withStdout (withStdin "[[ ]]" (runCLI ["rewrite", "--log-level=NONE"]))
        testCLIFailed ["--pin-file=" ++ dir </> "absent.txt", "rewrite"] ["does not exist"]
    it "hides a pin mismatch at --log-level=NONE after a default command" $ do
      _ <- withStdout (withStdin "[[ ]]" (runCLI ["rewrite"]))
      testCLIFailed ["--pin=9.9.9.9", "rewrite", "--log-level=NONE"] []
    it "hides a pin mismatch at --log-lines=0 after a default command" $ do
      _ <- withStdout (withStdin "[[ ]]" (runCLI ["rewrite"]))
      testCLIFailed ["--pin=9.9.9.9", "rewrite", "--log-lines=0"] []
    it "reports a pin mismatch for ebnf after a silent command" $ do
      _ <- withStdout (withStdin "[[ ]]" (runCLI ["rewrite", "--log-level=NONE"]))
      testCLIFailed ["--pin=9.9.9.9", "ebnf"] ["Version mismatch"]
    it "hides a pin mismatch for ebnf at --log-level=NONE after a default command" $ do
      _ <- withStdout (withStdin "[[ ]]" (runCLI ["rewrite"]))
      testCLIFailed ["--pin=9.9.9.9", "ebnf", "--log-level=NONE"] []

  it "fails when both --pin and --pin-file are given" $
    withTempFileContent "pin-versionXXXXXX.txt" (showVersion version ++ "\n") $ \file ->
      withStdin "[[ ]]" $
        testCLIFailed
          ["--pin=" ++ showVersion version, "--pin-file=" ++ file, "rewrite"]
          ["[ERROR]: Invalid option `--pin-file=" ++ file ++ "'"]

  describe "--cheat" $ do
    it "drops a ρ applied to a term that already ends with one" $
      withStdin "[[ a -> Q(^ -> [[ ]]), b -> [[ ]] ]].a" $
        testCLISucceeded
          ["morph", "--partial", "--max-steps=5", "--flat", "--sweet", "--cheat"]
          ["Φ( ρ ↦ ⟦⟧ )"]
    it "keeps every ρ the rules prescribe without it" $
      withStdin "[[ a -> Q.x(^ -> [[ ]]), b -> [[ ]] ]].a" $
        testCLISucceeded
          ["morph", "--partial", "--max-steps=5", "--flat", "--sweet"]
          ["Φ.x( ρ ↦ ⟦⟧, ρ ↦ ⟦ b ↦ ⟦⟧, a ↦ Φ.x( ρ ↦ ⟦⟧ ) ⟧ )"]
    it "fires a call read directly and through a sibling once"
      $ withTempFileContent
        "cheat-atomsXXXXXX.yaml"
        "---\n- λ: L_fork\n  site: $.site🌵\n  dataize:\n    𝛿1: $.on🌵\n  morph:\n    𝑛1: $.left🌵\n    𝑛2: $.right🌵\n  evaluate:\n    𝑛3: 𝑛1\n    𝑛4: 𝑛2\n  symbolize:\n    𝑛5: 𝑛3\n    𝑛6: 𝑛4\n  defer:\n    𝑛7: 𝑛5\n    𝑛8: 𝑛6\n  join:\n    'on': 𝛿1\n    left: 𝑛7\n    right: 𝑛8\n    otherwise: L_fork\n- λ: L_plus\n  dataize:\n    𝛿1: $.ρ\n    𝛿2: $.x\n  𝑛: Φ.num( φ ↦ ⟦ λ ⤍ 𝜎 ⟧ )\n- λ: L_at\n  dataize:\n    𝛿1: $.i\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n- λ: L_two\n  dataize:\n    𝛿1: $.a\n    𝛿2: $.b\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n- λ: L_one\n  dataize:\n    𝛿1: $.a\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
      $ \atoms ->
        withStdin
          "⟦ if(on🌵, left🌵, right🌵, site🌵) ↦ ⟦ λ ⤍ L_fork ⟧, num(φ) ↦ ⟦ plus(ρ, x) ↦ L_plus:λ ⟧, at(i) ↦ ⟦ λ ⤍ L_at ⟧, one(a) ↦ ⟦ λ ⤍ L_one ⟧, two(a, b) ↦ ⟦ λ ⤍ L_two ⟧, r ↦ ⟦ skip(ρ, i) ↦ ⟦ φ ↦ Φ.if( on🌵 ↦ Φ.at( i ↦ i ), left🌵 ↦ ρ.skip( i ↦ i.plus( x ↦ Φ.num( φ ↦ 01-:Δ ) ) ), right🌵 ↦ i, site🌵 ↦ 01-:Δ ) ⟧, p(ρ, j) ↦ ⟦ h ↦ ρ.skip( i ↦ j ), q ↦ Φ.one( a ↦ h ), φ ↦ Φ.two( a ↦ h, b ↦ q ) ⟧ ⟧, e ↦ Φ.r.p( j ↦ Φ.num( φ ↦ 𝜎1:λ ) ) ⟧"
          $ testCLISucceeded
            [ "dataize"
            , "--cheat"
            , "--acyclic"
            , "--max-loops=2"
            , "--max-firings=18"
            , "--locator=Q.e"
            , "--symbolic=" ++ atoms
            ]
            ["40-45-00-00-00-00-00-00"]
    it "keeps the terms of nested forks small while dataizing"
      $ withTempFileContent
        "cheat-atomsXXXXXX.yaml"
        "- λ: L_eq\n  𝑛: '⟦ if ↦ ⟦ λ ⤍ L_fork, left ↦ ∅, right ↦ ∅, on🌵 ↦ ⟦ λ ⤍ 𝜎 ⟧, left🌵 ↦ ξ.left, right🌵 ↦ ξ.right ⟧ ⟧'\n- λ: L_fork\n  morph:\n    𝑛1: $.left🌵\n    𝑛2: $.right🌵\n  evaluate:\n    𝑛3: 𝑛1\n    𝑛4: 𝑛2\n  join:\n    'on': $.on🌵\n    left: 𝑛3\n    right: 𝑛4\n    otherwise: L_fork\n"
      $ \atoms ->
        withStdin
          "[[ eq -> L_eq:λ, false -> [[ if(left, right) -> right:φ ]], entry -> [[ φ -> s.if(left -> s, right -> s), s -> Q.outer ]], outer -> [[ φ -> h.if(left -> Q.good, right -> h), h -> Q.inner ]], good -> [[ φ -> Q.eq, text -> [[ D> 00- ]] ]], inner -> Q.eq.if(left -> Q.false, right -> Q.eq.if(left -> Q.false, right -> Q.good)), e1 -> Q.entry.text ]]"
          $ testCLISucceeded
            [ "dataize"
            , "--cheat"
            , "--acyclic"
            , "--max-loops=2"
            , "--max-nodes=5000"
            , "--locator=Q.e1"
            , "--symbolic=" ++ atoms
            ]
            ["00-"]
    forM_
      [
        ( "applies no call of a long chain given to an argument nobody reads"
        , "right"
        , "01-"
        , "<applications>3</applications>"
        )
      ,
        ( "applies every call of a long chain given to an argument somebody reads"
        , "left"
        , "02-"
        , "<applications>83</applications>"
        )
      ]
      $ \(name, taken, bytes, applied) -> it name $
        withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
          hClose stream
          withStdin
            ( "⟦ pick(left, right) ↦ ⟦ φ ↦ "
                ++ taken
                ++ " ⟧, top(z) ↦ ⟦ φ ↦ Φ.pick( left ↦ a40, right ↦ 01-:Δ ), pair(ρ, x, y) ↦ ⟦ φ ↦ x ⟧, a0 ↦ z, "
                ++ intercalate
                  ", "
                  ["a" ++ show idx ++ " ↦ pair( x ↦ a" ++ show (pred idx) ++ ", y ↦ z )" | idx <- [1 .. 40 :: Int]]
                ++ " ⟧, e ↦ Φ.top( z ↦ 02-:Δ ) ⟧"
            )
            $ testCLISucceeded
              ["dataize", "--cheat", "--acyclic", "--locator=Q.e", "--max-cycles=200", "--protocol=" ++ path]
              [bytes]
          readUtf8 path >>= (`shouldContain` applied)
    it "lets the terms of nested forks grow while dataizing without it"
      $ withTempFileContent
        "cheat-atomsXXXXXX.yaml"
        "- λ: L_eq\n  𝑛: '⟦ if ↦ ⟦ λ ⤍ L_fork, left ↦ ∅, right ↦ ∅, on🌵 ↦ ⟦ λ ⤍ 𝜎 ⟧, left🌵 ↦ ξ.left, right🌵 ↦ ξ.right ⟧ ⟧'\n- λ: L_fork\n  morph:\n    𝑛1: $.left🌵\n    𝑛2: $.right🌵\n  evaluate:\n    𝑛3: 𝑛1\n    𝑛4: 𝑛2\n  join:\n    'on': $.on🌵\n    left: 𝑛3\n    right: 𝑛4\n    otherwise: L_fork\n"
      $ \atoms ->
        withStdin
          "[[ eq -> L_eq:λ, false -> [[ if(left, right) -> right:φ ]], entry -> [[ φ -> s.if(left -> s, right -> s), s -> Q.outer ]], outer -> [[ φ -> h.if(left -> Q.good, right -> h), h -> Q.inner ]], good -> [[ φ -> Q.eq, text -> [[ D> 00- ]] ]], inner -> Q.eq.if(left -> Q.false, right -> Q.eq.if(left -> Q.false, right -> Q.good)), e1 -> Q.entry.text ]]"
          $ testCLIFailed
            [ "dataize"
            , "--acyclic"
            , "--max-loops=2"
            , "--max-nodes=5000"
            , "--locator=Q.e1"
            , "--symbolic=" ++ atoms
            ]
            ["--max-nodes=5000"]

  describe "--hide-rho" $
    forM_
      [
        ( "drops every rho binding from the default salty output"
        , "[[ foo -> [[ x -> [[ ]], ^ -> $.y ]], y -> [[ ]] ]]"
        , ["rewrite", "--flat", "--hide-rho"]
        , ["⟦ foo ↦ ⟦ x ↦ ⟦⟧ ⟧, y ↦ ⟦⟧ ⟧"]
        )
      ,
        ( "also drops the rho that --sweet leaves behind"
        , "[[ foo -> [[ x -> [[ ]], ^ -> $.y ]], y -> [[ ]] ]]"
        , ["rewrite", "--flat", "--sweet", "--hide-rho"]
        , ["⟦ foo ↦ ⟦⟧:x, y ↦ ⟦⟧ ⟧"]
        )
      ,
        ( "keeps sweet numeric literals intact"
        , "[[ a -> 42 ]]"
        , ["rewrite", "--flat", "--sweet", "--hide-rho"]
        , ["42.0:a"]
        )
      ,
        ( "keeps the one-binding sugar after inline voids"
        , "[[ x(y) -> [[ a -> 42, ^ -> ? ]] ]]"
        , ["rewrite", "--flat", "--sweet", "--hide-rho"]
        , ["⟦ x(y) ↦ 42.0:a ⟧"]
        )
      ,
        ( "prints a lone void as the term without the rho would be printed"
        , "⟦ a ↦ ⟦ x ↦ ⟦ ρ ↦ ξ, y ↦ ∅ ⟧ ⟧ ⟧"
        , ["rewrite", "--sweet", "--hide-rho"]
        , ["⟦ x(y) ↦ ⟦⟧ ⟧:a"]
        )
      ,
        ( "indents the body as the term without the rho would be indented"
        , "⟦ a ↦ ⟦ x ↦ ⟦ ρ ↦ ∅, b ↦ ⟦ c ↦ ∅, ρ ↦ ∅ ⟧ ⟧ ⟧ ⟧"
        , ["rewrite", "--sweet", "--hide-rho", "--margin=3"]
        , ["⟦\n  b(c) ↦ ⟦⟧\n⟧:x:a"]
        )
      ,
        ( "prints the other arguments once the rho is gone"
        , "⟦ a ↦ ξ.b(ρ ↦ ξ, k ↦ ξ.c, m ↦ ξ.d) ⟧"
        , ["rewrite", "--flat", "--sweet", "--hide-rho"]
        , ["b( k ↦ c, m ↦ d ):a"]
        )
      ,
        ( "drops the rho from the LaTeX output too"
        , "[[ n -> [[ ^ -> ?, k -> $ ]] ]]"
        , ["rewrite", "--flat", "--hide-rho", "--output=latex"]
        , ["[[ |n| -> [[ |k| -> \\phiTerminal{\\xi} ]] ]]"]
        )
      ,
        ( "drops the rho argument of a number literal from the LaTeX output"
        , "42(ρ ↦ ξ)"
        , ["rewrite", "--flat", "--hide-rho", "--output=latex"]
        , ["Q . |number| ( @ -> Q . |bytes| ( @ -> [[ D> |40-45-00-00-00-00-00-00| ]] ) ){.}"]
        )
      ,
        ( "drops only the rho argument of a string literal from the LaTeX output"
        , "\"s\"(ρ ↦ ⊥, b ↦ Φ)"
        , ["rewrite", "--flat", "--hide-rho", "--output=latex"]
        , ["Q . |string| ( @ -> Q . |bytes| ( @ -> [[ D> |73-| ]] ) ) ( |b| -> Q ){.}"]
        )
      ,
        ( "drops the rho argument of a non-finite literal from the LaTeX output"
        , "Φ.nan(ρ ↦ ξ)"
        , ["rewrite", "--flat", "--hide-rho", "--output=latex"]
        , ["Q . |number| ( @ -> Q . |bytes| ( @ -> [[ D> |7F-F8-00-00-00-00-00-00| ]] ) ){.}"]
        )
      ]
      (\(desc, input, args, expected) -> it desc (withStdin input (testCLISucceeded args expected)))

  it "keeps a data literal sugared when it is applied to more arguments" $
    withStdin "⟦ i ↦ 42(z ↦ ξ.f), s ↦ \"Hello\"(z ↦ ξ.f) ⟧" $
      testCLISucceeded ["rewrite", "--sweet", "--flat"] ["⟦ i ↦ 42.0( z ↦ f ), s ↦ \"Hello\"( z ↦ f ) ⟧"]

  it "prints the one-binding sugar after inline voids with --sweet" $
    withStdin "[[ x(y) -> [[ a -> 42 ]] ]]" $
      testCLISucceeded ["rewrite", "--sweet"] ["⟦ x(y) ↦ 42.0:a ⟧"]

  it "prints debug info with --log-level=DEBUG" $
    withStdin "[[]]" $
      testCLISucceeded ["rewrite", "--log-level=DEBUG"] ["[DEBUG]:"]

  describe "--log-level accepts every named level" $
    forM_
      ["INFO", "info", "ERROR", "ERR", "error", "NONE", "none"]
      ( \flagValue ->
          it ("--log-level=" ++ flagValue) $
            withStdin "[[]]" $
              testCLISucceeded ["rewrite", "--log-level=" ++ flagValue] ["⟧"]
      )

  describe "--log-level prints nothing below its level" $
    forM_
      [("NONE", ["[DEBUG]", "[INFO]"]), ("ERROR", ["[DEBUG]", "[INFO]"]), ("INFO", ["[DEBUG]"])]
      ( \(level, hidden) ->
          it ("--log-level=" ++ level) $
            withStdin "[[]]" $ do
              (out, _) <-
                withStdout (try (runCLI ["rewrite", "--log-level=" ++ level]) :: IO (Either ExitCode ()))
              forM_ hidden (out `shouldNotContain`)
      )

  it "fails on an unrecognized --log-level value" $
    withStdin "[[]]" $
      testCLIFailed ["rewrite", "--log-level=verbose"] ["unknown log-level: verbose"]

  describe "rewriting" $ do
    let xmir =
          unlines
            [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
            , "<object>"
            , "  <o name=\"bar\">"
            , "    <o base=\"∅\" name=\"x\"/>"
            , "  </o>"
            , "</object>"
            ]
    describe "fails" $ do
      forM_
        [
          ( "with --input=latex"
          , ""
          , ["rewrite", "--input=latex"]
          , ["The value 'latex' can't be used for '--input' option"]
          )
        , ("with negative --log-lines", "", ["rewrite", "--log-lines=-2"], ["--log-lines must be >= -1"])
        , ("with negative --max-depth", "", ["rewrite", "--max-depth=-1"], ["--max-depth must be positive"])
        , ("with zero --max-cycles", "", ["rewrite", "--max-cycles=0"], ["--max-cycles must be positive"])
        ,
          ( "with zero --meet-length"
          , ""
          , ["rewrite", "--output=latex", "--meet-length=0"]
          , ["--meet-length must be positive"]
          )
        ,
          ( "with a --max-cycles value above maxBound Int"
          , ""
          , ["rewrite", "--max-cycles=18446744073709551617"]
          , ["value must be between", "9223372036854775807"]
          )
        ,
          ( "with --normalize and --must=1"
          , "⊥.y.x"
          , ["rewrite", "--max-cycles=2", "--max-depth=1", "--normalize", "--must=1"]
          , ["it's expected rewriting cycles to be in range [1], but rewriting has already reached 2"]
          )
        ,
          ( "when --in-place is used without input file"
          , "[[ ]]"
          , ["rewrite", "--in-place"]
          , ["--in-place requires an input file"]
          )
        ]
        (\(desc, input, args, expected) -> it desc (withStdin input (testCLIFailed args expected)))

      it "when --in-place is used with --target" $
        withTempFile "inplaceXXXXXX.phi" $ \(path, h) -> do
          hPutStr h "[[ ]]"
          hClose h
          testCLIFailed
            ["rewrite", "--in-place", "--target=output.phi", path]
            ["--in-place and --target cannot be used together"]

      it "fails when --in-place is used with a non-phi output format" $
        withTempFile "inplaceXXXXXX.phi" $ \(path, h) -> do
          hPutStr h "[[ ]]"
          hClose h
          testCLIFailed
            ["rewrite", "--in-place", "--output=latex", path]
            ["The option --in-place requires the output format to match the input format"]

      it "requires an XMIR input to be written back as XMIR" $
        withTempFileContent "inplaceXXXXXX.xmir" xmir $ \path ->
          testCLIFailed
            ["rewrite", "--input=xmir", "--in-place", path]
            ["The option --in-place requires the output format to match the input format"]

      it "does not leak a HasCallStack backtrace into errors" $ do
        (out, _) <- withStdout (try (runCLI ["rewrite", "--in-place"]) :: IO (Either ExitCode ()))
        out `shouldNotContain` "HasCallStack backtrace"
        out `shouldNotContain` "ExitFailure 1"
        out `shouldContain` "[ERROR]:"

      it "prints optparse errors once, without a backtrace" $ do
        (out, _) <- withStdout (try (runCLI ["rewrite", "--badopt"]) :: IO (Either ExitCode ()))
        out `shouldNotContain` "HasCallStack backtrace"
        out `shouldNotContain` "ExitFailure 1"
        out `shouldContain` "[ERROR]:"

      forM_
        [
          ( "when --update is used without --target"
          , "[[ ]]"
          , ["rewrite", "--update"]
          , ["--update requires --target"]
          )
        ,
          ( "when --update is used without an input file"
          , "[[ ]]"
          , ["rewrite", "--update", "--target=output.phi"]
          , ["--update requires an input file"]
          )
        ,
          ( "when --sequence is used with --in-place"
          , "[[ ]]"
          , ["rewrite", "--sequence", "--in-place", "input.phi"]
          , ["--in-place and --sequence cannot be used together"]
          )
        ,
          ( "when --focus is used with --in-place"
          , "[[ ]]"
          , ["rewrite", "--focus=Q.y", "--in-place", "input.phi"]
          , ["--in-place and --focus cannot be used together"]
          )
        ,
          ( "when --show is used with --in-place"
          , "[[ ]]"
          , ["rewrite", "--show=Q.y", "--in-place", "input.phi"]
          , ["--in-place and --show cannot be used together"]
          )
        ,
          ( "when --update is used with --in-place"
          , "[[ ]]"
          , ["rewrite", "--update", "--in-place", "input.phi"]
          , ["--update and --in-place cannot be used together"]
          )
        ,
          ( "when --hide is used with --in-place"
          , "[[ ]]"
          , ["rewrite", "--hide=Q.y", "--in-place", "input.phi"]
          , ["--in-place and --hide cannot be used together"]
          )
        ,
          ( "when --hide-rho is used with --in-place"
          , "[[ ]]"
          , ["rewrite", "--hide-rho", "--in-place", "input.phi"]
          , ["--in-place and --hide-rho cannot be used together"]
          )
        ,
          ( "when --headers is used without --sequence"
          , "[[ ]]"
          , ["rewrite", "--headers"]
          , ["The option --headers requires --sequence, since only the intermediate steps get headers"]
          )
        ,
          ( "with --depth-sensitive"
          , "[[ x -> \"x\"]]"
          , ["rewrite", "--depth-sensitive", "--max-depth=1", "--max-cycles=1", rule "infinite.yaml"]
          ,
            [ "[ERROR]: With option --depth-sensitive it's expected rewriting iterations amount does not reach the limit: --max-depth=1"
            ]
          )
        ,
          ( "with looping rules"
          , "[[ x -> \"0\" ]]"
          , ["rewrite", rule "first.yaml", rule "second.yaml", "--max-depth=1", "--max-cycles=3"]
          , ["it seems rewriting is looping"]
          )
        ]
        (\(desc, input, args, expected) -> it desc (withStdin input (testCLIFailed args expected)))

      it "with wrong attribute and valid error message" $
        testCLIFailed
          ["rewrite", resource "with-$this-attribute.phi"]
          [ "[ERROR]: Couldn't parse given phi expression, cause:"
          , "unexpected"
          ]

      forM_
        [
          ( "with --output != latex and --nonumber"
          , ["rewrite", "--nonumber", "--output=xmir"]
          , ["The --nonumber option can stay together with --output=latex only"]
          )
        ,
          ( "with --omit-listing and --output != xmir"
          , ["rewrite", "--omit-listing", "--output=phi"]
          , ["The --omit-listing option can be used only with --output=xmir"]
          )
        ,
          ( "with --omit-comments and --output != xmir"
          , ["rewrite", "--omit-comments", "--output=phi"]
          , ["The --omit-comments option can be used only with --output=xmir"]
          )
        ,
          ( "with --expression and --output != latex"
          , ["rewrite", "--expression=foo", "--output=phi"]
          , ["--expression option can stay together with --output=latex only"]
          )
        ,
          ( "with --label and --output != latex"
          , ["rewrite", "--label=foo", "--output=phi"]
          , ["--label option can stay together with --output=latex only"]
          )
        ,
          ( "with a '%' in --meet-prefix and --output=latex"
          , ["rewrite", "--meet-prefix=a%b", "--output=latex"]
          ,
            [ "The --meet-prefix option must contain only letters, numbers, colons, periods, underscores, and hyphens"
            ]
          )
        ,
          ( "with a '}' in --meet-prefix and --output=latex"
          , ["rewrite", "--meet-prefix=a}b", "--output=latex"]
          ,
            [ "The --meet-prefix option must contain only letters, numbers, colons, periods, underscores, and hyphens"
            ]
          )
        ,
          ( "with an unsafe --label and --output=latex"
          , ["rewrite", "--label=eq:bad%tag", "--output=latex"]
          , ["The --label option must contain only letters, numbers, colons, underscores, and hyphens"]
          )
        ,
          ( "with a period in --label and --output=latex"
          , ["rewrite", "--label=a.b", "--output=latex"]
          , ["The --label option must contain only letters, numbers, colons, underscores, and hyphens"]
          )
        ,
          ( "with --compress and --output != latex"
          , ["rewrite", "--compress", "--output=phi"]
          , ["--compress option can stay together with --output=latex only"]
          )
        ,
          ( "with --meet-prefix and --output != latex"
          , ["rewrite", "--meet-prefix=foo", "--output=phi"]
          , ["--meet-prefix option can stay together with --output=latex only"]
          )
        ,
          ( "with wrong --hide option"
          , ["rewrite", "--hide=Q.x(k -> Q.y)"]
          , ["[ERROR]: Invalid set of arguments: Only dispatch expression", "but given: Φ.x( k ↦ Φ.y )"]
          )
        ,
          ( "with many --show options"
          , ["rewrite", "--show=Q.x.y", "--show=hello"]
          , ["The option --show can be used only once"]
          )
        ,
          ( "with wrong --show option"
          , ["rewrite", "--show=Q.x(k -> Q.y)"]
          , ["[ERROR]:", "Only dispatch expression started with Φ (or Q) can be used in --show"]
          )
        ,
          ( "with --show overlapping --hide"
          , ["rewrite", "--show=Q.x", "--hide=Q.x"]
          , ["[ERROR]:", "The --show locator 'Φ.x' is also listed in --hide"]
          )
        ,
          ( "with --hide of an ancestor of --show"
          , ["rewrite", "--show=Q.y.z", "--hide=Q.y"]
          , ["[ERROR]:", "The --show locator 'Φ.y.z' lies inside the --hide locator 'Φ.y'"]
          )
        ,
          ( "with --meet-popularity < 0"
          , ["rewrite", "--meet-popularity=-1"]
          , ["[ERROR]:", "--meet-popularity must be positive"]
          )
        ,
          ( "with --meet-popularity > 100"
          , ["rewrite", "--meet-popularity=102"]
          , ["[ERROR]:", "--meet-popularity must be <= 100"]
          )
        ,
          ( "with --meet-popularity and output != latex"
          , ["rewrite", "--meet-popularity=51", "--output=phi"]
          , ["[ERROR]:", "--meet-popularity option can stay together with --output=latex only"]
          )
        ,
          ( "with --meet-length and output != latex"
          , ["rewrite", "--meet-length=4", "--output=phi"]
          , ["[ERROR]:", "--meet-length option can stay together with --output=latex only"]
          )
        ,
          ( "with non-dispatch --focus"
          , ["rewrite", "--focus=Q.x(k -> Q.y)"]
          ,
            [ "Invalid set of arguments: Only dispatch expression started with Φ (or Q) can be used in --focus, but given: Φ.x( k ↦ Φ.y )"
            ]
          )
        ,
          ( "with --focus!=Q and --output=XMIR"
          , ["rewrite", "--focus=Q.x", "--output=xmir"]
          , ["Only --focus=Q is allowed to be used with --output=xmir"]
          )
        , ("with --margin < 0", ["rewrite", "--margin=-1"], ["--margin must be positive"])
        ,
          ( "with --breakpoint which does not exist across the rules"
          , ["rewrite", "--breakpoint=hello", "--normalize"]
          , ["The rule 'hello' provided in '--breakpoint' option is absent across given rewriting rules: copy"]
          )
        ]
        (\(desc, args, expected) -> it desc (withStdin "[[ x -> 5 ]]" (testCLIFailed args expected)))

    it "prints help" $
      testCLISucceeded
        ["rewrite", "--help"]
        ["Rewrite the 𝜑-expression", "--seed SEED"]

    it "accepts --seed flag" $
      withStdin "[[ x -> 5 ]]" $
        testCLISucceeded
          ["rewrite", "--seed=42", "--sweet"]
          ["5.0:x"]

    it "defaults --seed to 0 in help" $
      testCLISucceeded
        ["rewrite", "--help"]
        ["default: 0"]

    it "describes --must as counting rewriting cycles, not rules applied" $
      testCLISucceeded
        ["rewrite", "--help"]
        ["Stops execution if number of rewriting cycles is not"]

    it "reproduces the same shuffle order for the same --seed" $ do
      let args =
            [ "rewrite"
            , "--shuffle"
            , "--seed=42"
            , "--sweet"
            , "--sequence"
            , "--max-depth=1"
            , "--max-cycles=1"
            , rule "swap-a.yaml"
            , rule "swap-b.yaml"
            ]
      (firstRun, _) <- withStdin "[[ x -> 5 ]]" $ withStdout (runCLI args)
      (secondRun, _) <- withStdin "[[ x -> 5 ]]" $ withStdout (runCLI args)
      firstRun `shouldBe` secondRun

    it "shuffles the rules away from their file order" $ do
      let base =
            [ "--sweet"
            , "--sequence"
            , "--max-depth=1"
            , "--max-cycles=1"
            , rule "swap-a.yaml"
            , rule "swap-b.yaml"
            ]
      (plain, _) <- withStdin "[[ x -> 5 ]]" $ withStdout (runCLI ("rewrite" : base))
      (mixed, _) <-
        withStdin "[[ x -> 5 ]]" $ withStdout (runCLI ("rewrite" : "--shuffle" : "--seed=1" : base))
      mixed `shouldNotBe` plain

    it "fails with a non-integer --seed" $
      withStdin "[[ ]]" $
        testCLIFailed
          ["rewrite", "--seed=abc"]
          ["[ERROR]"]

    it "refuses a --seed outside the Int range" $
      withStdin "[[ ]]" $
        testCLIFailed
          ["rewrite", "--seed=18446744073709551616"]
          ["value must be between"]

    it "refuses a non-positive --abridged width" $
      withStdin "[[ t -> 01- ]]" $
        testCLIFailed
          ["dataize", "--locator=Q.t", "--protocol=p.txt", "--abridged=0"]
          ["--abridged must be positive"]

    it "saves steps to dir with --steps-dir" $
      withTempDirectory "phino-steps" $ \dir ->
        withStdin "[[ x -> \"hello\"]]" $ do
          testCLISucceeded
            [ "rewrite"
            , rule "infinite.yaml"
            , "--max-cycles=2"
            , "--max-depth=2"
            , "--steps-dir=" ++ dir
            , "--sweet"
            ]
            ["hello_hi_hi"]
          doesDirectoryExist dir `shouldReturn` True
          files <- listDirectory dir
          length files `shouldBe` 4
          doesFileExist (dir ++ "/00001.phi") `shouldReturn` True
          doesFileExist (dir ++ "/00003.phi") `shouldReturn` True

    it "clears step files left from an earlier, longer run with --steps-dir" $
      withTempDirectory "phino-steps-stale" $ \dir -> do
        withStdin "[[ x -> \"hello\"]]" $
          testCLISucceeded
            [ "rewrite"
            , rule "infinite.yaml"
            , "--max-cycles=2"
            , "--max-depth=2"
            , "--steps-dir=" ++ dir
            , "--sweet"
            ]
            ["hello_hi_hi"]
        files <- listDirectory dir
        length files `shouldBe` 4
        withStdin "[[ x -> \"hello\"]]" $
          testCLISucceeded
            [ "rewrite"
            , rule "infinite.yaml"
            , "--max-cycles=1"
            , "--max-depth=2"
            , "--steps-dir=" ++ dir
            , "--sweet"
            ]
            ["hello_hi"]
        files2 <- listDirectory dir
        sort files2 `shouldBe` ["00001.phi", "00002.phi"]

    it "gives the saved steps the --canonize and --hide of the printed ones" $
      withTempDirectory "phino-steps-filtered" $ \dir ->
        withStdin "[[ m -> [[ L> Plus ]](^ -> [[ ]]), k -> [[ L> Minus ]] ]]" $ do
          testCLISucceeded
            ["rewrite", "--normalize", "--hide=Q.k", "--canonize", "--steps-dir=" ++ dir, "--flat"]
            ["Fn1"]
          files <- listDirectory dir
          null files `shouldBe` False
          saved <- mapM (\file -> readFile (dir ++ "/" ++ file)) files
          concat saved `shouldNotContain` "Minus"
          concat saved `shouldNotContain` "Plus"

    it "keeps the name a function has under --sequence in every --steps-dir file under --canonize" $
      withTempDirectory "phino-steps-canonized" $ \dir ->
        withStdin "[[ a -> [[ x -> [[ L> Fa ]] ]].q, b -> [[ L> Fb ]](^ -> [[ ]]) ]]" $ do
          testCLISucceeded
            ["rewrite", "--normalize", "--sequence", "--canonize", "--flat", "--steps-dir=" ++ dir]
            ["⟦ a ↦ ⊥, b ↦ ⟦ λ ⤍ Fn2 ⟧ ⟧"]
          saved <- traverse (readUtf8 . (dir </>)) ["00001.phi", "00002.phi"]
          map (filter (/= '\n')) saved
            `shouldBe` [ "⟦ a ↦ ⟦ x ↦ ⟦ λ ⤍ Fn1 ⟧ ⟧.q, b ↦ ⟦ λ ⤍ Fn2 ⟧ ⟧"
                       , "⟦ a ↦ ⊥, b ↦ ⟦ λ ⤍ Fn2 ⟧ ⟧"
                       ]

    it "saves the --canonize steps when --show names an object only the steps hold" $
      withTempDirectory "phino-steps-shown" $ \dir ->
        withStdin "[[ app -> [[ x -> [[ L> Fx ]] ]](^ -> [[ ]]) ]]" $ do
          testCLISucceeded
            ["rewrite", "--normalize", "--canonize", "--flat", "--show=Q.app.x", "--steps-dir=" ++ dir]
            ["⟦ app ↦ ⟦ x ↦ ⟦ λ ⤍ Fn1 ⟧ ⟧ ⟧"]
          saved <- readUtf8 (dir </> "00001.phi")
          filter (/= '\n') saved `shouldBe` "⟦ app ↦ ⟦ x ↦ ⟦ λ ⤍ Fn1 ⟧ ⟧ ⟧"

    it "gives the saved steps the --focus of the printed ones" $
      withTempDirectory "phino-steps-focused" $ \dir ->
        withStdin "⟦ x ↦ ⊥.k, y ↦ ⟦ z ↦ ⟦⟧ ⟧ ⟧" $ do
          testCLISucceeded
            ["rewrite", "--normalize", "--sweet", "--flat", "--focus=Q.y", "--sequence", "--steps-dir=" ++ dir]
            ["⟦⟧:z"]
          files <- listDirectory dir
          null files `shouldBe` False
          saved <- mapM (\file -> readFile (dir ++ "/" ++ file)) (sort files)
          map (filter (/= '\n')) saved `shouldSatisfy` all (== "⟦⟧:z")

    it "saves dataize steps to dir with --steps-dir" $
      withTempDirectory "phino-steps-dataize" $ \dir ->
        withStdin
          "[[ bytes ↦ ⟦ φ ↦ ∅ ⟧, number(φ) -> [[ plus(^, x) -> [[ L> L_number_plus ]] ]], @ -> 5.plus(x -> 6).plus(x -> 7) ]]"
          $ do
            testCLISucceeded
              ["dataize", symbolic, "--steps-dir=" ++ dir, "--sweet"]
              ["40-45"]
            doesDirectoryExist dir `shouldReturn` True
            files <- listDirectory dir
            let steps = sort files
            steps `shouldBe` map (\n -> printf "%05d.phi" (n :: Int)) [1 .. length steps]
            length steps `shouldSatisfy` (> 18)

    it "saves steps with a .tex extension when --output=latex is used with --steps-dir" $
      withTempDirectory "phino-steps-latex" $ \dir ->
        withStdin "[[ x -> \"hello\"]]" $ do
          testCLISucceeded
            [ "rewrite"
            , rule "infinite.yaml"
            , "--max-cycles=2"
            , "--max-depth=2"
            , "--steps-dir=" ++ dir
            , "--output=latex"
            , "--sweet"
            ]
            ["\\begin{phiquation}"]
          doesDirectoryExist dir `shouldReturn` True
          files <- listDirectory dir
          length files `shouldBe` 4
          doesFileExist (dir ++ "/00001.tex") `shouldReturn` True
          doesFileExist (dir ++ "/00003.tex") `shouldReturn` True

    it "desugares without any rules flag from file" $
      testCLISucceeded
        ["rewrite", resource "desugar.phi"]
        ["⟦ foo ↦ ξ.x ⟧"]

    it "desugares with without any rules flag from stdin" $
      withStdin "[[foo ↦ x]]" $
        testCLISucceeded ["rewrite"] ["⟦ foo ↦ ξ.x ⟧"]

    it "keeps the bytes of a string intact while desugaring it" $
      withStdin "⟦ φ ↦ Φ.string(as-bytes ↦ Φ.bytes(data ↦ ⟦ Δ ⤍ 65-0A-65, ρ ↦ ∅ ⟧)), ρ ↦ ∅ ⟧" $
        testCLISucceeded ["rewrite", "--flat"] ["Δ ⤍ 65-0A-65"]

    it "rewrites with single rule" $
      withStdin "T(x -> Q.y)" $
        testCLISucceeded ["rewrite", "--rule=resources/normalize/dc.yaml"] ["⊥"]

    it "refuses a rule holding two binding metas in one formation" $
      withStdin "⟦⟧" $
        testCLIFailed
          ["rewrite", rule "fuse-neighbours.yaml"]
          ["The rule 'fuse-neighbours' holds two binding metas in one formation of its pattern"]

    it "fuses two neighbouring bindings with --preserve-order" $
      withStdin "⟦ ke ↦ Φ.vo, wu ↦ ξ, ze ↦ Φ ⟧" $
        testCLISucceeded
          ["rewrite", "--preserve-order", "--flat", rule "fuse-neighbours.yaml"]
          ["⟦ kw ↦ Φ.vo, ze ↦ Φ ⟧"]

    it "does not fuse two bindings that are not neighbours with --preserve-order" $
      withStdin "⟦ ke ↦ Φ.vo, ze ↦ Φ, wu ↦ ξ ⟧" $
        testCLISucceeded
          ["rewrite", "--preserve-order", "--flat", rule "fuse-neighbours.yaml"]
          ["⟦ ke ↦ Φ.vo, ze ↦ Φ, wu ↦ ξ ⟧"]

    it "refuses --preserve-order together with --normalize" $
      withStdin "⟦⟧" $
        testCLIFailed
          ["rewrite", "--preserve-order", "--normalize"]
          ["The options --preserve-order and --normalize cannot be used together"]

    it "fails when a rewriting rule uses a dataization-only function" $
      withStdin "⟦⟧" $
        testCLIFailed
          ["rewrite", rule "evaluate-in-rewrite.yaml"]
          [ "Function 'evaluate' in rule 'uses-evaluate' is available only for dataization and morphing, not for rewriting"
          ]

    forM_
      [
        ( "kind-tau-to-expression.yaml"
        , "Function 'random-tau' in rule 'tau-to-expression' returns an attribute, but its meta '𝑒2' is an expression"
        )
      ,
        ( "kind-size-to-attribute.yaml"
        , "Function 'size' in rule 'size-to-attribute' returns an expression, but its meta '𝜏2' is an attribute"
        )
      ,
        ( "kind-dataize-to-expression.yaml"
        , "Function 'dataize' in rule 'dataize-to-expression' returns bytes, but its meta '𝑒2' is an expression"
        )
      ]
      ( \(file, message) ->
          it ("refuses " ++ file ++ " at load time, before the pattern matches") $
            withStdin "⟦ bar ↦ ⟦⟧ ⟧" (testCLIFailed ["rewrite", rule file] [message])
      )

    it "accepts a where step whose function returns the kind of its meta" $
      withStdin
        "⟦ bar ↦ ⟦⟧ ⟧"
        (testCLISucceeded ["rewrite", rule "kind-tau-to-attribute.yaml"] ["bar ↦ ⟦⟧"])

    forM_
      [
        ( "args-contextualize-one.yaml"
        , "Function 'contextualize' in rule 'contextualize-one' takes 2 expressions"
        )
      , ("args-random-tau-one.yaml", "Function 'random-tau' in rule 'random-tau-one' takes no arguments")
      , ("args-size-binding.yaml", "Function 'size' in rule 'size-binding' takes 1 binding meta")
      , ("args-size-expression.yaml", "Function 'size' in rule 'size-expression' takes 1 binding meta")
      , ("args-tau-two.yaml", "Function 'tau' in rule 'tau-two' takes 1 expression")
      ]
      ( \(file, message) ->
          it ("refuses " ++ file ++ " before any input matches its pattern") $
            withStdin "⟦ bar ↦ ⟦⟧ ⟧" (testCLIFailed ["rewrite", rule file] [message])
      )

    it "accepts a where step with the arguments its function expects" $
      withStdin
        "⟦ bar ↦ ⟦⟧ ⟧"
        (testCLISucceeded ["rewrite", rule "args-contextualize-two.yaml"] ["bar ↦ ⟦⟧"])

    it "names the join function in the error message" $
      withStdin "⟦⟧" $
        testCLIFailed
          ["rewrite", rule "join-broken.yaml"]
          ["Function 'join' in rule 'uses-join-on-non-binding' takes bindings"]

    it "reports a broken rule file in plain text with its path" $
      withStdin "⟦⟧" $
        testCLIFailed
          ["rewrite", rule "malformed-pattern.yaml"]
          [ "Could not load rule from 'test-resources/cli/rules/malformed-pattern.yaml'"
          , "unexpected '⟧'"
          ]

    it "counts the position of a YAML error from one" $
      withTempFileContent "badruleXXXXXX.yaml" "name: a\npattern: x: y\n" $ \path ->
        withStdin "⟦⟧" $
          testCLIFailed
            ["rewrite", "--rule=" ++ path]
            ["YAML parse exception at line 2, column 11"]

    it "normalizes with --normalize flag" $
      testCLISucceeded
        ["rewrite", "--normalize", resource "normalize.phi", "--margin=25"]
        [ unlines
            [ "⟦"
            , "  x ↦ ⟦ y ↦ ⟦ ρ ↦ ∅ ⟧ ⟧.y"
            , "⟧"
            ]
        ]

    it "normalizes and applies --rule at the same time" $
      withStdin "⟦ k ↦ ⟦ Δ ⤍ 01- ⟧(ρ ↦ ⟦⟧), j ↦ ⟦ λ ⤍ Marker ⟧ ⟧" $
        testCLISucceeded
          ["rewrite", "--normalize", rule "marker.yaml", "--sweet"]
          ["⟦ k ↦ 01-:Δ, j ↦ FF-:Δ ⟧"]

    it "normalizes from stdin" $
      withStdin "⟦ a ↦ ⟦ b ↦ ∅ ⟧ (b ↦ [[ ]]) ⟧" $
        testCLISucceeded
          ["rewrite", "--normalize", "--margin=20"]
          ["⟦ a ↦ ⟦ b ↦ ⟦⟧ ⟧ ⟧"]

    it "rewrites with --sweet flag" $
      withStdin "[[ x -> 5]]" $
        testCLISucceeded
          ["rewrite", "--sweet"]
          ["5.0:x"]

    it "rewrites as XMIR" $
      withStdin "[[ x -> Q.y ]]" $
        testCLISucceeded
          ["rewrite", "--output=xmir"]
          ["<?xml version=\"1.0\" encoding=\"UTF-8\"?>", "<object", "  <o base=\"Φ.y\" name=\"x\"/>"]

    it "accepts --focus=Φ together with --output=xmir, since Φ and Q are the same locator" $
      withStdin "[[ x -> Q.y ]]" $
        testCLISucceeded
          ["rewrite", "--focus=Φ", "--output=xmir"]
          ["<?xml version=\"1.0\" encoding=\"UTF-8\"?>", "<object", "  <o base=\"Φ.y\" name=\"x\"/>"]

    it "rewrites a formation of several bindings at the root as XMIR" $
      withStdin "⟦ x ↦ 1, ρ ↦ 2 ⟧" $
        testCLISucceeded
          ["rewrite", "--output=xmir"]
          ["<o base=\"Φ.number\" name=\"x\">", "<o base=\"Φ.number\" name=\"ρ\">"]

    it "emits a real revision and ms in XMIR" $ do
      (output, _) <- withStdin "[[ x -> Q.y ]]" $ withStdout (runCLI ["rewrite", "--output=xmir"])
      let attrValue :: String -> String -> String
          attrValue name text =
            let needle = name ++ "=\""
                breakOn :: String -> Maybe String
                breakOn haystack
                  | needle `isPrefixOf` haystack = Just (drop (length needle) haystack)
                  | null haystack = Nothing
                  | otherwise = breakOn (drop 1 haystack)
             in case breakOn text of
                  Just afterNeedle -> takeWhile (/= '"') afterNeedle
                  Nothing -> ""
          revision = attrValue "revision" output
          ms = attrValue "ms" output
      revision `shouldSatisfy` (\sha -> length sha == 7 && all (`elem` "0123456789abcdef") sha)
      revision `shouldNotBe` "1234567"
      ms `shouldSatisfy` (all isDigit)

    it "rewrites as LaTeX" $
      withStdin "[[ x-o -> Q.z(y -> 5), q9 -> T, w -> $, ^ -> Q, @ -> 1, y -> \"H$@^M\", L> Fu_nc ]]" $
        testCLISucceeded
          ["rewrite", "--output=latex", "--sweet"]
          [ unlines
              [ "\\begin{phiquation}"
              , "[["
              , "  |x-o| -> Q . |z| ( |y| -> |5.0| ),"
              , "  |q9| -> T,"
              , "  |w| -> \\phiTerminal{\\xi},"
              , "  \\phiTerminal{\\rho} -> Q,"
              , "  @ -> |1.0|,"
              , "  |y| -> \"H\\char36{}\\char64{}\\char94{}M\","
              , "  L> |Fu\\char95{}nc|"
              , "]]{.}"
              , "\\end{phiquation}"
              ]
          ]

    it "rewrites as LaTeX without numeration" $
      withStdin "[[ x -> 5 ]]" $
        testCLISucceeded
          ["rewrite", "--output=latex", "--sweet", "--nonumber", "--flat"]
          [ unlines
              [ "\\begin{phiquation*}"
              , "|5.0| : |x|{.}"
              , "\\end{phiquation*}"
              ]
          ]

    it "rewrite as LaTeX with expression name" $
      withStdin "[[ x -> 5 ]]" $
        testCLISucceeded
          ["rewrite", "--output=latex", "--sweet", "--flat", "--expression=foo"]
          [ unlines
              [ "\\begin{phiquation}"
              , "\\phiExpression{foo} |5.0| : |x|{.}"
              , "\\end{phiquation}"
              ]
          ]

    it "escapes special characters in the LaTeX expression name" $
      withStdin "[[ x -> 5 ]]" $
        testCLISucceeded
          ["rewrite", "--output=latex", "--sweet", "--flat", "--expression=bad%tag"]
          [ unlines
              [ "\\begin{phiquation}"
              , "\\phiExpression{bad\\char37{}tag} |5.0| : |x|{.}"
              , "\\end{phiquation}"
              ]
          ]

    it "rewrite as LaTeX with label name" $
      withStdin "[[ x -> 5 ]]" $
        testCLISucceeded
          ["rewrite", "--output=latex", "--sweet", "--flat", "--label=foo"]
          [ unlines
              [ "\\begin{phiquation}\n\\label{foo}"
              , "|5.0| : |x|{.}"
              , "\\end{phiquation}"
              ]
          ]

    it "rewrites with XMIR as input" $
      withStdin "<object><o name=\"app\"><o name=\"x\" base=\"Φ.number\"/></o></object>" $
        testCLISucceeded
          ["rewrite", "--input=xmir", "--sweet"]
          ["Φ.number:x:app"]

    it "rewrites and prints with XMIR as input and output" $
      withStdin
        ( intercalate
            ""
            [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
            , "<object><o name=\"app\"><o name=\"x\" base=\"Φ.number\"/></o></object>"
            ]
        )
        ( testCLISucceeded
            ["rewrite", "--input=xmir", "--output=xmir", "--sweet", "--flat"]
            [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
            , "<listing>Φ.number:x:app</listing>"
            ]
        )

    it "rewrites as XMIR with omit-listing flag" $
      withStdin "[[ x -> Q.y ]]" $
        testCLISucceeded
          ["rewrite", "--output=xmir", "--omit-listing"]
          [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
          , "<object"
          , "<listing>1 line(s)</listing>"
          , "  <o base=\"Φ.y\" name=\"x\"/>"
          ]

    it "does not fail on exactly 1 rewriting" $
      withStdin "⟦ t ↦ ⟦ x ↦ \"foo\" ⟧ ⟧" $
        testCLISucceeded
          ["rewrite", rule "simple.yaml", "--must=1", "--sweet"]
          ["\"bar\":x"]

    it "prints many expressions with --sequence" $
      withStdin "[[ x -> \"0\" ]]" $
        testCLISucceeded
          [ "rewrite"
          , rule "first.yaml"
          , rule "second.yaml"
          , "--max-depth=1"
          , "--max-cycles=1"
          , "--sequence"
          , "--sweet"
          , "--flat"
          ]
          [ unlines
              [ "\"0\":x"
              , "Φ.x( y ↦ \"1\" )"
              , "\"1\":x"
              ]
          ]

    it "prefixes every step with a header when --headers is on" $
      withStdin "[[ x -> \"0\" ]]" $
        testCLISucceeded
          [ "rewrite"
          , rule "first.yaml"
          , rule "second.yaml"
          , "--max-depth=1"
          , "--max-cycles=1"
          , "--sequence"
          , "--headers"
          , "--sweet"
          , "--flat"
          ]
          [ intercalate
              "\n"
              [ ""
              , "=== Step #1"
              , "\"0\":x"
              , ""
              , "=== Step #2, Rule 'first', 23t -> 26t"
              , "Φ.x( y ↦ \"1\" )"
              , ""
              , "=== Step #3, Rule 'second', 26t -> 23t"
              , "\"1\":x"
              ]
          ]

    it "refuses --headers without --sequence" $
      withStdin "[[ x -> \"foo\" ]]" $
        testCLIFailed
          ["rewrite", rule "simple.yaml", "--headers", "--sweet", "--flat"]
          ["The option --headers requires --sequence, since only the intermediate steps get headers"]

    it "emits step headers as LaTeX comments with --headers" $
      withStdin "[[ x -> \"0\" ]]" $
        testCLISucceeded
          [ "rewrite"
          , rule "first.yaml"
          , rule "second.yaml"
          , "--max-depth=1"
          , "--max-cycles=1"
          , "--sequence"
          , "--headers"
          , "--sweet"
          , "--flat"
          , "--output=latex"
          ]
          [ unlines
              [ "\\begin{phiquation}"
              , "% === Step #1"
              , "\"0\" : |x| \\phiNormalize[\\nameref{r:first}]"
              , "% === Step #2, Rule 'first', 23t -> 26t"
              , "  \\phiNormalize Q . |x| ( |y| -> \"1\" ) \\phiNormalize[\\nameref{r:second}]"
              , "% === Step #3, Rule 'second', 26t -> 23t"
              , "  \\phiNormalize \"1\" : |x| \\phiNormalize"
              , "  \\phiNormalize \\dots"
              , "\\end{phiquation}"
              ]
          ]

    it "prints only one latex preamble with --sequence" $
      withStdin "[[ x -> \"0\" ]]" $
        testCLISucceeded
          [ "rewrite"
          , rule "first.yaml"
          , rule "second.yaml"
          , "--max-depth=1"
          , "--max-cycles=1"
          , "--sequence"
          , "--sweet"
          , "--flat"
          , "--output=latex"
          ]
          [ unlines
              [ "\\begin{phiquation}"
              , "\"0\" : |x| \\phiNormalize[\\nameref{r:first}]"
              , "  \\phiNormalize Q . |x| ( |y| -> \"1\" ) \\phiNormalize[\\nameref{r:second}]"
              , "  \\phiNormalize \"1\" : |x| \\phiNormalize"
              , "  \\phiNormalize \\dots"
              , "\\end{phiquation}"
              ]
          ]

    it "prints meet prefix with --meet-prefix=foo in LaTeX"
      $ withStdin
        "[[ x -> ?, y -> [[ a -> [[ D> 12- ]], b -> [[ D> 34- ]] ]] ]](x -> [[ D> 42- ]])(^ -> [[]])"
      $ testCLISucceeded
        [ "rewrite"
        , "--normalize"
        , "--sweet"
        , "--sequence"
        , "--output=latex"
        , "--flat"
        , "--compress"
        , "--meet-prefix=foo"
        ]
        [ unlines
            [ "\\begin{phiquation}"
            , "[[ |x| -> ?, |y| -> \\phinoMeet{foo:1}{ [[ |a| -> |12-| : D, |b| -> |34-| : D ]] } ]] ( |x| -> |42-| : D, \\phiTerminal{\\rho} -> [[]] ) \\phiNormalize[\\nameref{r:copy}]"
            , "  \\phiNormalize [[ |y| -> \\phinoAgain{foo:1}, |x| -> |42-| : D ]] ( \\phiTerminal{\\rho} -> [[]] ) \\phiNormalize[\\nameref{r:skip}]"
            , "  \\phiNormalize [[ |y| -> \\phinoAgain{foo:1}, |x| -> |42-| : D ]]{.}"
            , "\\end{phiquation}"
            ]
        ]

    it "prints with compressed expressions in LaTeX"
      $ withStdin
        "[[ x -> ?, y -> [[ a -> [[ D> 12- ]], b -> [[ D> 34- ]] ]] ]](x -> [[ D> 42- ]])(^ -> [[]])"
      $ testCLISucceeded
        ["rewrite", "--normalize", "--sweet", "--sequence", "--output=latex", "--flat", "--compress"]
        [ unlines
            [ "\\begin{phiquation}"
            , "[[ |x| -> ?, |y| -> \\phinoMeet{1}{ [[ |a| -> |12-| : D, |b| -> |34-| : D ]] } ]] ( |x| -> |42-| : D, \\phiTerminal{\\rho} -> [[]] ) \\phiNormalize[\\nameref{r:copy}]"
            , "  \\phiNormalize [[ |y| -> \\phinoAgain{1}, |x| -> |42-| : D ]] ( \\phiTerminal{\\rho} -> [[]] ) \\phiNormalize[\\nameref{r:skip}]"
            , "  \\phiNormalize [[ |y| -> \\phinoAgain{1}, |x| -> |42-| : D ]]{.}"
            , "\\end{phiquation}"
            ]
        ]

    it "should not print \\phinoMeet{} twice" $
      withStdin "[[ ex -> [[ x -> [[ y -> ?, k -> [[ t -> 42]]  ]]( y -> [[ t -> 42 ]]) ]].i ]]" $
        testCLISucceeded
          ["rewrite", "--normalize", "--sequence", "--flat", "--compress", "--output=latex", "--sweet"]
          [ unlines
              [ "\\begin{phiquation}"
              , "[[ |y| -> ?, |k| -> \\phinoMeet{1}{ |42.0| : |t| } ]] ( |y| -> \\phinoAgain{1} ) : |x| . |i| : |ex| \\phiNormalize[\\nameref{r:copy}]"
              , "  \\phiNormalize [[ |k| -> \\phinoAgain{1}, |y| -> \\phinoAgain{1} ]] : |x| . |i| : |ex| \\phiNormalize[\\nameref{r:stop}]"
              , "  \\phiNormalize T : |ex|{.}"
              , "\\end{phiquation}"
              ]
          ]

    it "should not meet expression with high --meet-popularity" $
      withStdin "[[ ex -> [[ x -> [[ y -> ?, k -> [[ t -> 42]]  ]]( y -> [[ t -> 42 ]]) ]].i ]]" $
        testCLISucceeded
          [ "rewrite"
          , "--normalize"
          , "--sequence"
          , "--flat"
          , "--compress"
          , "--output=latex"
          , "--sweet"
          , "--meet-popularity=70"
          ]
          [ unlines
              [ "\\begin{phiquation}"
              , "[[ |y| -> ?, |k| -> |42.0| : |t| ]] ( |y| -> |42.0| : |t| ) : |x| . |i| : |ex| \\phiNormalize[\\nameref{r:copy}]"
              , "  \\phiNormalize [[ |k| -> |42.0| : |t|, |y| -> |42.0| : |t| ]] : |x| . |i| : |ex| \\phiNormalize[\\nameref{r:stop}]"
              , "  \\phiNormalize T : |ex|{.}"
              , "\\end{phiquation}"
              ]
          ]

    it "meets with --meet-length=32" $
      withStdin "[[ ex -> [[ x -> [[ y -> ?, k -> [[ t -> 42]]  ]]( y -> [[ t -> 42 ]]) ]].i ]]" $
        testCLISucceeded
          [ "rewrite"
          , "--normalize"
          , "--sequence"
          , "--flat"
          , "--compress"
          , "--output=latex"
          , "--sweet"
          , "--meet-length=32"
          ]
          [ unlines
              [ "\\begin{phiquation}"
              , "[[ |y| -> ?, |k| -> |42.0| : |t| ]] ( |y| -> |42.0| : |t| ) : |x| . |i| : |ex| \\phiNormalize[\\nameref{r:copy}]"
              , "  \\phiNormalize [[ |k| -> |42.0| : |t|, |y| -> |42.0| : |t| ]] : |x| . |i| : |ex| \\phiNormalize[\\nameref{r:stop}]"
              , "  \\phiNormalize T : |ex|{.}"
              , "\\end{phiquation}"
              ]
          ]

    it "focuses expression in latex with sequence" $
      withStdin "[[ ex -> [[ x -> [[ y -> ?, k -> [[ t -> 42]]  ]]( y -> [[ t -> 42 ]]) ]].i ]]" $
        testCLISucceeded
          ["rewrite", "--normalize", "--sequence", "--flat", "--output=latex", "--sweet", "--focus=Q.ex"]
          [ unlines
              [ "\\begin{phiquation}"
              , "[[ |y| -> ?, |k| -> |42.0| : |t| ]] ( |y| -> |42.0| : |t| ) : |x| . |i| \\phiNormalize[\\nameref{r:copy}]"
              , "  \\phiNormalize [[ |k| -> |42.0| : |t|, |y| -> |42.0| : |t| ]] : |x| . |i| \\phiNormalize[\\nameref{r:stop}]"
              , "  \\phiNormalize T{.}"
              , "\\end{phiquation}"
              ]
          ]

    it "focuses expression in latex without sequence" $
      withStdin "[[ ex -> [[ x -> [[ y -> ?, k -> [[ t -> 42]]  ]]( y -> [[ t -> 42 ]]) ]].i ]]" $
        testCLISucceeded
          ["rewrite", "--normalize", "--flat", "--output=latex", "--sweet", "--focus=Q.ex"]
          [ unlines
              [ "\\begin{phiquation}"
              , "T{.}"
              , "\\end{phiquation}"
              ]
          ]

    it "shows exceeding of limits in latex" $
      withStdin "⊥.y.x" $
        testCLISucceeded
          [ "rewrite"
          , "--normalize"
          , "--flat"
          , "--sequence"
          , "--output=latex"
          , "--sweet"
          , "--max-depth=1"
          , "--max-cycles=1"
          ]
          [ unlines
              [ "\\begin{phiquation}"
              , "T . |y| . |x| \\phiNormalize[\\nameref{r:dd}]"
              , "  \\phiNormalize T . |x| \\phiNormalize"
              , "  \\phiNormalize \\dots"
              , "\\end{phiquation}"
              ]
          ]

    it "ends the last step with a period when --max-cycles lands on the normal form" $
      withStdin "⟦ a ↦ ⟦⟧(ρ ↦ ⟦⟧) ⟧" $
        testCLISucceeded
          ["rewrite", "--normalize", "--max-cycles=1", "--sequence", "--output=latex"]
          ["  \\phiNormalize [[ |a| -> [[]] ]]{.}"]

    it "focuses expression in phi without sequence" $
      withStdin "[[ ex -> [[ x -> [[ y -> ?, k -> [[ t -> 42]]  ]]( y -> [[ t -> 42 ]]) ]].i ]]" $
        testCLISucceeded
          ["rewrite", "--normalize", "--flat", "--output=phi", "--sweet", "--focus=Q.ex"]
          ["⊥"]

    it "focuses expression in phi with sequence" $
      withStdin "[[ ex -> [[ x -> [[ y -> ?, k -> [[ t -> 42]]  ]]( y -> [[ t -> 42 ]]) ]].i ]]" $
        testCLISucceeded
          ["rewrite", "--normalize", "--sequence", "--flat", "--output=phi", "--sweet", "--focus=Q.ex"]
          [ unlines
              [ "⟦ y ↦ ∅, k ↦ 42.0:t ⟧( y ↦ 42.0:t ):x.i"
              , "⟦ k ↦ 42.0:t, y ↦ 42.0:t ⟧:x.i"
              , "⊥"
              ]
          ]

    it "prints input as listing in XMIR" $
      withStdin "[[ app -> [[]] ]]" $
        testCLISucceeded
          ["rewrite", "--output=xmir", "--omit-comments", "--sweet", "--flat"]
          ["  <listing>[[ app -&gt; [[]] ]]</listing>"]

    describe "noncharacters in an XMIR listing" $ do
      let source = "⟦ a ↦ \"x\xFFFEy\xFFFFz & < >\\uFFFE\" ⟧"
      it "spells both noncharacters as phi escapes in the listing" $
        withStdin source $
          testCLISucceeded
            ["rewrite", "--output=xmir"]
            ["<listing>⟦ a ↦ \"x\\uFFFEy\\uFFFFz &amp; &lt; &gt;\\uFFFE\" ⟧</listing>"]
      it "keeps the original string bytes when reading back the XMIR" $ do
        (encoded, _) <- withStdin source $ withStdout (runCLI ["rewrite", "--output=xmir"])
        (actual, _) <-
          withStdin encoded $ withStdout (runCLI ["rewrite", "--input=xmir", "--sweet", "--flat"])
        unless (actual == "\"x\\ufffey\\uffffz & < >\\ufffe\":a\n") $
          expectationFailure ("The XMIR did not round-trip the string bytes, got " ++ show actual)

    it "print expression in listing in XMIRs with --sequence" $
      withStdin "[[ x -> \"foo\" ]]" $
        testCLISucceeded
          [ "rewrite"
          , "--output=xmir"
          , "--omit-comments"
          , "--sweet"
          , "--flat"
          , "--sequence"
          , rule "simple.yaml"
          ]
          ["  <listing>\"foo\":x</listing>", "  <listing>\"bar\":x</listing>"]

    describe "must range tests" $ do
      describe "fails" $ do
        it "when cycles exceed range ..1" $
          withStdin "⊥.y.x" $
            testCLIFailed
              ["rewrite", "--max-depth=1", "--max-cycles=2", "--normalize", "--must=..1"]
              ["it's expected rewriting cycles to be in range [..1], but rewriting has already reached 2"]

        it "when cycles below range 2.." $
          withStdin "⟦ t ↦ ⟦ x ↦ \"foo\" ⟧ ⟧" $
            testCLIFailed
              ["rewrite", rule "simple.yaml", "--must=2.."]
              ["it's expected rewriting cycles to be in range [2..], but rewriting stopped after 1"]

        it "with invalid range 5..3" $
          withStdin "[[ ]]" $
            testCLIFailed
              ["rewrite", "--must=5..3"]
              ["cannot parse value `5..3'"]

        it "with negative in range -1..5" $
          withStdin "[[ ]]" $
            testCLIFailed
              ["rewrite", "--must=-1..5"]
              ["cannot parse value `-1..5'"]

        it "with malformed range syntax" $
          withStdin "[[ ]]" $
            testCLIFailed
              ["rewrite", "--must=3...5"]
              ["cannot parse value `3...5'"]

      it "accepts range ..5 (0 to 5 cycles)" $
        withStdin "[[ ]]" $
          testCLISucceeded ["rewrite", "--must=..5", "--sweet"] ["⟦⟧"]

      it "accepts range 0..0 (exactly 0 cycles)" $
        withStdin "[[ ]]" $
          testCLISucceeded ["rewrite", "--must=0..0", "--sweet"] ["⟦⟧"]

      it "accepts range 1..1 (exactly 1 cycle)" $
        withStdin "⟦ t ↦ ⟦ x ↦ \"foo\" ⟧ ⟧" $
          testCLISucceeded
            ["rewrite", rule "simple.yaml", "--must=1..1", "--sweet"]
            ["\"bar\":x"]

      it "accepts range 1..3 when 1 cycle happens" $
        withStdin "⟦ t ↦ ⟦ x ↦ \"foo\" ⟧ ⟧" $
          testCLISucceeded
            ["rewrite", rule "simple.yaml", "--must=1..3", "--sweet"]
            ["\"bar\":x"]

      it "accepts range 0.. (0 or more)" $
        withStdin "[[ ]]" $
          testCLISucceeded ["rewrite", "--must=0..", "--sweet"] ["⟦⟧"]

    it "prints to target file" $
      withStdin "[[ ]]" $
        withTempFile "targetXXXXXX.tmp" $ \(path, h) -> do
          hClose h
          testCLISucceeded ["rewrite", "--sweet", printf "--target=%s" path] []
          content <- readFile path
          content `shouldBe` "⟦⟧\n"

    it "modifies file in-place" $
      withTempFile "inplaceXXXXXX.phi" $ \(path, h) -> do
        hPutStr h "[[ x -> \"foo\" ]]"
        hClose h
        testCLISucceeded ["rewrite", rule "simple.yaml", "--in-place", "--sweet", path] []
        content <- readFile path
        content `shouldBe` "\"bar\":x\n"

    it "writes the same bytes to --target as it prints to the console" $
      withTempFile "targetXXXXXX.tmp" $ \(path, h) -> do
        hClose h
        (console, _) <- withStdout (withStdin "[[ ]]" (runCLI ["rewrite", "--sweet"]))
        withStdin "[[ ]]" (testCLISucceeded ["rewrite", "--sweet", printf "--target=%s" path] [])
        content <- readFile path
        content `shouldBe` console

    it "keeps the trailing newline of the source file when nothing is rewritten by --in-place" $
      withTempFile "inplaceXXXXXX.phi" $ \(path, h) -> do
        hPutStr h "⟦⟧\n"
        hClose h
        testCLISucceeded ["rewrite", "--in-place", "--sweet", path] []
        content <- readFile path
        content `shouldBe` "⟦⟧\n"

    it "modifies file in-place with --focus=Φ, since Φ and Q are the same locator" $
      withTempFile "inplaceXXXXXX.phi" $ \(path, h) -> do
        hPutStr h "[[ x -> \"foo\" ]]"
        hClose h
        testCLISucceeded ["rewrite", rule "simple.yaml", "--focus=Φ", "--in-place", "--sweet", path] []
        content <- readFile path
        content `shouldBe` "\"bar\":x\n"

    it "keeps the XMIR format when rewriting an XMIR file in-place" $
      withTempFileContent "inplaceXXXXXX.xmir" xmir $ \path -> do
        testCLISucceeded ["rewrite", "--input=xmir", "--output=xmir", "--in-place", path] []
        content <- readFile path
        _ <- evaluate (length content)
        content `shouldContain` "<object"

    it "skips rewriting with --update when target is newer than source" $
      withTempFileContent "src-XXXXXX.phi" "[[ x -> \"foo\" ]]" $ \src ->
        withTempFileContent "tgt-XXXXXX.phi" "ORIGINAL" $ \tgt -> do
          now <- getCurrentTime
          setModificationTime src (addUTCTime (-60) now)
          setModificationTime tgt now
          testCLISucceeded
            ["rewrite", rule "simple.yaml", "--update", "--sweet", "--target=" ++ tgt, src]
            []
          content <- readFile tgt
          content `shouldBe` "ORIGINAL"

    it "logs the skip reason at debug level when --update finds a newer target" $
      withTempFileContent "src-XXXXXX.phi" "[[ x -> \"foo\" ]]" $ \src ->
        withTempFileContent "tgt-XXXXXX.phi" "ORIGINAL" $ \tgt -> do
          now <- getCurrentTime
          setModificationTime src (addUTCTime (-60) now)
          setModificationTime tgt now
          testCLISucceeded
            ["rewrite", rule "simple.yaml", "--update", "--sweet", "--log-level=DEBUG", "--target=" ++ tgt, src]
            ["is newer than source", "skipping rewriting (--update)"]

    it "logs progress at debug level when printing to --target" $
      withStdin "[[ ]]" $
        withTempFile "targetXXXXXX.tmp" $ \(path, h) -> do
          hClose h
          testCLISucceeded
            ["rewrite", "--sweet", "--log-level=DEBUG", printf "--target=%s" path]
            ["The option '--target' is specified, printing to", "The command result was saved in"]

    it "logs progress at debug level when modifying a file in-place" $
      withTempFile "inplaceXXXXXX.phi" $ \(path, h) -> do
        hPutStr h "[[ x -> \"foo\" ]]"
        hClose h
        testCLISucceeded
          ["rewrite", rule "simple.yaml", "--in-place", "--sweet", "--log-level=DEBUG", path]
          ["The option '--in-place' is specified, writing back to", "was modified in-place"]

    it "rewrites with --update when source is newer than target" $
      withTempFileContent "src-XXXXXX.phi" "[[ x -> \"foo\" ]]" $ \src ->
        withTempFileContent "tgt-XXXXXX.phi" "ORIGINAL" $ \tgt -> do
          now <- getCurrentTime
          setModificationTime tgt (addUTCTime (-60) now)
          setModificationTime src now
          testCLISucceeded
            ["rewrite", rule "simple.yaml", "--update", "--sweet", "--target=" ++ tgt, src]
            []
          content <- readFile tgt
          content `shouldBe` "\"bar\":x\n"

    it "rewrites with cycles" $
      withStdin "[[ x -> \"x\" ]]" $
        testCLISucceeded
          ["rewrite", "--sweet", rule "infinite.yaml", "--max-depth=1", "--max-cycles=2"]
          ["\"x_hi_hi\":x"]

    it "hides default package" $
      withStdin "[[ org -> [[ eolang -> [[ number -> [[]] ]]]], x -> 42 ]]" $
        testCLISucceeded
          ["rewrite", "--sweet", "--flat", "--hide=Q.org"]
          ["42.0:x"]

    it "hides several FQNs" $
      withStdin "[[ org -> [[ eolang -> Q.x, yegor256 -> Q.y ]], x -> 42 ]]" $
        testCLISucceeded
          ["rewrite", "--sweet", "--flat", "--hide=Q.org.eolang", "--hide=Q.org.yegor256"]
          ["⟦ org ↦ ⟦⟧, x ↦ 42.0 ⟧"]

    it "shows and hides" $
      withStdin "[[ org -> [[ eolang -> Q.x, yegor256 -> Q.y ]], x -> 42 ]]" $
        testCLISucceeded
          ["rewrite", "--sweet", "--flat", "--show=Q.org", "--hide=Q.org.eolang"]
          ["Φ.y:yegor256:org"]

    it "hides an object outside the --show locator" $
      withStdin "[[ org -> [[ eolang -> Q.x ]], x -> 42 ]]" $
        testCLISucceeded
          ["rewrite", "--sweet", "--flat", "--show=Q.x", "--hide=Q.org.eolang"]
          ["42.0:x"]

    it "hides an object inside an earlier --hide locator" $
      withStdin "[[ org -> [[ eolang -> [[ number -> [[]] ]] ]], x -> 42 ]]" $
        testCLISucceeded
          ["rewrite", "--sweet", "--flat", "--hide=Q.org.eolang", "--hide=Q.org.eolang.number"]
          ["⟦ org ↦ ⟦⟧, x ↦ 42.0 ⟧"]

    it "fails on a --show locator that matches nothing" $
      withStdin "[[ a -> [[ b -> Q, c -> Q ]], d -> Q ]]" $
        testCLIFailed
          ["rewrite", "--flat", "--show=Q.zzz"]
          ["[ERROR]:", "Can't find object by locator: 'Φ.zzz'"]

    it "shows the whole program with --show=Q" $
      withStdin "[[ a -> [[ b -> Q, c -> Q ]], d -> Q ]]" $
        testCLISucceeded
          ["rewrite", "--flat", "--show=Q"]
          ["⟦ a ↦ ⟦ b ↦ Φ, c ↦ Φ ⟧, d ↦ Φ ⟧"]

    it "prints in line with --flat" $
      withStdin "[[ x -> 5, y -> \"hey\", z -> [[ w -> [[ ]] ]] ]]" $
        testCLISucceeded
          ["rewrite", "--sweet", "--flat"]
          ["⟦ x ↦ 5.0, y ↦ \"hey\", z ↦ ⟦⟧:w ⟧"]

    it "defers dispatch of a primitive application" $
      withStdin
        ( unlines
            [ "[["
            , "  z -> [[ x -> [[ t -> 42 ]].t ]].x,"
            , "  org -> [[ eolang -> [[ bytes -> [[ data -> ? ]], number -> [[ as-bytes -> ? ]] ]] ]]"
            , "]]"
            ]
        )
        ( testCLISucceeded
            ["rewrite", "--sweet", "--normalize", "--flat"]
            ["⟦ z ↦ 42.0:t.t:x.x, org ↦ ⟦ bytes(data) ↦ ⟦⟧, number(as-bytes) ↦ ⟦⟧ ⟧:eolang ⟧"]
        )

    it "reduces log message" $
      withStdin "[[ x -> [[ y -> ? ]](y -> 5) ]]" $
        testCLISucceeded
          ["rewrite", "--log-level=debug", "--log-lines=1", "--normalize"]
          [ intercalate
              "\n"
              [ "[DEBUG]: Applied 'copy' (32 nodes -> 27 nodes)"
              , "---| log is limited by --log-lines=1 option |---"
              ]
          ]

    it "reports a condition that raised while being evaluated" $
      withStdin "[[ x -> [[ y -> ∅ ]] ]]" $
        testCLISucceeded
          ["rewrite", rule "raising-condition.yaml", "--log-level=debug", "--flat"]
          [ "raised and was treated as not met: user error (Only data objects and bytes are supported"
          , "⟦ x ↦ ⟦ y ↦ ∅ ⟧ ⟧"
          ]

    it "canonizes expression"
      $ withStdin
        "[[ x -> [[ y -> [[ L> Func ]].q, z -> Q.x(a -> [[ w -> [[ L> Atom ]], L> Hello ]]) ]], L> Package ]]"
      $ testCLISucceeded
        ["rewrite", "--canonize", "--sweet", "--flat"]
        ["⟦ x ↦ ⟦ y ↦ Fn1:λ.q, z ↦ Φ.x( a ↦ ⟦ w ↦ Fn2:λ, λ ⤍ Fn3 ⟧ ) ⟧, λ ⤍ Package ⟧"]

    it "keeps the name of a function across the steps of --sequence under --canonize" $
      withStdin "[[ a -> [[ x -> [[ L> Fa ]], y -> [[ L> Fb ]] ]] ]]" $
        testCLISucceeded
          ["rewrite", rule "drop-x.yaml", "--sequence", "--canonize", "--flat"]
          [ "⟦ a ↦ ⟦ x ↦ ⟦ λ ⤍ Fn1 ⟧, y ↦ ⟦ λ ⤍ Fn2 ⟧ ⟧ ⟧"
          , "⟦ a ↦ ⟦ y ↦ ⟦ λ ⤍ Fn2 ⟧ ⟧ ⟧"
          ]

    it "rewrites by locator" $
      withStdin "[[ ex -> [[ x -> [[ D> 05- ]](^ -> [[ ]]) ]], abc -> [[ x -> ? ]](x -> 5) ]]" $
        testCLISucceeded
          ["rewrite", "--sweet", "--flat", "--locator=Q.ex", "--normalize"]
          ["⟦ ex ↦ 05-:Δ:x, abc ↦ ∅:x( x ↦ 5.0 ) ⟧"]

    it "returns original expression on --breakpoint" $
      withStdin "[[ x -> ?, y -> $.x ]](x -> [[ D> 42- ]]).y" $
        testCLISucceeded
          ["rewrite", "--sweet", "--flat", "--normalize", "--breakpoint=stop", "--log-level=debug"]
          [ "Applied 'copy' (22 nodes -> 17 nodes)"
          , "Rule 'stop' is a breakpoint, dropping down all the previous rewritings..."
          , "⟦ x ↦ ∅, y ↦ x ⟧( x ↦ 42-:Δ ).y"
          ]

    it "leaves no step files of the rewritings --breakpoint dropped" $
      withTempDirectory "phino-steps-breakpoint" $ \dir ->
        withStdin "[[ x -> ?, y -> $.x ]](x -> [[ D> 42- ]]).y" $ do
          testCLISucceeded
            ["rewrite", "--sweet", "--flat", "--normalize", "--breakpoint=stop", "--steps-dir=" ++ dir]
            ["⟦ x ↦ ∅, y ↦ x ⟧( x ↦ 42-:Δ ).y"]
          listDirectory dir `shouldReturn` []

    it "finishes under --depth-sensitive when the only match left would not change the term"
      $ withTempFileContent
        "phino-fixpoint.yaml"
        "name: fix\npattern: '[[ x -> !e1, !B1 ]]'\nresult: '[[ x -> Q, !B1 ]]'\n"
      $ \fix ->
        withStdin "[[ x -> $ ]]" $
          testCLISucceeded
            ["rewrite", "--rule=" ++ fix, "--max-depth=1", "--depth-sensitive", "--flat"]
            ["⟦ x ↦ Φ ⟧"]

    it "keeps the rewritten expression when the --breakpoint rule fired" $
      withStdin "⟦ a ↦ ⟦⟧(ρ ↦ ⟦⟧) ⟧" $
        testCLISucceeded
          ["rewrite", "--flat", "--normalize", "--breakpoint=skip"]
          ["⟦ a ↦ ⟦⟧ ⟧"]

    it "reads back an application of ξ as it is" $
      withStdin "[[ a -> [[ x -> ∅ ]], b -> $(x -> [[ ]]) ]]" $
        testCLISucceeded ["rewrite", "--flat"] ["⟦ a ↦ ⟦ x ↦ ∅ ⟧, b ↦ ξ( x ↦ ⟦⟧ ) ⟧"]

    it "defers dispatch of Φ and reads back Φ with a parent" $ do
      withStdin "[[ x -> [[ y -> Q ]].y ]]" $
        testCLISucceeded ["rewrite", "--normalize", "--flat"] ["⟦ x ↦ ⟦ y ↦ Φ ⟧.y ⟧"]
      withStdin "⟦ x ↦ Φ( ρ ↦ ⟦ y ↦ Φ ⟧ ) ⟧" $
        testCLISucceeded ["rewrite", "--flat"] ["⟦ x ↦ Φ( ρ ↦ ⟦ y ↦ Φ ⟧ ) ⟧"]

  describe "morph --focus under --locator" $ do
    it "finds the same object for the steps and for the answer" $
      withStdin "⟦ t ↦ ⟦ a ↦ ⟦ Δ ⤍ 01- ⟧ ⟧, a ↦ ⟦ Δ ⤍ 02- ⟧ ⟧" $ do
        (out, _) <- withStdout (runCLI ["morph", "--locator=Q.t", "--focus=Q.a", "--flat", "--sequence"])
        filter (not . null) (lines out) `shouldSatisfy` all (== "⟦ Δ ⤍ 02- ⟧")
    it "prints the answer when --focus names the object at --locator" $
      withStdin "⟦ t ↦ ⟦ a ↦ ⟦ Δ ⤍ 01- ⟧ ⟧ ⟧" $
        testCLISucceeded
          ["morph", "--locator=Q.t", "--focus=Q.t", "--flat", "--sequence"]
          ["⟦ a ↦ ⟦ Δ ⤍ 01- ⟧ ⟧"]
    it "fails on a --focus it cannot find before it prints any step" $
      withStdin "⟦ t ↦ ⟦ a ↦ ⟦ Δ ⤍ 01- ⟧ ⟧ ⟧" $ do
        (out, _) <-
          withStdout
            ( try (runCLI ["morph", "--locator=Q.t", "--focus=Q.nope", "--flat", "--sequence"]) ::
                IO (Either ExitCode ())
            )
        out `shouldNotContain` "⟦ t ↦"

  it "fails on a --hide locator that matches nothing, as --show does" $
    withStdin "[[ x -> Q.y ]]" $
      testCLIFailed ["rewrite", "--hide=Q.nope"] ["Can't find object by locator: 'Φ.nope'"]

  it "names the term dataization cannot take, and says a normal form is expected" $
    withStdin "⟦ x ↦ ⊥.b ⟧" $
      testCLIFailed
        ["dataize", "--locator=Q.x"]
        ["Dataization expects a normal form, but the term at the locator is not one: ⊥.b"]

  describe "--partial parks a universe that --max-cycles stops" $ do
    let heavy = "⟦ simple ↦ ⟦ Δ ⤍ 01- ⟧, heavy ↦ ⊥.a.b.c ⟧"
    it "in dataize" $
      withStdin heavy $
        testCLISucceeded
          ["dataize", "--locator=Q.simple", "--max-cycles=1", "--max-depth=1", "--partial", "--flat"]
          ["⟦ Δ ⤍ 01- ⟧"]
    it "in morph" $
      withStdin heavy $
        testCLISucceeded
          ["morph", "--locator=Q.simple", "--max-cycles=1", "--max-depth=1", "--partial", "--flat"]
          ["⟦ Δ ⤍ 01- ⟧"]

  describe "dataize" $ do
    it "prints help" $
      testCLISucceeded ["dataize", "--help"] ["Dataize the 𝜑-expression"]

    it "names every block of a --symbolic entry in its help" $
      testCLISucceeded
        ["dataize", "--help"]
        [ "\"dataize\""
        , "\"morph\""
        , "\"evaluate\""
        , "\"defer\""
        , "\"stay\""
        , "\"rewrite\""
        , "\"symbolize\""
        , "\"cast\""
        , "\"join\""
        ]

    it "dataizes simple expression" $
      withStdin "[[ D> 01- ]]" $
        testCLISucceeded ["dataize"] ["01-"]

    it "accepts --seed flag" $
      withStdin "[[ D> 01- ]]" $
        testCLISucceeded ["dataize", "--seed=7"] ["01-"]

    it "feeds an argument to a bare symbol and gets a new symbol, not ⊥" $
      withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
        hClose stream
        withStdin "⟦ x ↦ ⟦ λ ⤍ 𝜎1 ⟧, app ↦ Φ.x( k ↦ 01-:Δ ) ⟧" $
          testCLISucceeded
            [ "dataize"
            , "--locator=Q.app"
            , "--partial"
            , "--quiet"
            , "--sweet"
            , "--hide-rho"
            , "--minutes=" ++ path
            ]
            []
        protocol <- readProtocol path
        map (dropWhile (== ' ')) (lines protocol)
          `shouldContain` ["fed 𝜎2:λ ≔ 𝜎1:λ( k ↦ 01-:Δ )", "morphed 𝑛·0·2 ≔ 𝜎2:λ", "𝛿·0·1 ≔ 𝔻(𝜎2:λ)"]

    it "dispatches an attribute off a bare symbol and gets a new symbol, not a stop" $
      withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
        hClose stream
        withStdin "⟦ x ↦ ⟦ λ ⤍ 𝜎1 ⟧, app ↦ Φ.x.foo ⟧" $
          testCLISucceeded
            [ "dataize"
            , "--locator=Q.app"
            , "--partial"
            , "--quiet"
            , "--sweet"
            , "--hide-rho"
            , "--minutes=" ++ path
            ]
            []
        protocol <- readProtocol path
        map (dropWhile (== ' ')) (lines protocol)
          `shouldContain` ["opaque 𝜎2:λ ≔ 𝜎1:λ.foo", "morphed 𝑛·0·2 ≔ 𝜎2:λ", "𝛿·0·1 ≔ 𝔻(𝜎2:λ)"]

    it "dispatches an attribute off a bare symbol and writes the new symbol to the XML protocol" $
      withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
        hClose stream
        withStdin "⟦ x ↦ ⟦ λ ⤍ 𝜎1 ⟧, app ↦ Φ.x.foo ⟧" $
          testCLISucceeded
            [ "dataize"
            , "--locator=Q.app"
            , "--partial"
            , "--quiet"
            , "--sweet"
            , "--hide-rho"
            , "--protocol=" ++ path
            ]
            []
        protocol <- readProtocol path
        map (dropWhile (== ' ')) (lines protocol)
          `shouldContain` ["<opaque symbol=\"𝜎2\" of=\"𝜎1.foo\"/>", "<morphed meta=\"𝑛·0·2\">𝜎2</morphed>"]

    it "feeds a named argument to a bare symbol and writes it to the XML protocol" $
      withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
        hClose stream
        withStdin "⟦ x ↦ ⟦ λ ⤍ 𝜎1 ⟧, app ↦ Φ.x( k ↦ 01-:Δ ) ⟧" $
          testCLISucceeded
            [ "dataize"
            , "--locator=Q.app"
            , "--partial"
            , "--quiet"
            , "--sweet"
            , "--hide-rho"
            , "--protocol=" ++ path
            ]
            []
        protocol <- readProtocol path
        map (dropWhile (== ' ')) (lines protocol)
          `shouldContain` [ "<applied meta=\"𝑒·0·1\" of=\"𝜎1\"><datum attr=\"k\">01-</datum></applied>"
                          , "<fed symbol=\"𝜎2\" of=\"𝑒·0·1\"/>"
                          ]

    it "joins distinct fresh symbols from calls with different unread bindings" $
      withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
        hClose stream
        withLambdasOf
          ( T.pack
              "- λ: L_sent\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n- λ: L_fork\n  site: $.site🌵\n  dataize: {𝛿1: $.on🌵}\n  morph: {𝑛1: $.left🌵, 𝑛2: $.right🌵}\n  evaluate: {𝑛3: 𝑛1, 𝑛4: 𝑛2}\n  join: {'on': 𝛿1, left: 𝑛3, right: 𝑛4, otherwise: L_fork}\n"
          )
          $ \file ->
            withStdin
              "⟦ sent(ink) ↦ L_sent:λ, main ↦ ⟦ λ ⤍ L_fork, on🌵 ↦ 𝜎1:λ, left🌵 ↦ Φ.sent( ink ↦ ⟦ φ ↦ 2A-:Δ ⟧ ), right🌵 ↦ Φ.sent( ink ↦ ⟦ φ ↦ 2B-:Δ ⟧ ), site🌵 ↦ 01-:Δ ⟧ ⟧"
              $ runCLI
                [ "dataize"
                , "--cheat"
                , "--partial"
                , "--acyclic"
                , "--max-loops=0"
                , "--max-seconds=5"
                , "--quiet"
                , "--symbolic=" ++ file
                , "--locator=Q.main"
                , "--protocol=" ++ path
                ]
        protocol <- readProtocol path
        filter
          (\record -> any (`isPrefixOf` record) ["<minted ", "<joined "])
          (map (dropWhile (== ' ')) (lines protocol))
          `shouldBe` [ "<minted symbol=\"𝜎2\"/>"
                     , "<minted symbol=\"𝜎3\"/>"
                     , "<joined symbol=\"𝜎4\" on=\"𝛿1·1\" left=\"𝜎2\" right=\"𝜎3\"/>"
                     ]

    it "prints a residue no longer after twelve rounds that hold their argument twice than after one"
      $ withLambdasOf
        ( T.pack
            "- λ: L_pick\n  dataize: {𝛿1: $.on}\n  join: {'on': 𝛿1, left: $.left, right: $.right, otherwise: L_fork}\n"
        )
      $ \file -> do
        let rounds :: Int -> IO Int
            rounds count =
              length . lines . fst
                <$> withStdin
                  ( "⟦ pair(l, r) ↦ ⟦ v ↦ ⟦⟧ ⟧, one(p) ↦ ⟦ u ↦ 01-:Δ ⟧, two(p) ↦ ⟦ u ↦ 02-:Δ ⟧, step(acc) ↦ ⟦ k ↦ Φ.step( acc ↦ Φ.pair( l ↦ ξ.acc, r ↦ ξ.acc ).v ), pick ↦ ⟦ λ ⤍ L_pick, ρ ↦ ∅, on ↦ 𝜎1:λ, left ↦ Φ.one( p ↦ ξ.ρ.acc ), right ↦ Φ.two( p ↦ ξ.ρ.acc ) ⟧ ⟧, app ↦ Φ.step( acc ↦ ⟦⟧ )"
                      ++ concat (replicate count ".k")
                      ++ ".pick.u ⟧"
                  )
                  ( withStdout
                      ( runCLI
                          ["dataize", "--partial", "--sweet", "--max-memory=2G", "--symbolic=" ++ file, "--locator=Q.app"]
                      )
                  )
        short <- rounds 1
        rounds 12 >>= (`shouldBe` short)

    it "keeps unread arguments lazy when the rule reads another argument" $
      withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
        hClose stream
        withLambdasOf
          ( T.pack
              "- λ: L_sent\n  dataize: {𝛿1: $.shade}\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n- λ: L_untouched\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n- λ: L_fork\n  site: $.site🌵\n  dataize: {𝛿1: $.on🌵}\n  morph: {𝑛1: $.left🌵, 𝑛2: $.right🌵}\n  evaluate: {𝑛3: 𝑛1, 𝑛4: 𝑛2}\n  join: {'on': 𝛿1, left: 𝑛3, right: 𝑛4, otherwise: L_fork}\n"
          )
          $ \file ->
            withStdin
              "⟦ sent(shade, ink) ↦ L_sent:λ, untouched ↦ L_untouched:λ, main ↦ ⟦ λ ⤍ L_fork, on🌵 ↦ 𝜎1:λ, left🌵 ↦ Φ.sent( shade ↦ 4D-:Δ, ink ↦ Φ.untouched.φ ), right🌵 ↦ Φ.sent( shade ↦ 4D-:Δ, ink ↦ ⟦ φ ↦ 2B-:Δ ⟧ ), site🌵 ↦ 01-:Δ ⟧ ⟧"
              $ runCLI
                [ "dataize"
                , "--cheat"
                , "--partial"
                , "--acyclic"
                , "--max-loops=0"
                , "--max-seconds=5"
                , "--quiet"
                , "--symbolic=" ++ file
                , "--locator=Q.main"
                , "--protocol=" ++ path
                ]
        protocol <- readProtocol path
        filter
          (\record -> any (`isPrefixOf` record) ["<minted ", "<joined "])
          (map (dropWhile (== ' ')) (lines protocol))
          `shouldBe` [ "<minted symbol=\"𝜎2\">4D-</minted>"
                     , "<minted symbol=\"𝜎3\">4D-</minted>"
                     , "<joined symbol=\"𝜎4\" on=\"𝛿1·1\" left=\"𝜎2\" right=\"𝜎3\"/>"
                     ]

    it "writes the symbol a renamed answer mints to the XML protocol with the operands it stands for" $
      withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
        hClose stream
        withLambdasOf
          ( T.pack
              "- λ: L_not\n  dataize: {𝛿1: $.x}\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n- λ: L_and\n  dataize: {𝛿1: $.a, 𝛿2: $.b}\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
          )
          $ \file ->
            withStdin
              "⟦ not ↦ ⟦ λ ⤍ L_not, x ↦ ∅ ⟧, and ↦ ⟦ λ ⤍ L_and, a ↦ ∅, b ↦ ∅ ⟧, app ↦ Φ.and( a ↦ Φ.not( x ↦ ⟦ λ ⤍ 𝜎1 ⟧ ), b ↦ Φ.not( x ↦ ⟦ λ ⤍ 𝜎2 ⟧ ) ) ⟧"
              $ testCLISucceeded
                [ "dataize"
                , "--symbolic=" ++ file
                , "--locator=Q.app"
                , "--acyclic"
                , "--partial"
                , "--quiet"
                , "--sweet"
                , "--hide-rho"
                , "--protocol=" ++ path
                ]
                []
        protocol <- readProtocol path
        map (dropWhile (== ' ')) (lines protocol) `shouldContain` ["<minted symbol=\"𝜎4\">𝜎2</minted>"]

    it
      "writes the symbol a renamed answer joins to the XML protocol with its renamed condition and sides"
      $ withTempFile "protocolXXXXXX.xml"
      $ \(path, stream) -> do
        hClose stream
        withLambdasOf
          ( T.pack
              "- λ: L_fork\n  dataize: {𝛿1: $.on🌵}\n  morph: {𝑛1: $.left🌵, 𝑛2: $.right🌵}\n  evaluate: {𝑛3: 𝑛1, 𝑛4: 𝑛2}\n  join: {'on': 𝛿1, left: 𝑛3, right: 𝑛4, otherwise: L_fork}\n- λ: L_and\n  dataize: {𝛿1: $.a, 𝛿2: $.b}\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
          )
          $ \file ->
            withStdin
              "⟦ f ↦ ⟦ λ ⤍ L_fork, on🌵 ↦ ∅, left🌵 ↦ ⟦ λ ⤍ 𝜎1 ⟧, right🌵 ↦ ⟦ λ ⤍ 𝜎2 ⟧ ⟧, and ↦ ⟦ λ ⤍ L_and, a ↦ ∅, b ↦ ∅ ⟧, app ↦ Φ.and( a ↦ Φ.f( on🌵 ↦ ⟦ λ ⤍ 𝜎3 ⟧ ), b ↦ Φ.f( on🌵 ↦ ⟦ λ ⤍ 𝜎4 ⟧ ) ) ⟧"
              $ testCLISucceeded
                [ "dataize"
                , "--symbolic=" ++ file
                , "--locator=Q.app"
                , "--acyclic"
                , "--partial"
                , "--quiet"
                , "--sweet"
                , "--hide-rho"
                , "--protocol=" ++ path
                ]
                []
        protocol <- readProtocol path
        map (dropWhile (== ' ')) (lines protocol)
          `shouldContain` ["<joined symbol=\"𝜎6\" on=\"𝜎4\" left=\"𝜎1\" right=\"𝜎2\"/>"]

    it "writes the symbol a renamed answer joins to the XML protocol with the sides of its own firing" $
      withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
        hClose stream
        withLambdasOf
          ( T.pack
              "- λ: L_fork\n  dataize: {𝛿1: $.on🌵}\n  morph: {𝑛1: $.left🌵, 𝑛2: $.right🌵}\n  evaluate: {𝑛3: 𝑛1, 𝑛4: 𝑛2}\n  join: {'on': 𝛿1, left: 𝑛3, right: 𝑛4, otherwise: L_fork}\n- λ: L_and\n  dataize: {𝛿1: $.a, 𝛿2: $.b}\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
          )
          $ \file ->
            withStdin
              "⟦ f ↦ ⟦ λ ⤍ L_fork, on🌵 ↦ ∅, left🌵 ↦ ∅, right🌵 ↦ ∅ ⟧, and ↦ ⟦ λ ⤍ L_and, a ↦ ∅, b ↦ ∅ ⟧, app ↦ Φ.and( a ↦ Φ.f( on🌵 ↦ ⟦ Δ ⤍ 01- ⟧, left🌵 ↦ ⟦ λ ⤍ 𝜎1 ⟧, right🌵 ↦ ⟦ λ ⤍ 𝜎2 ⟧ ), b ↦ Φ.f( on🌵 ↦ ⟦ Δ ⤍ 01- ⟧, left🌵 ↦ ⟦ λ ⤍ 𝜎3 ⟧, right🌵 ↦ ⟦ λ ⤍ 𝜎4 ⟧ ) ) ⟧"
              $ testCLISucceeded
                [ "dataize"
                , "--symbolic=" ++ file
                , "--locator=Q.app"
                , "--acyclic"
                , "--partial"
                , "--quiet"
                , "--sweet"
                , "--hide-rho"
                , "--protocol=" ++ path
                ]
                []
        protocol <- readProtocol path
        map (dropWhile (== ' ')) (lines protocol)
          `shouldContain` ["<joined symbol=\"𝜎6\" on=\"01-\" left=\"𝜎3\" right=\"𝜎4\"/>"]

    it "writes the symbol a renamed answer joins with a terminator of its own to the XML protocol" $
      withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
        hClose stream
        withLambdasOf
          ( T.pack
              "- λ: L_fork\n  dataize: {𝛿1: $.on🌵}\n  morph: {𝑛1: $.left🌵, 𝑛2: $.right🌵}\n  evaluate: {𝑛3: 𝑛1, 𝑛4: 𝑛2}\n  join: {'on': 𝛿1, left: 𝑛3, right: 𝑛4, otherwise: L_fork}\n- λ: L_and\n  dataize: {𝛿1: $.a, 𝛿2: $.b}\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
          )
          $ \file ->
            withStdin
              "⟦ f ↦ ⟦ λ ⤍ L_fork, on🌵 ↦ ∅, left🌵 ↦ ⊥, right🌵 ↦ ⟦ λ ⤍ 𝜎2 ⟧ ⟧, and ↦ ⟦ λ ⤍ L_and, a ↦ ∅, b ↦ ∅ ⟧, app ↦ Φ.and( a ↦ Φ.f( on🌵 ↦ ⟦ λ ⤍ 𝜎3 ⟧ ), b ↦ Φ.f( on🌵 ↦ ⟦ λ ⤍ 𝜎4 ⟧ ) ) ⟧"
              $ testCLISucceeded
                [ "dataize"
                , "--symbolic=" ++ file
                , "--locator=Q.app"
                , "--acyclic"
                , "--partial"
                , "--quiet"
                , "--sweet"
                , "--hide-rho"
                , "--protocol=" ++ path
                ]
                []
        protocol <- readProtocol path
        map (dropWhile (== ' ')) (lines protocol)
          `shouldContain` ["<joined symbol=\"𝜎7\" on=\"𝜎4\" left=\"𝜎8\" right=\"𝜎2\" terminator=\"𝜎8\"/>"]

    it "defines the datum of a renamed symbol before the answer uses it" $
      withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
        hClose stream
        withLambdasOf
          ( T.pack
              "- λ: L_add\n  dataize:\n    𝛿1: $.x\n    𝛿2: $.y\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n- λ: L_h\n  morph:\n    𝑛1: $.c\n    𝑛2: ⟦ Δ ⤍ 05- ⟧\n  symbolize:\n    𝑛3: 𝑛2\n  𝑛: ⟦ got ↦ Φ.add( x ↦ 𝑛1, y ↦ 𝑛3 ), raw ↦ 𝑛3 ⟧\n- λ: L_hold\n  morph:\n    𝑛1: $.k1.got\n    𝑛2: $.k2.got\n  evaluate:\n    𝑛3: 𝑛1\n    𝑛4: 𝑛2\n  𝑛: ⟦ out ↦ ⟦ x ↦ 𝑛3, y ↦ 𝑛4 ⟧ ⟧\n"
          )
          $ \file ->
            withStdin
              "⟦ add(x, y) ↦ ⟦ λ ⤍ L_add ⟧, h(c) ↦ ⟦ λ ⤍ L_h ⟧, go ↦ ⟦ λ ⤍ L_hold, k1 ↦ Φ.h( c ↦ ⟦ λ ⤍ 𝜎1 ⟧ ), k2 ↦ Φ.h( c ↦ ⟦ λ ⤍ 𝜎2 ⟧ ) ⟧, app ↦ Φ.go.out ⟧"
              $ testCLISucceeded
                [ "morph"
                , "--symbolic=" ++ file
                , "--locator=Q.app"
                , "--acyclic"
                , "--quiet"
                , "--sweet"
                , "--hide-rho"
                , "--protocol=" ++ path
                ]
                []
        protocol <- readProtocol path
        takeWhile (not . isPrefixOf "<renamed ") (map (dropWhile (== ' ')) (lines protocol))
          `shouldContain` ["<symbolized symbol=\"𝜎4\">05-</symbolized>"]

    it "writes no minted record for a symbol a renamed answer holds in place of a datum it symbolized" $
      withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
        hClose stream
        withLambdasOf
          ( T.pack
              "- λ: L_not\n  dataize: {𝛿1: $.x}\n  morph: {𝑛1: $.y}\n  symbolize: {𝑛2: 𝑛1}\n  𝑛: ⟦ φ ↦ 𝑛2 ⟧\n- λ: L_and\n  dataize: {𝛿1: $.a, 𝛿2: $.b}\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
          )
          $ \file ->
            withStdin
              "⟦ not ↦ ⟦ λ ⤍ L_not, x ↦ ∅, y ↦ ⟦ φ ↦ 01-:Δ ⟧ ⟧, and ↦ ⟦ λ ⤍ L_and, a ↦ ∅, b ↦ ∅ ⟧, app ↦ Φ.and( a ↦ Φ.not( x ↦ ⟦ λ ⤍ 𝜎1 ⟧ ), b ↦ Φ.not( x ↦ ⟦ λ ⤍ 𝜎2 ⟧ ) ) ⟧"
              $ testCLISucceeded
                [ "dataize"
                , "--symbolic=" ++ file
                , "--locator=Q.app"
                , "--acyclic"
                , "--partial"
                , "--quiet"
                , "--sweet"
                , "--hide-rho"
                , "--protocol=" ++ path
                ]
                []
        protocol <- readProtocol path
        filter ("<minted symbol=\"𝜎4\"" `isPrefixOf`) (map (dropWhile (== ' ')) (lines protocol))
          `shouldBe` []

    it "fails to dataize an empty object, which dataizes the terminator ⊥" $
      withStdin "[[ ]]" $
        testCLIFailed ["dataize"] ["terminator ⊥"]

    it "fails with negative --max-steps" $
      withStdin "[[ D> 01- ]]" $
        testCLIFailed ["dataize", "--max-steps=-1"] ["--max-steps must be positive"]

    it "fails on --max-steps instead of dataizing forever" $
      loopingLambdas $ \endless ->
        withStdin "⟦ @ ↦ ⟦ λ ⤍ L_loop ⟧ ⟧" $
          testCLIFailed
            ["dataize", "--symbolic=" ++ endless, "--max-steps=40"]
            ["[ERROR]: Morphing did not finish before reaching the limit of steps: --max-steps=40"]

    it "parks --max-steps on a residual with --partial" $
      loopingLambdas $ \endless ->
        withStdin "⟦ @ ↦ ⟦ λ ⤍ L_loop ⟧ ⟧" $
          testCLISucceeded
            ["dataize", "--symbolic=" ++ endless, "--max-steps=40", "--partial", "--flat", "--hide-rho"]
            ["⟦ λ ⤍ L_loop ⟧"]

    it "fails on --max-firings before --max-steps is spent" $
      loopingLambdas $ \endless ->
        withStdin "⟦ @ ↦ ⟦ λ ⤍ L_loop ⟧ ⟧" $
          testCLIFailed
            ["dataize", "--symbolic=" ++ endless, "--max-steps=400", "--max-firings=5"]
            ["[ERROR]: Evaluation did not finish before reaching the limit of firings: --max-firings=5"]

    describe "--acyclic" $ do
      let circling = "⟦ cyc ↦ ⟦ x ↦ ∅, φ ↦ Φ.cyc( x ↦ ξ.x ) ⟧, t ↦ Φ.cyc( x ↦ ⟦⟧ ) ⟧"
      it "spends the whole budget and fails on the limit without the flag" $
        withStdin circling $
          testCLIFailed
            ["dataize", "--locator=Q.t", "--max-steps=40"]
            ["[ERROR]: Morphing did not finish before reaching the limit of steps: --max-steps=40"]

      it "answers the copy it came back to with a symbol with the flag" $
        withStdin circling $
          testCLISucceeded
            ["dataize", "--locator=Q.t", "--acyclic", "--max-steps=4000"]
            ["40-45-00-00-00-00-00-00"]

      it "answers the same with --partial" $
        withStdin circling $
          testCLISucceeded
            ["dataize", "--locator=Q.t", "--acyclic", "--partial", "--max-steps=4000", "--flat", "--hide-rho"]
            ["40-45-00-00-00-00-00-00"]

      it "writes the cut to the protocol where the formation would have opened" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withStdin circling $
            testCLISucceeded
              [ "dataize"
              , "--locator=Q.t"
              , "--acyclic"
              , "--partial"
              , "--minutes=" ++ path
              , "--sweet"
              , "--hide-rho"
              , "--flat"
              , "--quiet"
              ]
              []
          records <- readProtocol path
          lines records
            `shouldBe` [ "𝔻(Φ.t):"
                       , "  𝕄(Φ.t):"
                       , "    remembered 𝑛·0·1 ≡ Φ.cyc  # ⟦ x ↦ ∅, φ ↦ Φ.cyc( x ↦ x ) ⟧"
                       , "    𝑛·0·2 ≔ Φ.cyc( x ↦ ⟦⟧ )"
                       , "    𝑛·0·3 ≔ ⟦ φ ↦ Φ.cyc( x ↦ x ), x ↦ ⟦⟧ ⟧"
                       , "    remembered 𝑛·0·3 ≡ 𝑛·0·1( x ↦ ⟦⟧ )"
                       , "    morphed 𝑛·0·4 ≔ 𝑛·0·3"
                       , "  boxed 𝑛·0·5 ≔ 𝑛·0·4.φ"
                       , "  normalized 𝑛·0·6 ≔ 𝑛·0·2  # 𝑛·0·5"
                       , "  𝕄(𝑛·0·5):"
                       , "    𝑛·0·7 ≔ Φ.cyc( x ↦ ⟦⟧ )"
                       , "    𝑛·0·8 ≔ ⟦ φ ↦ Φ.cyc( x ↦ x ), x ↦ ⟦⟧ ⟧"
                       , "    morphed 𝑛·0·9 ≔ 𝑛·0·8"
                       , "  recalled 𝑛·0·3 ⇒ 𝑛·0·1( x ↦ ⟦⟧ )"
                       , "  recalled 𝑛·0·1 ⇒ Φ.cyc"
                       , "  𝕄(𝑛·0·9.x):"
                       , "    morphed 𝑛·0·10 ≔ ⟦⟧"
                       , "  looped 𝜎1 ≔ Φ.cyc( x ↦ 𝑛·0·10 )  # 𝔻(𝑛·0·5), repeats 𝑛·0·9"
                       , "  𝛿·0·1 ≔ 𝔻(𝜎1:λ)"
                       ]

      it "remembers a fact a defer line met in silence before recalling it at the cut" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withLambdasOf
            (T.pack "- λ: L_two\n  morph: {𝑛1: $.v}\n  defer: {𝑛2: 𝑛1}\n  𝑛: ⟦ z ↦ Φ.fun( x ↦ ⟦ ⟧ ) ⟧\n")
            $ \file ->
              withStdin
                "⟦ box(a) ↦ ⟦ φ ↦ ξ.a ⟧, two(v, w) ↦ ⟦ λ ⤍ L_two ⟧, fun(x) ↦ ⟦ φ ↦ Φ.fun( x ↦ ξ.x ), g ↦ ⟦ ⟧ ⟧, app ↦ Φ.two( v ↦ Φ.box( a ↦ Φ.fun( x ↦ ⟦ ⟧ ) ), w ↦ ⟦ ⟧ ).z ⟧"
                $ testCLISucceeded
                  [ "dataize"
                  , "--symbolic=" ++ file
                  , "--locator=Q.app"
                  , "--acyclic"
                  , "--partial"
                  , "--minutes=" ++ path
                  , "--sweet"
                  , "--hide-rho"
                  , "--quiet"
                  ]
                  []
          records <- readProtocol path
          filter
            (\line -> any (`isPrefixOf` line) ["remembered 𝑛·0·7", "remembered 𝑛·0·9", "recalled"])
            (map (dropWhile (== ' ')) (lines records))
            `shouldBe` [ "remembered 𝑛·0·7 ≡ Φ.fun  # ⟦ x ↦ ∅, φ ↦ Φ.fun( x ↦ x ), g ↦ ⟦⟧ ⟧"
                       , "remembered 𝑛·0·9 ≡ 𝑛·0·7( x ↦ ⟦⟧ )"
                       , "recalled 𝑛·0·9 ⇒ 𝑛·0·7( x ↦ ⟦⟧ )"
                       , "recalled 𝑛·0·7 ⇒ Φ.fun"
                       ]

      it "writes the cut to the XML protocol with the formation in an element of its own" $
        withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
          hClose stream
          withStdin circling $
            testCLISucceeded
              [ "dataize"
              , "--locator=Q.t"
              , "--acyclic"
              , "--partial"
              , "--protocol=" ++ path
              , "--sweet"
              , "--hide-rho"
              , "--flat"
              , "--quiet"
              ]
              []
          records <- readProtocol path
          lines records
            `shouldBe` [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                       , "<dataize at=\"Φ.t\">"
                       , "  <morph at=\"Φ.t\">"
                       , "    <remembered meta=\"𝑛·0·1\" as=\"Φ.cyc\"/>"
                       , "    <formed meta=\"𝑒·0·1\"/>"
                       , "    <applied meta=\"𝑛·0·2\" by=\"morph\" at=\"Φ.t\" of=\"Φ.cyc\"><meta attr=\"x\">𝑒·0·1</meta></applied>"
                       , "    <formed meta=\"𝑛·0·3\" of=\"Φ.cyc\"><meta attr=\"x\">𝑒·0·1</meta></formed>"
                       , "    <applied meta=\"𝑒·0·2\" of=\"𝑛·0·1\"><meta attr=\"x\">𝑒·0·1</meta></applied>"
                       , "    <remembered of=\"𝑛·0·3\" as=\"𝑒·0·2\"/>"
                       , "    <morphed meta=\"𝑛·0·4\">𝑛·0·3</morphed>"
                       , "  </morph>"
                       , "  <boxed meta=\"𝑛·0·5\">𝑛·0·4.φ</boxed>"
                       , "  <applied meta=\"𝑒·0·3\" of=\"𝑛·0·2\"><meta attr=\"ρ\">𝑛·0·2</meta></applied>"
                       , "  <normalized meta=\"𝑛·0·6\" of=\"𝑛·0·5\">𝑒·0·3</normalized>"
                       , "  <morph at=\"𝑛·0·5\">"
                       , "    <applied meta=\"𝑛·0·7\" by=\"morph\" at=\"𝑛·0·5\" of=\"Φ.cyc\"><meta attr=\"x\">𝑒·0·1</meta></applied>"
                       , "    <formed meta=\"𝑛·0·8\" of=\"Φ.cyc\"><meta attr=\"x\">𝑒·0·1</meta></formed>"
                       , "    <morphed meta=\"𝑛·0·9\">𝑛·0·8</morphed>"
                       , "  </morph>"
                       , "  <recalled of=\"𝑛·0·3\" as=\"𝑒·0·2\"/>"
                       , "  <recalled of=\"𝑛·0·1\" as=\"Φ.cyc\"/>"
                       , "  <morph at=\"𝑛·0·9.x\">"
                       , "    <morphed meta=\"𝑛·0·10\">𝑒·0·1</morphed>"
                       , "  </morph>"
                       , "  <looped symbol=\"𝜎1\" by=\"dataize\" at=\"𝑛·0·5\" of=\"𝑛·0·9\" object=\"Φ.cyc\"><with><meta attr=\"x\">𝑛·0·10</meta></with></looped>"
                       , "  <manufactured meta=\"𝛿·0·1\">𝜎1</manufactured>"
                       , "</dataize>"
                       ]

      it "names a cut on a copy of an object with a void φ by the copy it answered" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withLambdasOf (T.pack "- λ: L_ezh\n  𝑛: Φ.num( φ ↦ ⟦ λ ⤍ L_ezh, s ↦ ⟦ λ ⤍ 𝜎 ⟧ ⟧ )\n") $ \file ->
            withStdin "⟦ num ↦ ⟦ φ ↦ ∅ ⟧, app ↦ Φ.num( φ ↦ ⟦ λ ⤍ L_ezh, s ↦ ⟦⟧ ⟧ ) ⟧" $
              testCLISucceeded
                [ "dataize"
                , "--symbolic=" ++ file
                , "--locator=Q.app"
                , "--acyclic"
                , "--partial"
                , "--minutes=" ++ path
                , "--sweet"
                , "--hide-rho"
                , "--quiet"
                ]
                []
          records <- readProtocol path
          lines records `shouldContain` ["  looped 𝜎3 ≔ 𝑛·2·7  # 𝔻(𝑛·0·7), repeats 𝑛·1·7"]

      it "names the object of a cut on a copy of an object with a void φ in the XML protocol" $
        withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
          hClose stream
          withLambdasOf (T.pack "- λ: L_ezh\n  𝑛: Φ.num( φ ↦ ⟦ λ ⤍ L_ezh, s ↦ ⟦ λ ⤍ 𝜎 ⟧ ⟧ )\n") $ \file ->
            withStdin "⟦ num ↦ ⟦ φ ↦ ∅ ⟧, app ↦ Φ.num( φ ↦ ⟦ λ ⤍ L_ezh, s ↦ ⟦⟧ ⟧ ) ⟧" $
              testCLISucceeded
                [ "dataize"
                , "--symbolic=" ++ file
                , "--locator=Q.app"
                , "--acyclic"
                , "--partial"
                , "--protocol=" ++ path
                , "--sweet"
                , "--hide-rho"
                , "--quiet"
                ]
                []
          records <- readProtocol path
          lines records
            `shouldContain` ["  <looped symbol=\"𝜎3\" by=\"dataize\" at=\"𝑛·0·7\" of=\"𝑛·1·7\" object=\"𝑛·2·7\"/>"]

      it "refuses a value given to the flag" $
        withStdin "⟦ t ↦ ⟦ Δ ⤍ 01-02 ⟧ ⟧" $
          testCLIFailed ["dataize", "--locator=Q.t", "--acyclic=sure"] ["Invalid option `--acyclic=sure'"]

      it "answers a terminating program the same way with the flag" $
        withStdin "⟦ t ↦ ⟦ Δ ⤍ 01-02 ⟧ ⟧" $
          testCLISucceeded ["dataize", "--locator=Q.t", "--acyclic"] ["01-02"]

    describe "--max-loops" $ do
      let once =
            "⟦ f ↦ ⟦ x ↦ ∅, φ ↦ ξ.x.again ⟧, start ↦ ⟦ again ↦ Φ.f( x ↦ Φ.stop( v ↦ Φ.start ) ) ⟧, stop ↦ ⟦ v ↦ ∅, again ↦ ⟦ Δ ⤍ 01- ⟧ ⟧, t ↦ Φ.f( x ↦ Φ.start ) ⟧"
      it "lets a recursion that stops after one round through without the flag" $
        withStdin once $
          testCLISucceeded
            ["dataize", "--locator=Q.t", "--acyclic"]
            ["01-"]

      it "dataizes a recursion that stops after one round with --max-loops=1" $
        withStdin once $
          testCLISucceeded ["dataize", "--locator=Q.t", "--acyclic", "--max-loops=1"] ["01-"]

      it "cuts a recursion that never stops with --max-loops=1" $
        withStdin "⟦ cyc ↦ ⟦ x ↦ ∅, φ ↦ Φ.cyc( x ↦ ξ.x ) ⟧, t ↦ Φ.cyc( x ↦ ⟦⟧ ) ⟧" $
          testCLISucceeded
            ["dataize", "--locator=Q.t", "--acyclic", "--max-loops=1", "--max-steps=4000"]
            ["40-45-00-00-00-00-00-00"]

      describe "over a recursion that takes an attribute off its own call" $ do
        let world =
              "⟦ num(φ) ↦ ⟦ gt(ρ, b) ↦ L_gt:λ, plus(ρ, b) ↦ L_plus:λ ⟧, seq(i) ↦ ⟦ φ ↦ Φ.num( φ ↦ 𝜎1:λ ).gt( b ↦ i ).if( left ↦ Φ.seq( i ↦ i.plus( b ↦ Φ.num( φ ↦ 01-:Δ ) ) ).plus( b ↦ Φ.num( φ ↦ 01-:Δ ) ), right ↦ i ) ⟧, app ↦ Φ.seq( i ↦ Φ.num( φ ↦ 00-:Δ ) ) ⟧"
            atoms =
              T.pack
                "- λ: L_gt\n  dataize: {𝛿1: $.b}\n  𝑛: ⟦ if ↦ ⟦ λ ⤍ L_fork, left ↦ ∅, right ↦ ∅, on🌵 ↦ ⟦ λ ⤍ 𝜎 ⟧, left🌵 ↦ ξ.left, right🌵 ↦ ξ.right ⟧ ⟧\n- λ: L_fork\n  morph: {𝑛1: $.left🌵, 𝑛2: $.right🌵}\n  evaluate: {𝑛3: 𝑛1, 𝑛4: 𝑛2}\n  symbolize: {𝑛5: 𝑛3, 𝑛6: 𝑛4}\n  cast: {𝑛7: 𝑛5, 𝑛8: 𝑛6}\n  join: {'on': $.on🌵, left: 𝑛7, right: 𝑛8, otherwise: L_fork}\n- λ: L_plus\n  dataize: {𝛿1: $.ρ}\n  𝑛: Φ.num( φ ↦ ⟦ λ ⤍ 𝜎 ⟧ )\n"
        it "cuts the recursion by --max-loops, not by --max-steps" $
          withLambdasOf atoms $ \file ->
            withStdin world $
              testCLISucceeded
                [ "dataize"
                , "--symbolic=" ++ file
                , "--locator=Q.app"
                , "--acyclic"
                , "--max-loops=1"
                , "--partial"
                , "--cheat"
                , "--max-steps=1000"
                , "--max-firings=50"
                ]
                ["40-45-00-00-00-00-00-00"]
        it "writes the cut of the dispatch off the copy that repeats one above" $
          withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
            hClose stream
            withLambdasOf atoms $ \file ->
              withStdin world $
                testCLISucceeded
                  [ "dataize"
                  , "--symbolic=" ++ file
                  , "--locator=Q.app"
                  , "--acyclic"
                  , "--max-loops=1"
                  , "--partial"
                  , "--cheat"
                  , "--quiet"
                  , "--sweet"
                  , "--hide-rho"
                  , "--minutes=" ++ path
                  ]
                  []
            records <- map (dropWhile (== ' ')) . lines <$> readProtocol path
            records `shouldContain` ["looped 𝜎5 ≔ 𝑛·2·13.plus  # repeats 𝑛·0·17"]

      describe "over a world whose levels share the value below them twice" $ do
        let level :: String -> String
            level inner =
              "⟦ ρ ↦ ∅, x ↦ ∅, l ↦ ⟦ ρ ↦ ∅, x ↦ ∅, y ↦ ∅, m ↦ ⟦ ρ ↦ ∅, f ↦ ⟦ λ ⤍ L_f, ρ ↦ ∅ ⟧ ⟧ ⟧( x ↦ ξ.x, y ↦ ξ.x ).m ⟧( x ↦ "
                ++ inner
                ++ " ).l"
            world = "⟦ mk ↦ " ++ iterate level "⟦ ρ ↦ ∅ ⟧" !! 24 ++ ", app ↦ Φ.mk.f ⟧"
            atoms = T.pack "- λ: L_f\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
            triple :: String -> String
            triple target =
              "⟦ dataized(target, big) ↦ L_dataized:λ, peek(target) ↦ L_peek:λ, p ↦ ⟦ a ↦ Φ.dataized( target ↦ Φ.u, big ↦ Φ.mk.f ), b ↦ Φ.peek( target ↦ Φ.v ), c ↦ Φ.dataized( target ↦ Φ."
                ++ target
                ++ ", big ↦ Φ.mk.f ), λ ⤍ L_triple ⟧.φ, u ↦ ⟦ λ ⤍ 𝜎1 ⟧, v ↦ ⟦ λ ⤍ 𝜎2 ⟧, w ↦ ⟦ λ ⤍ 𝜎1 ⟧, mk ↦ "
                ++ iterate level "⟦ ρ ↦ ∅ ⟧" !! 30
                ++ " ⟧"
            firings =
              T.pack
                "- λ: L_dataized\n  dataize: {𝛿1: $.target}\n  morph: {𝑛1: $.big}\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n- λ: L_peek\n  dataize: {𝛿1: $.target}\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n- λ: L_triple\n  morph: {𝑛1: $.a, 𝑛2: $.b, 𝑛3: $.c}\n  evaluate: {𝑛4: 𝑛1, 𝑛5: 𝑛2, 𝑛6: 𝑛3}\n  𝑛: ⟦ φ ↦ ⟦ a ↦ 𝑛4, b ↦ 𝑛5, c ↦ 𝑛6 ⟧ ⟧\n"
            recorded :: String -> IO (Maybe [String])
            recorded target =
              timeout 60000000 $
                withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
                  hClose stream
                  withLambdasOf firings $ \file ->
                    withStdin (triple target) $
                      testCLISucceeded
                        [ "dataize"
                        , "--symbolic=" ++ file
                        , "--locator=Q.p"
                        , "--acyclic"
                        , "--max-loops=1"
                        , "--partial"
                        , "--cheat"
                        , "--sweet"
                        , "--hide-rho"
                        , "--max-cycles=1000"
                        , "--minutes=" ++ path
                        ]
                        ["⊥"]
                  map (dropWhile (== ' ')) . lines <$> readProtocol path
        it "fires the atom without walking the shared values as a tree" $
          timeout
            60000000
            ( withLambdasOf atoms $ \file ->
                withStdin world $
                  testCLISucceeded
                    [ "dataize"
                    , "--symbolic=" ++ file
                    , "--locator=Q.app"
                    , "--acyclic"
                    , "--max-loops=1"
                    , "--max-cycles=1000"
                    ]
                    ["40-45-00-00-00-00-00-00"]
            )
            >>= (`shouldBe` Just ())
        it "takes the answer of a kindred firing without walking the shared values as a tree" $
          recorded "v"
            >>= (`shouldSatisfy` maybe False (elem "renamed 𝑛·1·14 ⇛ 𝜎5:λ  # from 𝑛·1·5, 𝜎1 as 𝜎2, 𝜎3 as 𝜎5"))
        it "takes the answer of a firing of the same operands without walking the shared values as a tree" $
          recorded "w" >>= (`shouldSatisfy` maybe False (elem "recalled 𝑛·1·5 ⇒ 𝜎3:λ"))

      describe "over a join whose sides hold the level below them twice" $
        it "abridges the protocol without walking the shared sides as a tree" $ do
          let level :: Int -> String
              level index =
                printf
                  "g%d(x, y) ↦ ⟦ go ↦ Φ.g%d( x ↦ Φ.pair( l ↦ ξ.x, r ↦ ξ.x ), y ↦ Φ.pair( l ↦ ξ.y, r ↦ ξ.y ) ).go ⟧, "
                  index
                  (pred index)
              world :: Int -> String
              world depth =
                "⟦ pair(l, r) ↦ L_pair:λ, pick(on, a, b) ↦ L_pick:λ, g0(x, y) ↦ ⟦ go ↦ Φ.pick( on ↦ 𝜎1:λ, a ↦ ξ.x, b ↦ ξ.y ).l ⟧, "
                  ++ concatMap level [1 .. depth]
                  ++ printf "app ↦ Φ.g%d( x ↦ 𝜎2:λ, y ↦ 𝜎3:λ ).go ⟧" depth
              atoms =
                T.pack
                  "- λ: L_pick\n  dataize: {𝛿1: $.on}\n  morph: {𝑛1: $.a, 𝑛2: $.b}\n  join: {'on': 𝛿1, left: 𝑛1, right: 𝑛2}\n"
              spent :: Int -> IO Int64
              spent depth =
                withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
                  hClose stream
                  opening <- getAllocationCounter
                  withLambdasOf atoms $ \file ->
                    withStdin (world depth) $
                      testCLISucceeded
                        [ "morph"
                        , "--symbolic=" ++ file
                        , "--locator=Q.app"
                        , "--acyclic"
                        , "--partial"
                        , "--quiet"
                        , "--hide-rho"
                        , "--max-memory=2G"
                        , "--minutes=" ++ path
                        , "--abridged=100"
                        ]
                        []
                  closing <- getAllocationCounter
                  pure (opening - closing)
          small <- spent 8
          large <- spent 16
          large `shouldSatisfy` (< 4 * small)

      describe "over a recursion that hands its own growing call to an atom" $ do
        let world =
              "⟦ go(x) ↦ ⟦ λ ⤍ L_go ⟧, seq(i) ↦ ⟦ ok ↦ Φ.go( x ↦ Φ.seq( i ↦ i.next ).ok ) ⟧, app ↦ Φ.seq( i ↦ 𝜎1:λ ).ok ⟧"
            atoms = T.pack "- λ: L_go\n  morph: {𝑛1: $.x}\n  𝑛: 𝑛1\n"
        it "cuts the recursion by --max-loops, not by --max-steps" $
          withLambdasOf atoms $ \file ->
            withStdin world $
              testCLISucceeded
                [ "dataize"
                , "--symbolic=" ++ file
                , "--locator=Q.app"
                , "--acyclic"
                , "--max-loops=1"
                , "--max-steps=200"
                ]
                ["40-45-00-00-00-00-00-00"]

      describe "over copies of one object made inside each other with a new argument every time" $ do
        let world =
              "⟦ f ↦ ⟦ x ↦ ∅, φ ↦ ξ.x.call ⟧, "
                ++ intercalate
                  ", "
                  [printf "a%d ↦ ⟦ call ↦ Φ.f( x ↦ Φ.a%d ) ⟧" index (index `mod` 5 + 1) | index <- [1 .. 5 :: Int]]
                ++ ", app ↦ Φ.f( x ↦ Φ.a1 ) ⟧"
            copies :: String -> IO Int
            copies loops =
              withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
                hClose stream
                withStdin world $
                  testCLISucceeded
                    [ "dataize"
                    , "--locator=Q.app"
                    , "--acyclic"
                    , "--max-loops=" ++ loops
                    , "--quiet"
                    , "--sweet"
                    , "--hide-rho"
                    , "--minutes=" ++ path
                    ]
                    []
                length
                  . filter (\record -> "𝑛" `isPrefixOf` record && "φ ↦ x.call" `isInfixOf` record)
                  . map (dropWhile (== ' '))
                  . lines
                  <$> readProtocol path
        it "cuts the copy that comes back after one lap of the ring with --max-loops=0" $
          copies "0" >>= (`shouldBe` 6)
        it "cuts the copy that comes back after two laps of the ring with --max-loops=1" $
          copies "1" >>= (`shouldBe` 11)
        it "cuts the copy that comes back after three laps of the ring with --max-loops=2" $
          copies "2" >>= (`shouldBe` 16)

      describe
        "over copies of one object two levels down made inside each other with a new argument every time"
        $ do
          let world =
                "⟦ p ↦ ⟦ o ↦ ⟦ f ↦ ⟦ x ↦ ∅, φ ↦ ξ.x.call ⟧ ⟧ ⟧, "
                  ++ intercalate
                    ", "
                    [ printf "a%d ↦ ⟦ call ↦ Φ.p.o.f( x ↦ Φ.a%d ) ⟧" index (index `mod` 5 + 1) | index <- [1 .. 5 :: Int]
                    ]
                  ++ ", app ↦ Φ.p.o.f( x ↦ Φ.a1 ) ⟧"
          it "cuts the copy that comes back after two laps of the ring with --max-loops=1" $
            withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
              hClose stream
              withStdin world $
                testCLISucceeded
                  [ "dataize"
                  , "--locator=Q.app"
                  , "--acyclic"
                  , "--max-loops=1"
                  , "--quiet"
                  , "--sweet"
                  , "--hide-rho"
                  , "--minutes=" ++ path
                  ]
                  []
              protocol <- readProtocol path
              length
                ( filter
                    (\record -> "𝑛" `isPrefixOf` record && "φ ↦ x.call" `isInfixOf` record)
                    (map (dropWhile (== ' ')) (lines protocol))
                )
                `shouldBe` 11

      describe "over copies of one atom fired inside each other with a new argument every time" $ do
        let world =
              "⟦ f ↦ ⟦ x ↦ ∅, λ ⤍ L_g ⟧, "
                ++ intercalate
                  ", "
                  [printf "a%d ↦ ⟦ φ ↦ Φ.f( x ↦ Φ.a%d ) ⟧" index (index `mod` 5 + 1) | index <- [1 .. 5 :: Int]]
                ++ ", app ↦ Φ.f( x ↦ Φ.a1 ) ⟧"
            atoms = T.pack "- λ: L_g\n  dataize:\n    𝛿1: $.x\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
            firings :: String -> IO Int
            firings loops =
              withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
                hClose stream
                withLambdasOf atoms $ \file ->
                  withStdin world $
                    testCLISucceeded
                      [ "dataize"
                      , "--symbolic=" ++ file
                      , "--locator=Q.app"
                      , "--acyclic"
                      , "--max-loops=" ++ loops
                      , "--partial"
                      , "--quiet"
                      , "--sweet"
                      , "--hide-rho"
                      , "--minutes=" ++ path
                      ]
                      []
                length . filter ("𝔼(L_g)" `isPrefixOf`) . map (dropWhile (== ' ')) . lines <$> readProtocol path
        it "cuts the firing that comes back after one lap of the ring with --max-loops=0" $
          firings "0" >>= (`shouldBe` 5)
        it "cuts the firing that comes back after two laps of the ring with --max-loops=1" $
          firings "1" >>= (`shouldBe` 10)
        it "cuts the firing that comes back after three laps of the ring with --max-loops=2" $
          firings "2" >>= (`shouldBe` 15)

      it "dont cut copies of one atom fired inside each other with an argument the copy above holds" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withLambdasOf (T.pack "- λ: L_d\n  dataize:\n    𝛿1: $.t\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n") $ \file ->
            withStdin
              "⟦ d(t) ↦ ⟦ λ ⤍ L_d ⟧, e ↦ Φ.d( t ↦ Φ.d( t ↦ Φ.d( t ↦ Φ.d( t ↦ Φ.d( t ↦ Φ.d( t ↦ 01-:Δ ) ) ) ) ) ) ⟧"
              $ testCLISucceeded
                [ "dataize"
                , "--symbolic=" ++ file
                , "--locator=Q.e"
                , "--acyclic"
                , "--max-loops=0"
                , "--partial"
                , "--quiet"
                , "--sweet"
                , "--hide-rho"
                , "--minutes=" ++ path
                ]
                []
          records <- readProtocol path
          lines records `shouldNotSatisfy` any (isInfixOf "looped")

      it "dont cut copies of one object nested inside each other with an argument the copy above holds"
        $ withStdin
          "⟦ f(c, n) ↦ n:φ, app ↦ Φ.f( c ↦ 01-:Δ, n ↦ Φ.f( c ↦ 02-:Δ, n ↦ Φ.f( c ↦ 03-:Δ, n ↦ Φ.f( c ↦ 04-:Δ, n ↦ 2A-:Δ ) ) ) ) ⟧"
        $ testCLISucceeded ["dataize", "--locator=Q.app", "--acyclic", "--max-loops=0", "--partial"] ["2A-"]

      it "dont cut nested calls whose copy of an object an atom answers in place of the call below" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withLambdasOf
            ( T.pack
                "- λ: L_add\n  dataize:\n    𝛿1: $.ρ\n    𝛿2: $.b\n  𝑛: Φ.num( φ ↦ Φ.bits( φ ↦ ⟦ λ ⤍ 𝜎 ⟧ ) )\n"
            )
            $ \file ->
              withStdin
                "⟦ bits(φ) ↦ ⟦ ⟧, num(φ) ↦ ⟦ add(ρ, b) ↦ L_add:λ, sub(ρ, b) ↦ ρ.add( b ↦ Φ.num( φ ↦ b ) ):φ ⟧, app ↦ Φ.num( φ ↦ 01-:Δ ).sub( b ↦ Φ.num( φ ↦ 02-:Δ ).sub( b ↦ Φ.num( φ ↦ 03-:Δ ).sub( b ↦ Φ.num( φ ↦ 04-:Δ ).sub( b ↦ Φ.num( φ ↦ 05-:Δ ) ) ) ) ) ⟧"
                $ testCLISucceeded
                  [ "dataize"
                  , "--symbolic=" ++ file
                  , "--locator=Q.app"
                  , "--acyclic"
                  , "--max-loops=2"
                  , "--partial"
                  , "--quiet"
                  , "--sweet"
                  , "--hide-rho"
                  , "--minutes=" ++ path
                  ]
                  []
          records <- readProtocol path
          lines records `shouldNotSatisfy` any (isInfixOf "looped")

      it "refuses a negative count" $
        withStdin once $
          testCLIFailed
            ["dataize", "--locator=Q.t", "--acyclic", "--max-loops=-1"]
            ["--max-loops must be >= 0"]

      it "refuses the flag without --acyclic" $
        withStdin once $
          testCLIFailed
            ["dataize", "--locator=Q.t", "--max-loops=1"]
            ["The option --max-loops requires --acyclic, since only --acyclic cuts a loop"]

    describe "--acyclic over a mutual recursion of four objects" $ do
      let world =
            "⟦ bit(fork) ↦ ⟦ if ↦ ξ.fork, φ ↦ ξ.fork( left ↦ FF-:Δ, right ↦ 00-:Δ ) ⟧, eq(a, b) ↦ ⟦ λ ⤍ L_eq ⟧, byte(data, i) ↦ ⟦ λ ⤍ L_byte ⟧, plus(i) ↦ ⟦ λ ⤍ L_plus ⟧, read(p) ↦ ⟦ at ↦ ξ.p ⟧, f1(i) ↦ ⟦ φ ↦ Φ.eq( a ↦ Φ.byte( data ↦ 𝜎1:λ, i ↦ ξ.i ), b ↦ 28-:Δ ).if( left ↦ Φ.read( p ↦ Φ.f4( i ↦ Φ.plus( i ↦ ξ.i ) ).at ), right ↦ Φ.read( p ↦ Φ.plus( i ↦ ξ.i ) ) ) ⟧, "
              ++ intercalate
                ", "
                [ printf
                    "f%d(i) ↦ ⟦ φ ↦ Φ.eq( a ↦ Φ.byte( data ↦ 𝜎1:λ, i ↦ ξ.i ), b ↦ %02X-:Δ ).if( left ↦ Φ.read( p ↦ ξ.i ), right ↦ Φ.f%d( i ↦ Φ.f%d( i ↦ ξ.i ).at ) ) ⟧"
                    level
                    (0x28 + level :: Int)
                    level
                    (level - 1)
                | level <- [2 .. 4 :: Int]
                ]
              ++ ", t ↦ Φ.f4( i ↦ 00-:Δ ).at ⟧"
          atoms =
            T.pack
              "- λ: L_fork\n  dataize: {𝛿1: $.on🌵}\n  morph: {𝑛1: $.left🌵, 𝑛2: $.right🌵}\n  stay: {𝑛3: 𝑛1, 𝑛4: 𝑛2}\n  evaluate: {𝑛5: 𝑛3, 𝑛6: 𝑛4}\n  undress: {𝑛15: 𝑛5, 𝑛16: 𝑛6}\n  symbolize: {𝑛11: 𝑛15, 𝑛12: 𝑛16}\n  defer: {𝑛13: 𝑛11, 𝑛14: 𝑛12}\n  cast: {𝑛19: 𝑛13, 𝑛20: 𝑛14}\n  join: {'on': 𝛿1, left: 𝑛19, right: 𝑛20, otherwise: L_fork}\n- λ: L_eq\n  dataize: {𝛿1: $.a, 𝛿2: $.b}\n  𝑛: Φ.bit( fork ↦ ⟦ λ ⤍ L_fork, left ↦ ∅, right ↦ ∅, on🌵 ↦ ⟦ λ ⤍ 𝜎 ⟧, left🌵 ↦ ξ.left, right🌵 ↦ ξ.right ⟧ )\n- λ: L_byte\n  dataize: {𝛿1: $.data, 𝛿2: $.i}\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n- λ: L_plus\n  dataize: {𝛿1: $.i}\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
      it
        "answers the rounds alike an earlier one from memory, within a cap of firings the work of every round runs over"
        $ withLambdasOf atoms
        $ \file ->
          withStdin world $
            testCLISucceeded
              [ "dataize"
              , "--symbolic=" ++ file
              , "--locator=Q.t"
              , "--acyclic"
              , "--max-loops=1"
              , "--max-firings=400"
              ]
              ["40-45-00-00-00-00-00-00"]

    describe "--acyclic over an accumulator that grows every round" $ do
      let world =
            "⟦ bit(fork) ↦ ⟦ if ↦ ξ.fork, φ ↦ ξ.fork( left ↦ FF-:Δ, right ↦ 00-:Δ ) ⟧, eq(a, b) ↦ ⟦ λ ⤍ L_eq ⟧, byte(data, i) ↦ ⟦ λ ⤍ L_byte ⟧, plus(x) ↦ ⟦ λ ⤍ L_plus ⟧, state(at, groups) ↦ ⟦ φ ↦ ξ.at ⟧, more(acc) ↦ ⟦ φ ↦ Φ.eq( a ↦ Φ.byte( data ↦ 𝜎1:λ, i ↦ ξ.acc.at ), b ↦ 29-:Δ ).if( left ↦ ξ.acc, right ↦ Φ.more( acc ↦ Φ.more( acc ↦ Φ.state( at ↦ Φ.plus( x ↦ ξ.acc.at ), groups ↦ ξ.acc.groups ) ) ) ) ⟧, e1 ↦ Φ.byte( data ↦ 𝜎1:λ, i ↦ Φ.more( acc ↦ Φ.state( at ↦ 00-:Δ, groups ↦ 00-:Δ ) ).at ) ⟧"
          atoms =
            T.pack
              "- λ: L_fork\n  dataize: {𝛿1: $.on🌵}\n  morph: {𝑛1: $.left🌵, 𝑛2: $.right🌵}\n  stay: {𝑛3: 𝑛1, 𝑛4: 𝑛2}\n  evaluate: {𝑛5: 𝑛3, 𝑛6: 𝑛4}\n  undress: {𝑛15: 𝑛5, 𝑛16: 𝑛6}\n  symbolize: {𝑛11: 𝑛15, 𝑛12: 𝑛16}\n  defer: {𝑛13: 𝑛11, 𝑛14: 𝑛12}\n  cast: {𝑛19: 𝑛13, 𝑛20: 𝑛14}\n  join: {'on': 𝛿1, left: 𝑛19, right: 𝑛20, otherwise: L_fork}\n- λ: L_eq\n  dataize: {𝛿1: $.a, 𝛿2: $.b}\n  𝑛: Φ.bit( fork ↦ ⟦ λ ⤍ L_fork, left ↦ ∅, right ↦ ∅, on🌵 ↦ ⟦ λ ⤍ 𝜎 ⟧, left🌵 ↦ ξ.left, right🌵 ↦ ξ.right ⟧ )\n- λ: L_byte\n  dataize: {𝛿1: $.data, 𝛿2: $.i}\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n- λ: L_plus\n  dataize: {𝛿1: $.x}\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
      it "shares the accumulator by a name, so no line of the minutes grows with the rounds" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withLambdasOf atoms $ \file ->
            withStdin world $
              testCLISucceeded
                [ "dataize"
                , "--symbolic=" ++ file
                , "--locator=Q.e1"
                , "--acyclic"
                , "--max-loops=2"
                , "--max-seconds=60"
                , "--minutes=" ++ path
                , "--sweet"
                , "--hide-rho"
                ]
                ["40-45-00-00-00-00-00-00"]
          records <- lines <$> readProtocol path
          (any (isPrefixOf "shared " . dropWhile (== ' ')) records, maximum (map length records) < 1000)
            `shouldBe` (True, True)

      describe "through a chain of recursions" $ do
        let chain =
              "⟦ bit(fork) ↦ ⟦ if ↦ ξ.fork, φ ↦ ξ.fork( left ↦ FF-:Δ, right ↦ 00-:Δ ) ⟧, eq(a, b) ↦ ⟦ λ ⤍ L_eq ⟧, byte(data, i) ↦ ⟦ λ ⤍ L_byte ⟧, num(v) ↦ ⟦ φ ↦ ξ.v, next ↦ Φ.num( v ↦ ξ.v ) ⟧, r1(i) ↦ ⟦ φ ↦ Φ.eq( a ↦ Φ.byte( data ↦ 𝜎1:λ, i ↦ ξ.i ), b ↦ 0A-:Δ ).if( left ↦ ξ.i, right ↦ Φ.r1( i ↦ ξ.i.next ) ) ⟧, r2(i) ↦ ⟦ φ ↦ Φ.eq( a ↦ Φ.byte( data ↦ 𝜎1:λ, i ↦ ξ.i ), b ↦ 22-:Δ ).if( left ↦ Φ.r2( i ↦ Φ.r1( i ↦ ξ.i.next ) ), right ↦ ξ.i ) ⟧, r3(i) ↦ ⟦ φ ↦ Φ.eq( a ↦ Φ.byte( data ↦ 𝜎1:λ, i ↦ ξ.i ), b ↦ 23-:Δ ).if( left ↦ Φ.r3( i ↦ Φ.r2( i ↦ ξ.i.next ) ), right ↦ ξ.i ) ⟧, r4(i) ↦ ⟦ φ ↦ Φ.eq( a ↦ Φ.byte( data ↦ 𝜎1:λ, i ↦ ξ.i ), b ↦ 24-:Δ ).if( left ↦ Φ.r4( i ↦ Φ.r3( i ↦ ξ.i.next ) ), right ↦ ξ.i ) ⟧, e1 ↦ Φ.byte( data ↦ 𝜎1:λ, i ↦ Φ.r4( i ↦ Φ.num( v ↦ 00-:Δ ) ) ) ⟧"
        it "gives an argument read off a copy one name, so the chain stays within a cap of firings" $
          withLambdasOf atoms $ \file ->
            withStdin chain $
              testCLISucceeded
                [ "dataize"
                , "--symbolic=" ++ file
                , "--locator=Q.e1"
                , "--acyclic"
                , "--max-loops=1"
                , "--max-firings=600"
                ]
                ["40-45-00-00-00-00-00-00"]
        it "cuts the loops through forks a join fabricated with no site within a cap of firings" $
          withLambdasOf atoms $ \file ->
            withStdin chain $
              testCLISucceeded
                [ "dataize"
                , "--symbolic=" ++ file
                , "--locator=Q.e1"
                , "--acyclic"
                , "--max-loops=2"
                , "--max-firings=60"
                , "--max-seconds=60"
                ]
                ["40-45-00-00-00-00-00-00"]

    describe "--acyclic at a recursive call" $ do
      let recursive =
            "⟦ call(a) ↦ ⟦ λ ⤍ L_call ⟧, wrap(v) ↦ ⟦⟧, down(i) ↦ ⟦ φ ↦ Φ.call( a ↦ Φ.down( i ↦ Φ.wrap( v ↦ i ) ) ) ⟧, t ↦ Φ.down( i ↦ ⟦ Δ ⤍ 01- ⟧ ) ⟧"
          calling = T.pack "- λ: L_call\n  morph:\n    𝑛1: $.a\n  evaluate:\n    𝑛2: 𝑛1\n  𝑛: 𝑛2\n"
          recorded :: String -> IO [String]
          recorded name =
            withTempFile name $ \(path, stream) -> do
              hClose stream
              withLambdasOf calling $ \file ->
                withStdin recursive $
                  testCLISucceeded
                    [ "dataize"
                    , "--symbolic=" ++ file
                    , "--locator=Q.t"
                    , "--acyclic"
                    , recording path
                    , "--quiet"
                    , "--sweet"
                    , "--hide-rho"
                    ]
                    []
              lines <$> readProtocol path
      it "answers the recursive call it cuts with a fresh symbol and goes on" $
        withLambdasOf calling $ \file ->
          withStdin recursive $
            testCLISucceeded
              ["dataize", "--symbolic=" ++ file, "--locator=Q.t", "--acyclic"]
              ["40-45-00-00-00-00-00-00"]

      it
        "writes the recursive call it cuts to the XML protocol, with the object and the metas of its arguments"
        $ recorded "protocolXXXXXX.xml"
          >>= ( `shouldContain`
                  [ "  <looped symbol=\"𝜎1\" by=\"evaluate\" at=\"𝑛·0·14.a\" of=\"𝑛·1·7\" object=\"Φ.down\"><with><meta attr=\"i\">𝑒·0·8</meta></with></looped>"
                  ]
              )

      it "cuts the recursive call after the firing that handed it back" $
        recorded "protocolXXXXXX.txt"
          >>= ( `shouldContain`
                  ["  looped 𝜎1 ≔ Φ.down( i ↦ Φ.wrap( v ↦ Φ.wrap( v ↦ 01-:Δ ) ) )  # 𝔼(𝑛·0·14.a), repeats 𝑛·1·7"]
              )

    describe "--acyclic at a recursive call through a fork" $ do
      let recursive =
            "⟦ if(c, a, b) ↦ ⟦ λ ⤍ L_fork, on🌵 ↦ ξ.c, left🌵 ↦ ξ.a, right🌵 ↦ ξ.b ⟧, wrap(v) ↦ ⟦⟧, down(i) ↦ ⟦ φ ↦ Φ.if( c ↦ ⟦ λ ⤍ 𝜎1 ⟧, a ↦ Φ.down( i ↦ Φ.wrap( v ↦ i ) ), b ↦ ⟦ φ ↦ ⟦ λ ⤍ 𝜎2 ⟧ ⟧ ) ⟧, t ↦ Φ.down( i ↦ ⟦ Δ ⤍ 01- ⟧ ) ⟧"
          forking =
            T.pack
              "- λ: L_fork\n  dataize:\n    𝛿1: $.on🌵\n  morph:\n    𝑛1: $.left🌵\n    𝑛2: $.right🌵\n  evaluate:\n    𝑛3: 𝑛1\n    𝑛4: 𝑛2\n  cast:\n    𝑛5: 𝑛3\n    𝑛6: 𝑛4\n  join:\n    on: 𝛿1\n    left: 𝑛5\n    right: 𝑛6\n    otherwise: L_fork\n"
          recorded :: String -> String -> IO [String]
          recorded loops name =
            withTempFile name $ \(path, stream) -> do
              hClose stream
              withLambdasOf forking $ \file ->
                withStdin recursive $
                  testCLISucceeded
                    [ "dataize"
                    , "--symbolic=" ++ file
                    , "--locator=Q.t"
                    , "--acyclic"
                    , "--max-loops=" ++ loops
                    , recording path
                    , "--quiet"
                    , "--sweet"
                    , "--hide-rho"
                    ]
                    []
              lines <$> readProtocol path
      it "answers the copy a side of a fork makes again with a fresh symbol and joins" $
        withLambdasOf forking $ \file ->
          withStdin recursive $
            testCLISucceeded
              ["dataize", "--symbolic=" ++ file, "--locator=Q.t", "--acyclic", "--max-loops=1"]
              ["40-45-00-00-00-00-00-00"]

      it "writes the call a side of a fork repeats to the protocol as a call of the object" $
        recorded "1" "protocolXXXXXX.txt"
          >>= (`shouldContain` ["    looped 𝜎3 ≔ 𝑛·2·14( b ↦ 𝑛·1·4 )  # 𝔼(𝑛·2·6.a.φ), repeats 𝑛·0·13"])

      it
        "writes the call a side of a fork repeats to the XML protocol, with the object and the metas of its arguments"
        $ recorded "1" "protocolXXXXXX.xml"
          >>= ( `shouldContain`
                  [ "    <looped symbol=\"𝜎3\" by=\"evaluate\" at=\"𝑛·2·6.a.φ\" of=\"𝑛·0·13\" object=\"Φ.if\"><with><symbol attr=\"c\">𝜎1</symbol><meta attr=\"a\">𝑒·2·11</meta><meta attr=\"b\">𝑛·1·4</meta></with></looped>"
                  ]
              )

      it "counts the calls the sides of earlier rounds of a fork made under --max-loops=2" $
        recorded "2" "protocolXXXXXX.txt"
          >>= ( `shouldContain`
                  ["    looped 𝜎3 ≔ 𝑛·4·7( a ↦ 𝑛·5·2, b ↦ 𝑛·4·14 ).φ.left🌵.φ  # 𝔼(𝑛1 of L_fork), repeats 𝑛·0·16"]
              )

    describe "--acyclic at an object an atom only hands back" $ do
      let world = "⟦ call(a) ↦ ⟦ λ ⤍ L_call ⟧, down ↦ ⟦ φ ↦ Φ.call( a ↦ Φ.down ).at, at ↦ 2A-:Δ ⟧, t ↦ Φ.down ⟧"
          calling = T.pack "- λ: L_call\n  morph:\n    𝑛1: $.a\n  𝑛: 𝑛1\n"
          recorded :: String -> IO [String]
          recorded name =
            withTempFile name $ \(path, stream) -> do
              hClose stream
              withLambdasOf calling $ \file ->
                withStdin world $
                  testCLISucceeded
                    [ "dataize"
                    , "--symbolic=" ++ file
                    , "--locator=Q.t"
                    , "--acyclic"
                    , recording path
                    , "--quiet"
                    , "--sweet"
                    , "--hide-rho"
                    ]
                    []
              lines <$> readProtocol path
      it "hands the object back as it is and takes the attribute off it" $
        withLambdasOf calling $ \file ->
          withStdin world $
            testCLISucceeded ["dataize", "--symbolic=" ++ file, "--locator=Q.t", "--acyclic"] ["2A-"]

      it "writes the object it hands back to the protocol as passed" $
        recorded "protocolXXXXXX.txt"
          >>= (`shouldContain` ["        passed 𝑛·1·2 ≔ Φ.down  # repeats 𝑛·1·1"])

      it "writes the object it hands back to the XML protocol as passed" $
        recorded "protocolXXXXXX.xml"
          >>= ( `shouldContain`
                  ["        <passed meta=\"𝑛·1·2\" by=\"morph\" at=\"ξ.a\" of=\"𝑛·1·1\" object=\"Φ.down\"/>"]
              )

    describe "--acyclic at a copy holding a λ" $ do
      let recursive =
            "⟦ dataized(target) ↦ ⟦ λ ⤍ L_dataized ⟧, fork(left, right) ↦ ⟦ λ ⤍ L_fork, on🌵 ↦ ⟦ λ ⤍ 𝜎4 ⟧, left🌵 ↦ ξ.left, right🌵 ↦ ξ.right ⟧, x ↦ Φ.dataized( target ↦ Φ.fork( left ↦ Φ.dataized( target ↦ Φ.x ), right ↦ ⟦ λ ⤍ 𝜎3 ⟧ ) ) ⟧"
          forking =
            T.pack
              "- λ: L_fork\n  dataize:\n    𝛿1: $.on🌵\n  morph:\n    𝑛1: $.left🌵\n    𝑛2: $.right🌵\n  evaluate:\n    𝑛3: 𝑛1\n    𝑛4: 𝑛2\n  join:\n    on: 𝛿1\n    left: 𝑛3\n    right: 𝑛4\n    otherwise: L_fork\n- λ: L_dataized\n  dataize:\n    𝛿1: $.target\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
          recorded :: String -> IO [String]
          recorded name =
            withTempFile name $ \(path, stream) -> do
              hClose stream
              withLambdasOf forking $ \file ->
                withStdin recursive $
                  testCLISucceeded
                    [ "dataize"
                    , "--symbolic=" ++ file
                    , "--locator=Q.x"
                    , "--acyclic"
                    , "--max-loops=2"
                    , "--partial"
                    , recording path
                    , "--quiet"
                    , "--sweet"
                    , "--hide-rho"
                    ]
                    []
              lines <$> readProtocol path
      it "answers the copy holding a λ it cuts with a fresh symbol and goes on" $
        withLambdasOf forking $ \file ->
          withStdin recursive $
            testCLISucceeded
              ["dataize", "--symbolic=" ++ file, "--locator=Q.x", "--acyclic", "--max-loops=2"]
              ["40-45-00-00-00-00-00-00"]

      it "writes the copy holding a λ it cuts to the protocol as a call of the object" $
        recorded "protocolXXXXXX.txt"
          >>= ( `shouldContain`
                  ["                                looped 𝜎6 ≔ Φ.dataized( target ↦ 𝜎5:λ )  # repeats 𝑛·9·3"]
              )

    describe "--acyclic at a copy holding a λ that evaluate fires" $ do
      let recursive =
            "⟦ dataized(target) ↦ ⟦ λ ⤍ L_dataized ⟧, fork(left, right) ↦ ⟦ λ ⤍ L_fork, on🌵 ↦ ⟦ λ ⤍ 𝜎4 ⟧, left🌵 ↦ ξ.left, right🌵 ↦ ξ.right ⟧, num(φ) ↦ ⟦⟧, x ↦ ⟦ φ ↦ Φ.fork( left ↦ Φ.num( φ ↦ ⟦ λ ⤍ 𝜎3 ⟧ ), right ↦ Φ.num( φ ↦ Φ.dataized( target ↦ Φ.x ) ) ) ⟧ ⟧"
          forking =
            T.pack
              "- λ: L_fork\n  dataize:\n    𝛿1: $.on🌵\n  morph:\n    𝑛1: $.left🌵\n    𝑛2: $.right🌵\n  evaluate:\n    𝑛3: 𝑛1\n    𝑛4: 𝑛2\n  join:\n    on: 𝛿1\n    left: 𝑛3\n    right: 𝑛4\n    otherwise: L_fork\n- λ: L_dataized\n  dataize:\n    𝛿1: $.target\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
      it "answers the copy holding a λ that evaluate cuts with a fresh symbol and goes on" $
        withLambdasOf forking $ \file ->
          withStdin recursive $
            testCLISucceeded
              ["dataize", "--symbolic=" ++ file, "--locator=Q.x", "--acyclic", "--max-loops=2"]
              ["40-45-00-00-00-00-00-00"]

    describe "--acyclic at a copy whose call ends with an attribute" $ do
      let recursive =
            "⟦ dataized(target) ↦ ⟦ λ ⤍ L_dataized ⟧, fork(left, right) ↦ ⟦ λ ⤍ L_fork, on🌵 ↦ ⟦ λ ⤍ 𝜎4 ⟧, left🌵 ↦ ξ.left, right🌵 ↦ ξ.right ⟧, num(φ) ↦ ⟦⟧, x ↦ Φ.fork( left ↦ Φ.num( φ ↦ ⟦ λ ⤍ 𝜎5 ⟧ ), right ↦ Φ.fork( left ↦ Φ.num( φ ↦ ⟦ λ ⤍ 𝜎3 ⟧ ), right ↦ Φ.num( φ ↦ Φ.dataized( target ↦ Φ.x.φ ) ) ) ) ⟧"
          forking =
            T.pack
              "- λ: L_fork\n  dataize:\n    𝛿1: $.on🌵\n  morph:\n    𝑛1: $.left🌵\n    𝑛2: $.right🌵\n  evaluate:\n    𝑛3: 𝑛1\n    𝑛4: 𝑛2\n  join:\n    on: 𝛿1\n    left: 𝑛3\n    right: 𝑛4\n    otherwise: L_fork\n- λ: L_dataized\n  dataize:\n    𝛿1: $.target\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
          recorded :: String -> IO [String]
          recorded name =
            withTempFile name $ \(path, stream) -> do
              hClose stream
              withLambdasOf forking $ \file ->
                withStdin recursive $
                  testCLISucceeded
                    [ "dataize"
                    , "--symbolic=" ++ file
                    , "--locator=Q.x"
                    , "--acyclic"
                    , "--max-loops=2"
                    , "--partial"
                    , recording path
                    , "--quiet"
                    , "--sweet"
                    , "--hide-rho"
                    ]
                    []
              lines <$> readProtocol path
      it "writes the copy it cuts to the protocol as a call of the object with the attribute it ends with" $
        recorded "protocolXXXXXX.txt"
          >>= ( `shouldSatisfy`
                  any (isInfixOf "looped 𝜎6 ≔ Φ.fork( left ↦ 𝑛·13·9, right ↦ 𝑛·15·2 ).φ  # repeats 𝑛·0·8")
              )

      it
        "writes the copy it cuts to the XML protocol with the object, the metas of its arguments and the attribute it ends with"
        $ recorded "protocolXXXXXX.xml"
          >>= ( `shouldSatisfy`
                  any
                    ( isInfixOf
                        "object=\"Φ.fork\" dispatch=\"φ\"><with><meta attr=\"left\">𝑛·13·9</meta><meta attr=\"right\">𝑛·15·2</meta></with></looped>"
                    )
              )

    describe "--acyclic at a copy whose argument repeats the same loop" $ do
      let recursive =
            "⟦ dataized(target) ↦ ⟦ λ ⤍ L_dataized ⟧, times(b) ↦ ⟦ λ ⤍ L_times ⟧, x ↦ Φ.times( b ↦ Φ.dataized( target ↦ Φ.x ) ) ⟧"
          atoms =
            T.pack
              "- λ: L_times\n  dataize:\n    𝛿1: $.b\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n- λ: L_dataized\n  dataize:\n    𝛿1: $.target\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
      it "ends the run with an answer once it cuts the loop" $
        withLambdasOf atoms $ \file ->
          withStdin recursive $
            testCLISucceeded
              [ "dataize"
              , "--symbolic=" ++ file
              , "--locator=Q.x"
              , "--acyclic"
              , "--max-loops=2"
              , "--max-seconds=30"
              ]
              ["40-45-00-00-00-00-00-00"]

      it "writes the cut of the argument inside the cut of the call to the protocol" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withLambdasOf atoms $ \file ->
            withStdin recursive $
              testCLISucceeded
                [ "dataize"
                , "--symbolic=" ++ file
                , "--locator=Q.x"
                , "--acyclic"
                , "--max-loops=2"
                , "--max-seconds=30"
                , "--partial"
                , "--minutes=" ++ path
                , "--quiet"
                , "--sweet"
                , "--hide-rho"
                ]
                []
          records <- readProtocol path
          filter (isInfixOf "looped") (lines records)
            `shouldBe` [ "                          looped 𝜎1 ≔ Φ.dataized( target ↦ Φ.x )  # 𝔼(𝑛·6·3.b), repeats 𝑛·6·6"
                       , "                          looped 𝜎2 ≔ Φ.times( b ↦ 𝜎1:λ )  # repeats 𝑛·6·3"
                       ]

    describe "--acyclic at a copy whose argument raises" $
      it "writes the copy of the terminator into the call it cuts by its name, never firing it" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withLambdasOf
            ( T.pack
                "- λ: L_times\n  terminators: [L_throw]\n  dataize:\n    𝛿1: $.b\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n- λ: L_dataized\n  terminators: [L_throw]\n  dataize:\n    𝛿1: $.target\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
            )
            $ \file ->
              withStdin
                "⟦ dataized(target) ↦ ⟦ λ ⤍ L_dataized ⟧, throw(message) ↦ ⟦ λ ⤍ L_throw ⟧, times(b, c) ↦ ⟦ λ ⤍ L_times ⟧, x ↦ Φ.times( b ↦ Φ.dataized( target ↦ Φ.x ), c ↦ Φ.throw( message ↦ 𝜎1:λ ) ) ⟧"
                $ testCLISucceeded
                  [ "dataize"
                  , "--symbolic=" ++ file
                  , "--locator=Q.x"
                  , "--acyclic"
                  , "--max-loops=2"
                  , "--max-seconds=30"
                  , "--partial"
                  , "--minutes=" ++ path
                  , "--quiet"
                  , "--sweet"
                  , "--hide-rho"
                  ]
                  []
          records <- readProtocol path
          filter (isInfixOf "looped 𝜎3") (lines records)
            `shouldBe` ["                          looped 𝜎3 ≔ Φ.times( b ↦ 𝜎2:λ, c ↦ 𝑛·6·12 )  # repeats 𝑛·6·5"]

    describe "--acyclic at a copy whose argument raises outside of any λ function" $
      it "ends with a symbol for the call it cuts, never firing the terminator" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withLambdasOf
            (T.pack "- λ: L_neg\n  terminators: [L_stop]\n  dataize:\n    𝛿1: $.x\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n")
            $ \file ->
              withStdin
                "⟦ neg(x) ↦ ⟦ λ ⤍ L_neg ⟧, stop(message) ↦ ⟦ λ ⤍ L_stop ⟧, next(a, b) ↦ ⟦ φ ↦ Φ.next( a ↦ Φ.neg( x ↦ ξ.a ), b ↦ Φ.stop( message ↦ ξ.a ) ) ⟧, app ↦ Φ.next( a ↦ ⟦ λ ⤍ 𝜎1 ⟧, b ↦ ⟦ λ ⤍ 𝜎1 ⟧ ) ⟧"
                $ testCLISucceeded
                  [ "dataize"
                  , "--symbolic=" ++ file
                  , "--locator=Q.app"
                  , "--acyclic"
                  , "--max-seconds=30"
                  , "--partial"
                  , "--minutes=" ++ path
                  , "--quiet"
                  , "--sweet"
                  , "--hide-rho"
                  ]
                  []
          records <- readProtocol path
          filter (\line -> any (`isInfixOf` line) ["looped", "unanswered", "𝔻(𝜎4:λ)"]) (lines records)
            `shouldBe` ["  looped 𝜎4 ≔ Φ.next( a ↦ 𝜎3:λ, b ↦ 𝑛·0·27 )  # 𝔻(𝑛·0·14), repeats 𝑛·0·13", "  𝛿·0·1 ≔ 𝔻(𝜎4:λ)"]

    describe "--acyclic at a copy whose argument comes to a bare symbol outside of any λ function" $
      it "ends with a symbol for the call it cuts, never firing the bare symbol" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withLambdasOf (T.pack "- λ: L_neg\n  dataize:\n    𝛿1: $.x\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n") $ \file ->
            withStdin "⟦ next(a) ↦ ⟦ φ ↦ Φ.next( a ↦ ξ.a.foo ) ⟧, app ↦ Φ.next( a ↦ ⟦ λ ⤍ 𝜎1 ⟧ ) ⟧" $
              testCLISucceeded
                [ "dataize"
                , "--symbolic=" ++ file
                , "--locator=Q.app"
                , "--acyclic"
                , "--max-seconds=30"
                , "--partial"
                , "--minutes=" ++ path
                , "--quiet"
                , "--sweet"
                , "--hide-rho"
                ]
                []
          records <- readProtocol path
          filter (\line -> any (`isInfixOf` line) ["looped", "opaque 𝜎3  #", "𝔻(𝜎4:λ)"]) (lines records)
            `shouldBe` ["  looped 𝜎4 ≔ Φ.next( a ↦ 𝜎3:λ )  # 𝔻(𝑛·0·10), repeats 𝑛·0·9", "  𝛿·0·1 ≔ 𝔻(𝜎4:λ)"]

    describe "--acyclic at a fork the memo fabricated" $ do
      forM_
        [
          ( "joins both literal branches through the fabricated φ with no loops allowed"
          , "joins-literals-through-a-fabricated-phi"
          )
        , ("keeps the bindings of a nested loop call", "keeps-the-bindings-of-a-nested-loop-call")
        ]
        $ \(name, fixture) -> it name $ do
          ForkPack options input lambdas expected <-
            Yaml.decodeFileThrow ("test-resources/cli/" ++ fixture ++ ".yaml")
          withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
            hClose stream
            withLambdasOf lambdas $ \file ->
              withStdin input $
                runCLI (["dataize", "--symbolic=" ++ file, "--quiet", "--protocol=" ++ path] ++ options)
            records <- readProtocol path
            filter
              (\line -> any (`isPrefixOf` line) ["<symbolized ", "<joined ", "<passed ", "<looped "])
              (map (dropWhile (== ' ')) (lines records))
              `shouldBe` expected

      let recursive =
            "⟦ dataized(target) ↦ ⟦ λ ⤍ L_dataized ⟧, bool(fork) ↦ ⟦ if ↦ ξ.fork ⟧, num(φ) ↦ ⟦⟧, p ↦ ⟦ φ ↦ Φ.bool( fork ↦ ⟦ λ ⤍ L_fork, left ↦ ∅, right ↦ ∅, on🌵 ↦ ⟦ λ ⤍ 𝜎4 ⟧, left🌵 ↦ ξ.left, right🌵 ↦ ξ.right ⟧ ).if( left ↦ Φ.num( φ ↦ ⟦ λ ⤍ 𝜎3 ⟧ ), right ↦ Φ.num( φ ↦ Φ.dataized( target ↦ Φ.p ) ) ) ⟧, q ↦ ⟦ φ ↦ Φ.num( φ ↦ ⟦ λ ⤍ 𝜎5 ⟧ ) ⟧, x ↦ Φ.bool( fork ↦ ⟦ λ ⤍ L_fork, left ↦ ∅, right ↦ ∅, on🌵 ↦ ⟦ λ ⤍ 𝜎1 ⟧, left🌵 ↦ ξ.left, right🌵 ↦ ξ.right ⟧ ).if( left ↦ Φ.p, right ↦ Φ.q ) ⟧"
          forking =
            T.pack
              "- λ: L_fork\n  dataize:\n    𝛿1: $.on🌵\n  morph:\n    𝑛1: $.left🌵\n    𝑛2: $.right🌵\n  evaluate:\n    𝑛3: 𝑛1\n    𝑛4: 𝑛2\n  join:\n    on: 𝛿1\n    left: 𝑛3\n    right: 𝑛4\n    otherwise: L_fork\n- λ: L_dataized\n  dataize:\n    𝛿1: $.target\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
          recorded :: IO [String]
          recorded =
            withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
              hClose stream
              withLambdasOf forking $ \file ->
                withStdin recursive $
                  testCLISucceeded
                    [ "dataize"
                    , "--symbolic=" ++ file
                    , "--locator=Q.x"
                    , "--acyclic"
                    , "--max-loops=2"
                    , "--partial"
                    , "--minutes=" ++ path
                    , "--quiet"
                    , "--sweet"
                    , "--hide-rho"
                    ]
                    []
              lines <$> readProtocol path
      it "answers the fork it cuts inside a formation the memo fabricated with a fresh symbol and goes on" $
        withLambdasOf forking $ \file ->
          withStdin recursive $
            testCLISucceeded
              ["dataize", "--symbolic=" ++ file, "--locator=Q.x", "--acyclic", "--max-loops=2"]
              ["40-45-00-00-00-00-00-00"]

      it
        "writes the fork it cuts inside a fabricated formation as the fork itself, since no fact names it"
        $ recorded
          >>= ( `shouldSatisfy`
                  any
                    (isInfixOf "looped 𝜎6 ≔ ⟦ λ ⤍ L_fork, on🌵 ↦ 𝜎4:λ, left🌵 ↦ ρ.left🌵.φ, right🌵 ↦ ρ.right🌵.φ ⟧  # 𝔻(")
              )

      it
        "answers the fork it cuts inside a formation fabricated from a fork of the world with a fresh symbol and goes on"
        $ withLambdasOf forking
        $ \file ->
          withStdin
            "⟦ dataized(target) ↦ ⟦ λ ⤍ L_dataized ⟧, fork(left, right) ↦ ⟦ λ ⤍ L_fork, on🌵 ↦ ⟦ λ ⤍ 𝜎4 ⟧, left🌵 ↦ ξ.left, right🌵 ↦ ξ.right ⟧, num(φ) ↦ ⟦⟧, p ↦ ⟦ φ ↦ Φ.fork( left ↦ Φ.num( φ ↦ ⟦ λ ⤍ 𝜎3 ⟧ ), right ↦ Φ.num( φ ↦ Φ.dataized( target ↦ Φ.p ) ) ) ⟧, q ↦ ⟦ φ ↦ Φ.num( φ ↦ ⟦ λ ⤍ 𝜎5 ⟧ ) ⟧, x ↦ Φ.fork( left ↦ Φ.p, right ↦ Φ.q ) ⟧"
            $ testCLISucceeded
              ["dataize", "--symbolic=" ++ file, "--locator=Q.x", "--acyclic", "--max-loops=2"]
              ["40-45-00-00-00-00-00-00"]

    describe "--acyclic at a fork written in place" $ do
      let recursive =
            "⟦ dataized(target) ↦ ⟦ λ ⤍ L_dataized ⟧, bool(fork) ↦ ⟦ if ↦ ξ.fork ⟧, num(φ) ↦ ⟦⟧, p ↦ ⟦ φ ↦ Φ.bool( fork ↦ ⟦ λ ⤍ L_fork, left ↦ ∅, right ↦ ∅, on🌵 ↦ ⟦ λ ⤍ 𝜎4 ⟧, left🌵 ↦ ξ.left, right🌵 ↦ ξ.right ⟧ ).if( left ↦ Φ.num( φ ↦ ⟦ λ ⤍ 𝜎3 ⟧ ), right ↦ Φ.num( φ ↦ Φ.dataized( target ↦ Φ.p ) ) ) ⟧, x ↦ Φ.p ⟧"
          forking =
            T.pack
              "- λ: L_fork\n  dataize:\n    𝛿1: $.on🌵\n  morph:\n    𝑛1: $.left🌵\n    𝑛2: $.right🌵\n  evaluate:\n    𝑛3: 𝑛1\n    𝑛4: 𝑛2\n  join:\n    on: 𝛿1\n    left: 𝑛3\n    right: 𝑛4\n    otherwise: L_fork\n- λ: L_dataized\n  dataize:\n    𝛿1: $.target\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
          recorded :: IO [String]
          recorded =
            withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
              hClose stream
              withLambdasOf forking $ \file ->
                withStdin recursive $
                  testCLISucceeded
                    [ "dataize"
                    , "--symbolic=" ++ file
                    , "--locator=Q.x"
                    , "--acyclic"
                    , "--max-loops=2"
                    , "--partial"
                    , "--minutes=" ++ path
                    , "--quiet"
                    , "--sweet"
                    , "--hide-rho"
                    ]
                    []
              lines <$> readProtocol path
      it "answers the fork it cuts with a fresh symbol and goes on" $
        withLambdasOf forking $ \file ->
          withStdin recursive $
            testCLISucceeded
              ["dataize", "--symbolic=" ++ file, "--locator=Q.x", "--acyclic", "--max-loops=2"]
              ["40-45-00-00-00-00-00-00"]

      it "writes the loop it cuts as a call of the object whose bindings the copy repeats exactly" $
        recorded >>= (`shouldSatisfy` any (isInfixOf "looped 𝜎5 ≔ Φ.p  #"))

      it "dont get stuck above the fork it cuts" $
        recorded >>= (`shouldNotSatisfy` any (isInfixOf "stuck L_dataized"))

    describe "--acyclic at a fork nested in a side of another fork" $ do
      let recursive =
            "⟦ dataized(target) ↦ ⟦ λ ⤍ L_dataized ⟧, bool(fork) ↦ ⟦ if ↦ ξ.fork ⟧, num(φ) ↦ ⟦⟧, p ↦ ⟦ φ ↦ Φ.bool( fork ↦ ⟦ λ ⤍ L_fork, left ↦ ∅, right ↦ ∅, on🌵 ↦ ⟦ λ ⤍ 𝜎4 ⟧, left🌵 ↦ ξ.left, right🌵 ↦ ξ.right ⟧ ).if( left ↦ Φ.num( φ ↦ ⟦ λ ⤍ 𝜎5 ⟧ ), right ↦ Φ.bool( fork ↦ ⟦ λ ⤍ L_fork, left ↦ ∅, right ↦ ∅, on🌵 ↦ ⟦ λ ⤍ 𝜎6 ⟧, left🌵 ↦ ξ.left, right🌵 ↦ ξ.right ⟧ ).if( left ↦ Φ.num( φ ↦ ⟦ λ ⤍ 𝜎3 ⟧ ), right ↦ Φ.num( φ ↦ Φ.dataized( target ↦ Φ.p ) ) ) ) ⟧, x ↦ Φ.p ⟧"
          forking =
            T.pack
              "- λ: L_fork\n  dataize:\n    𝛿1: $.on🌵\n  morph:\n    𝑛1: $.left🌵\n    𝑛2: $.right🌵\n  evaluate:\n    𝑛3: 𝑛1\n    𝑛4: 𝑛2\n  join:\n    on: 𝛿1\n    left: 𝑛3\n    right: 𝑛4\n    otherwise: L_fork\n- λ: L_dataized\n  dataize:\n    𝛿1: $.target\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n"
          recorded :: IO [String]
          recorded =
            withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
              hClose stream
              withLambdasOf forking $ \file ->
                withStdin recursive $
                  testCLISucceeded
                    [ "dataize"
                    , "--symbolic=" ++ file
                    , "--locator=Q.x"
                    , "--acyclic"
                    , "--max-loops=2"
                    , "--partial"
                    , "--minutes=" ++ path
                    , "--quiet"
                    , "--sweet"
                    , "--hide-rho"
                    ]
                    []
              lines <$> readProtocol path
      it "writes the loop it cuts as a call of the object that holds both forks" $
        recorded >>= (`shouldSatisfy` any (isInfixOf "looped 𝜎7 ≔ Φ.p  # repeats 𝑛·13·1"))

      it "dont get stuck above the nested fork it cuts" $
        recorded >>= (`shouldNotSatisfy` any (isInfixOf "stuck L_dataized"))

    describe "--acyclic at copies of one atom called from different places" $
      it "dont cut a copy of an atom that only resembles the copies open above it" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withLambdasOf (T.pack "- λ: L_d\n  dataize:\n    𝛿1: $.t\n  𝑛: Φ.w( φ ↦ ⟦ λ ⤍ 𝜎 ⟧ )\n") $ \file ->
            withStdin
              "⟦ w ↦ ⟦ φ ↦ ∅, me ↦ ξ, you ↦ ξ, x ↦ Φ.d( t ↦ ξ ).me.you ⟧, d(t) ↦ ⟦ λ ⤍ L_d ⟧, e ↦ Φ.d( t ↦ Φ.d( t ↦ Φ.d( t ↦ ⟦ φ ↦ Φ.d( t ↦ ⟦ Δ ⤍ 01- ⟧ ).x ⟧ ) ) ) ⟧"
              $ testCLISucceeded
                [ "dataize"
                , "--symbolic=" ++ file
                , "--locator=Q.e"
                , "--acyclic"
                , "--max-loops=2"
                , "--partial"
                , "--minutes=" ++ path
                , "--quiet"
                , "--sweet"
                , "--hide-rho"
                ]
                []
          records <- readProtocol path
          lines records `shouldNotSatisfy` any (isInfixOf "looped")

    describe "--acyclic at a fork whose side grows the argument of a copy" $
      it "cuts the recursion that the side of the fork runs" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withLambdasOf
            ( T.pack
                "- λ: L_fork\n  dataize:\n    𝛿1: $.on🌵\n  morph:\n    𝑛1: $.left🌵\n    𝑛2: $.right🌵\n  stay:\n    𝑛3: 𝑛1\n    𝑛4: 𝑛2\n  evaluate:\n    𝑛5: 𝑛3\n    𝑛6: 𝑛4\n  undress:\n    𝑛15: 𝑛5\n    𝑛16: 𝑛6\n  symbolize:\n    𝑛11: 𝑛15\n    𝑛12: 𝑛16\n  defer:\n    𝑛13: 𝑛11\n    𝑛14: 𝑛12\n  cast:\n    𝑛19: 𝑛13\n    𝑛20: 𝑛14\n  join:\n    on: 𝛿1\n    left: 𝑛19\n    right: 𝑛20\n    otherwise: L_fork\n"
            )
            $ \file ->
              withStdin
                "⟦ bit(fork) ↦ ⟦ if ↦ ξ.fork, φ ↦ ξ.fork( left ↦ FF-:Δ, right ↦ 00-:Δ ) ⟧, no ↦ Φ.bit( fork ↦ ⟦ λ ⤍ L_fork, left ↦ ∅, right ↦ ∅, on🌵 ↦ 00-:Δ, left🌵 ↦ ξ.left, right🌵 ↦ ξ.right ⟧ ), maybe ↦ Φ.bit( fork ↦ ⟦ λ ⤍ L_fork, left ↦ ∅, right ↦ ∅, on🌵 ↦ 𝜎1:λ, left🌵 ↦ ξ.left, right🌵 ↦ ξ.right ⟧ ), next(x) ↦ ⟦ φ ↦ ξ.x ⟧, down(i) ↦ ⟦ φ ↦ Φ.maybe.if( left ↦ Φ.no, right ↦ Φ.down( i ↦ Φ.next( x ↦ ξ.i ) ) ) ⟧, l🌵 ↦ ⟦ e1 ↦ Φ.down( i ↦ 𝜎3:λ ).if( left ↦ FF-:Δ, right ↦ 00-:Δ ) ⟧ ⟧"
                $ testCLISucceeded
                  [ "dataize"
                  , "--symbolic=" ++ file
                  , "--locator=Q.l🌵.e1"
                  , "--acyclic"
                  , "--max-loops=2"
                  , "--partial"
                  , "--minutes=" ++ path
                  , "--quiet"
                  , "--sweet"
                  , "--hide-rho"
                  , "--max-steps=1000"
                  , "--max-seconds=10"
                  ]
                  []
          records <- readProtocol path
          lines records `shouldSatisfy` any (isInfixOf "looped")

    it "dataizes with --sequence" $
      withStdin "[[ @ -> $.f(y -> [[ ]]), f -> [[ D> 00-, y -> ? ]] ]]" $
        testCLISucceeded
          ["dataize", "--sequence", "--output=latex", "--flat", "--sweet"]
          [ intercalate
              "\n"
              [ "\\begin{phiquation}"
              , "[[ @ -> |f| ( |y| -> [[]] ), |f|(|y|) -> |00-| : D ]] \\phiDataize[\\nameref{r:box}]"
              , "  \\phiDataize [[ @ -> |f| ( |y| -> [[]] ), |f|(|y|) -> |00-| : D ]] . @ \\phiMorph[\\nameref{r:dot}]"
              , "  \\phiMorph [[ |f|(|y|) -> |00-| : D ]] . |f| ( |y| -> [[]], \\phiTerminal{\\rho} -> Q ) \\phiMorph[\\nameref{r:dot}]"
              , "  \\phiMorph [[ D> |00-|, |y| -> ? ]] ( \\phiTerminal{\\rho} -> [[ |f|(|y|) -> |00-| : D ]], |y| -> [[]], \\phiTerminal{\\rho} -> Q ) \\phiNormalize[\\nameref{r:skip}]"
              , "  \\phiNormalize [[ D> |00-|, |y| -> ? ]] ( |y| -> [[]], \\phiTerminal{\\rho} -> Q ) \\phiNormalize[\\nameref{r:copy}]"
              , "  \\phiNormalize [[ D> |00-|, |y| -> [[]] ]] ( \\phiTerminal{\\rho} -> Q ) \\phiNormalize[\\nameref{r:skip}]"
              , "  \\phiNormalize [[ D> |00-|, |y| -> [[]] ]] \\phiDataize[\\nameref{r:delta}]"
              , "  \\phiDataize |00-|{.}"
              , "\\end{phiquation}"
              , "00-"
              ]
          ]

    it "keeps the delta step in --sequence under --quiet" $
      withStdin "[[ D> 01- ]]" $
        testCLISucceeded
          ["dataize", "--sequence", "--quiet", "--output=latex", "--flat", "--sweet"]
          [ intercalate
              "\n"
              [ "|01-| : D \\phiDataize[\\nameref{r:delta}]"
              , "  \\phiDataize |01-|{.}"
              , "\\end{phiquation}"
              ]
          ]

    it "ends the phi --sequence at the bare data" $
      withStdin "[[ D> 01- ]]" $
        testCLISucceeded
          ["dataize", "--sequence", "--quiet", "--flat", "--sweet"]
          ["01-:Δ\n01-"]

    it "focuses a compressed sequence whose meet replaces a step root"
      $ withStdin
        "[[ @ -> [[ @ -> $.c.plus( x -> 32.0 ), c -> 25.0 ]], bytes ↦ ⟦ φ ↦ ∅ ⟧, number(φ) -> [[ plus -> [[ ^ -> ?, x -> ?, L> L_number_plus ]] ]] ]]"
      $ testCLISucceeded
        [ "dataize"
        , symbolic
        , "--output=latex"
        , "--sweet"
        , "--nonumber"
        , "--compress"
        , "--canonize"
        , "--meet-prefix=dataization"
        , "--sequence"
        , "--flat"
        , "--quiet"
        , "--hide=Q.bytes"
        , "--hide=Q.number"
        , "--locator=Q.@"
        , "--focus=Q.@"
        , "--meet-length=5"
        , "--meet-popularity=1"
        ]
        [ "\\phinoMeet{dataization:1}{ [[ @ -> |c| . |plus| ( |x| -> |32.0| ), |c| -> |25.0| ]] } \\phiDataize[\\nameref{r:box}]"
        ]

    it "compresses a canonized whole-expression sequence into a meet"
      $ withStdin
        "[[ @ -> [[ @ -> $.c.plus( x -> 32.0 ), c -> 25.0 ]], bytes ↦ ⟦ φ ↦ ∅ ⟧, number(φ) -> [[ plus -> [[ ^ -> ?, x -> ?, L> L_number_plus ]] ]] ]]"
      $ testCLISucceeded
        [ "dataize"
        , symbolic
        , "--output=latex"
        , "--sweet"
        , "--nonumber"
        , "--compress"
        , "--canonize"
        , "--meet-prefix=dataization"
        , "--sequence"
        , "--flat"
        , "--quiet"
        , "--meet-length=5"
        , "--meet-popularity=1"
        ]
        ["\\phinoMeet{dataization:1}"]

    it "canonizes the residue it prints with --partial" $
      withStdin "[[ @ -> [[ L> Foo ]] ]]" $
        testCLISucceeded ["dataize", "--partial", "--canonize", "--flat", "--sweet"] ["Fn1:λ"]

    it "hides an object outside the residue --locator aims at with --partial" $
      withStdin "[[ t -> [[ @ -> [[ L> Foo ]] ]], o -> [[ D> 03- ]] ]]" $
        testCLISucceeded
          ["dataize", "--partial", "--locator=Q.t", "--hide=Q.o", "--flat", "--sweet"]
          ["Foo:λ"]

    it "dataizes with --locator" $
      withStdin "[[ ex -> [[ @ -> Q.x ]], x -> [[ D> 42- ]] ]]" $
        testCLISucceeded ["dataize", "--locator=Q.ex"] ["42-"]

    it "does not print bytes with --quiet" $
      withStdin "[[ D> 01- ]]" $
        testCLISucceeded ["dataize", "--quiet"] []

    describe "--abridged" $ do
      let wide =
            "⟦ t ↦ ⟦ φ ↦ ⟦ Δ ⤍ 01-02 ⟧, anfang ↦ ξ.schluss, mitte ↦ ξ.anfang, schluss ↦ ξ.mitte, rand ↦ ξ.schluss ⟧ ⟧"
          stuck =
            "⟦ t ↦ ⟦ λ ⤍ L_weit, anfang ↦ ξ.schluss, mitte ↦ ξ.anfang, schluss ↦ ξ.mitte, rand ↦ ξ.schluss ⟧ ⟧"
      it "folds a long formation in the text protocol" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withStdin stuck $
            testCLISucceeded
              [ "dataize"
              , "--locator=Q.t"
              , "--partial"
              , "--minutes=" ++ path
              , "--abridged"
              , "--sweet"
              , "--hide-rho"
              , "--quiet"
              ]
              []
          records <- readProtocol path
          lines records `shouldContain` ["  unanswered L_weit  # 𝔻(⟦ λ ⤍ L_weit, +4 ⟧)"]
      it "names a long formation in the XML protocol by its path rather than folding it" $
        withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
          hClose stream
          withStdin stuck $
            testCLISucceeded
              [ "dataize"
              , "--locator=Q.t"
              , "--partial"
              , "--protocol=" ++ path
              , "--abridged"
              , "--sweet"
              , "--hide-rho"
              , "--quiet"
              ]
              []
          records <- readProtocol path
          lines records `shouldContain` ["  <unanswered λ=\"L_weit\" by=\"dataize\">Φ.t</unanswered>"]
      forM_
        [ ("textXXXXXX.txt", "      𝛿·1·1 ≔ 01-02-..(8b)..-0B-0C")
        , ("XMLXXXXXX.xml", "      <dataized meta=\"𝛿·1·1\">01-02-..(8b)..-0B-0C</dataized>")
        ]
        ( \(template, line) ->
            it ("cuts a long datum a firing came down to under --abridged-data, as " ++ line) $
              withTempFile template $ \(path, stream) -> do
                hClose stream
                withLambdasOf (T.pack "- λ: L_outer\n  dataize:\n    𝛿1: ξ.arg\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n") $ \outer ->
                  withStdin "⟦ x ↦ ⟦ arg ↦ ⟦ Δ ⤍ 01-02-03-04-05-06-07-08-09-0A-0B-0C ⟧, λ ⤍ L_outer ⟧ ⟧" $
                    testCLISucceeded
                      [ "dataize"
                      , "--symbolic=" ++ outer
                      , "--locator=Q.x"
                      , "--partial"
                      , recording path
                      , "--abridged"
                      , "--abridged-data"
                      , "--sweet"
                      , "--hide-rho"
                      , "--quiet"
                      ]
                      []
                records <- readProtocol path
                lines records `shouldContain` [line]
        )
      forM_
        [ ("textXXXXXX.txt", "      𝛿·1·1 ≔ 30-31-32-33-34-35-36-37-38-39-41-42-43-44-45-46")
        ,
          ( "XMLXXXXXX.xml"
          , "      <dataized meta=\"𝛿·1·1\">30-31-32-33-34-35-36-37-38-39-41-42-43-44-45-46</dataized>"
          )
        ]
        ( \(template, line) ->
            it ("keeps a long datum a firing came down to whole without --abridged-data, as " ++ line) $
              withTempFile template $ \(path, stream) -> do
                hClose stream
                withLambdasOf (T.pack "- λ: L_hex\n  dataize:\n    𝛿1: ξ.arg\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n") $ \hex ->
                  withStdin "⟦ x ↦ ⟦ arg ↦ ⟦ Δ ⤍ 30-31-32-33-34-35-36-37-38-39-41-42-43-44-45-46 ⟧, λ ⤍ L_hex ⟧ ⟧" $
                    testCLISucceeded
                      [ "dataize"
                      , "--symbolic=" ++ hex
                      , "--locator=Q.x"
                      , "--partial"
                      , recording path
                      , "--abridged"
                      , "--sweet"
                      , "--hide-rho"
                      , "--quiet"
                      ]
                      []
                records <- readProtocol path
                lines records `shouldContain` [line]
        )
      it "folds a long formation under the width given as the value" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withStdin stuck $
            testCLISucceeded
              [ "dataize"
              , "--locator=Q.t"
              , "--partial"
              , "--minutes=" ++ path
              , "--abridged=64"
              , "--sweet"
              , "--hide-rho"
              , "--quiet"
              ]
              []
          records <- readProtocol path
          lines records `shouldContain` ["  unanswered L_weit  # 𝔻(⟦ λ ⤍ L_weit, +4 ⟧)"]
      it "keeps a formation whole under a width it fits in" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withStdin stuck $
            testCLISucceeded
              [ "dataize"
              , "--locator=Q.t"
              , "--partial"
              , "--minutes=" ++ path
              , "--abridged=200"
              , "--sweet"
              , "--hide-rho"
              , "--quiet"
              ]
              []
          records <- readProtocol path
          lines records
            `shouldContain` [ "  unanswered L_weit  # 𝔻(⟦ λ ⤍ L_weit, anfang ↦ schluss, mitte ↦ anfang, schluss ↦ mitte, rand ↦ schluss ⟧)"
                            ]
      it "refuses a width that is not a number" $
        withStdin wide $
          testCLIFailed
            ["dataize", "--locator=Q.t", "--protocol=breit.txt", "--abridged=breit"]
            ["cannot parse value `breit'"]
      it "leaves the printed result whole" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withStdin wide $
            testCLISucceeded
              ["morph", "--locator=Q.t", "--minutes=" ++ path, "--abridged", "--sweet", "--hide-rho", "--flat"]
              ["anfang ↦ schluss, mitte ↦ anfang"]
      it "refuses the flag without a protocol" $
        withStdin wide $
          testCLIFailed
            ["dataize", "--locator=Q.t", "--abridged"]
            ["The option --abridged requires --protocol"]
      it "refuses to cut the data in dataize without --abridged" $
        withStdin wide $
          testCLIFailed
            ["dataize", "--locator=Q.t", "--protocol=daten.txt", "--abridged-data"]
            ["The option --abridged-data requires --abridged"]
      it "refuses to cut the data in morph without --abridged" $
        withStdin wide $
          testCLIFailed
            ["morph", "--locator=Q.t", "--protocol=daten.xml", "--abridged-data"]
            ["The option --abridged-data requires --abridged"]

    describe "--headers" $ do
      it "refuses --headers without --sequence in rewrite" $
        withStdin "[[ ]]" $
          testCLIFailed
            ["rewrite", "--headers"]
            ["The option --headers requires --sequence, since only the intermediate steps get headers"]
      it "refuses --headers without --sequence in dataize" $
        withStdin "[[ ]]" $
          testCLIFailed
            ["dataize", "--locator=Q.t", "--headers"]
            ["The option --headers requires --sequence, since only the intermediate steps get headers"]
      it "refuses --headers without --sequence in morph" $
        withStdin "[[ ]]" $
          testCLIFailed
            ["morph", "--locator=Q.t", "--headers"]
            ["The option --headers requires --sequence, since only the intermediate steps get headers"]
      it "refuses --headers without --sequence when --sweet is used" $
        withStdin "[[ ]]" $
          testCLIFailed
            ["rewrite", "--headers", "--sweet"]
            ["The option --headers requires --sequence, since only the intermediate steps get headers"]
      it "refuses --headers without --sequence in dataize with --partial" $
        withStdin "[[ ]]" $
          testCLIFailed
            ["dataize", "--locator=Q.t", "--headers", "--partial"]
            ["The option --headers requires --sequence, since only the intermediate steps get headers"]
      it "accepts --headers with --sequence in rewrite" $
        withStdin "[[ ]]" $
          testCLISucceeded ["rewrite", "--headers", "--sequence"] ["=== Step #1"]
      it "accepts --headers with --sequence in dataize" $
        withStdin "[[ D> 01- ]]" $
          testCLISucceeded ["dataize", "--headers", "--sequence"] ["=== Step #1"]
      it "accepts --headers with --sequence in morph" $
        withStdin "[[ D> 01- ]]" $
          testCLISucceeded ["morph", "--headers", "--sequence"] ["=== Step #1"]

    describe "symbolic aliases" $ do
      let world =
            "⟦ bool(φ) ↦ ⟦⟧, number(φ) ↦ ⟦ eq(ρ, x) ↦ ⟦ λ ⤍ L_number_eq ⟧ ⟧, app ↦ Φ.number( φ ↦ ⟦ λ ⤍ 𝜎1 ⟧ ).eq( x ↦ ⟦ λ ⤍ 𝜎2 ⟧ ).φ ⟧"
          equality =
            "- λ: L_number_eq\n  alias: EQ\n  dataize:\n    𝛿1: $.ρ\n    𝛿2: $.x\n  𝑛: Φ.bool( φ ↦ ⟦ λ ⤍ 𝜎 ⟧ )"
          recordedCall :: String -> String -> String -> [String] -> IO (String, String, String)
          recordedCall command input table options =
            withTempFile "minutesXXXXXX.txt" $ \(minutes, one) ->
              withTempFile "protocolXXXXXX.xml" $ \(xml, two) -> do
                mapM_ hClose [one, two]
                (out, ()) <- withLambdasOf (T.pack table) $ \file ->
                  withStdin input $
                    withStdout
                      ( runCLI
                          ( [ command
                            , "--partial"
                            , "--locator=Q.app"
                            , "--symbolic=" ++ file
                            , "--minutes=" ++ minutes
                            , "--protocol=" ++ xml
                            ]
                              ++ options
                          )
                      )
                text <- readUtf8 minutes
                markup <- readUtf8 xml
                pure (out, text, markup)
      it "names the firing and its entry lines in full minutes, keeping the real name in XML" $ do
        (out, text, markup) <- recordedCall "dataize" world equality []
        out `shouldBe` "40-45-00-00-00-00-00-00\n"
        text `shouldContain` "𝔼(EQ):"
        text `shouldContain` "# 𝑛 of EQ\n"
        text `shouldNotContain` "𝔼(L_number_eq)"
        text `shouldNotContain` " of L_number_eq"
        markup `shouldContain` "<evaluate λ=\"L_number_eq\""
        markup `shouldContain` "<lambda λ=\"L_number_eq\" firings=\"1\"/>"
        markup `shouldNotContain` "λ=\"EQ\""
      it "prints the alias in terse minutes and keeps the same answer" $ do
        (out, text, _) <- recordedCall "morph" world equality ["--terse"]
        out `shouldBe` "⟦ λ ⤍ 𝜎3 ⟧\n"
        text `shouldBe` "𝜎3 ≔ EQ(𝜎1, 𝜎2)\n"
      it "keeps the real name when the entry has no alias" $ do
        (_, text, _) <-
          recordedCall
            "morph"
            world
            "- λ: L_number_eq\n  dataize:\n    𝛿1: $.ρ\n    𝛿2: $.x\n  𝑛: Φ.bool( φ ↦ ⟦ λ ⤍ 𝜎 ⟧ )"
            ["--terse"]
        text `shouldBe` "𝜎3 ≔ L_number_eq(𝜎1, 𝜎2)\n"
      it "escapes the alias as a function name in LaTeX" $ do
        (_, text, _) <-
          recordedCall
            "morph"
            world
            "- λ: L_number_eq\n  alias: IS_EQ\n  dataize:\n    𝛿1: $.ρ\n    𝛿2: $.x\n  𝑛: Φ.bool( φ ↦ ⟦ λ ⤍ 𝜎 ⟧ )"
            ["--terse", "--output=latex"]
        lines text
          `shouldContain` ["  \\sigma_{3} &\\coloneqq \\texttt{IS\\char95{}EQ}(\\sigma_{1}, \\sigma_{2})"]
      it "keeps the real name in a returned formation" $ do
        (out, _, _) <-
          recordedCall
            "morph"
            "⟦ bool(φ) ↦ ⟦⟧, number(φ) ↦ ⟦ eq(ρ, x) ↦ ⟦ λ ⤍ L_number_eq ⟧ ⟧, app ↦ Φ.number( φ ↦ ⟦ λ ⤍ 𝜎1 ⟧ ).eq( x ↦ ⟦ λ ⤍ 𝜎2 ⟧ ) ⟧"
            equality
            ["--terse"]
        out `shouldBe` "⟦ λ ⤍ L_number_eq, ρ ↦ Φ.number( φ ↦ ⟦ λ ⤍ 𝜎1 ⟧ ), x ↦ ⟦ λ ⤍ 𝜎2 ⟧ ⟧\n"
      it "shares an alias across a pattern while recalling only the same function" $ do
        let input =
              "⟦ number(φ) ↦ ⟦ plus(ρ, x) ↦ ⟦ λ ⤍ L_number_plus ⟧, times(ρ, x) ↦ ⟦ λ ⤍ L_number_times ⟧ ⟧, app ↦ ⟦ λ ⤍ L_collect, a ↦ Φ.number( φ ↦ ⟦ λ ⤍ 𝜎1 ⟧ ).plus( x ↦ ⟦ λ ⤍ 𝜎2 ⟧ ), b ↦ Φ.number( φ ↦ ⟦ λ ⤍ 𝜎1 ⟧ ).times( x ↦ ⟦ λ ⤍ 𝜎2 ⟧ ), c ↦ Φ.number( φ ↦ ⟦ λ ⤍ 𝜎1 ⟧ ).plus( x ↦ ⟦ λ ⤍ 𝜎2 ⟧ ) ⟧.φ ⟧"
            table =
              "- λ: L_number_(plus|times)\n  alias: OP\n  dataize:\n    𝛿1: $.ρ\n    𝛿2: $.x\n  𝑛: Φ.number( φ ↦ ⟦ λ ⤍ 𝜎 ⟧ )\n- λ: L_collect\n  dataize: {𝛿1: $.a, 𝛿2: $.b, 𝛿3: $.c}\n  𝑛: ⟦ φ ↦ ⟦ λ ⤍ 𝜎 ⟧ ⟧"
        (out, text, markup) <- recordedCall "morph" input table ["--acyclic", "--terse"]
        out `shouldBe` "⟦ λ ⤍ 𝜎5 ⟧\n"
        lines text `shouldBe` ["𝜎3 ≔ OP(𝜎1, 𝜎2)", "𝜎4 ≔ OP(𝜎1, 𝜎2)", "𝜎5 ≔ L_collect(𝜎3, 𝜎4, 𝜎3)"]
        markup `shouldContain` "<lambda λ=\"L_number_plus\" firings=\"2\"/>"
        markup `shouldContain` "<lambda λ=\"L_number_times\" firings=\"1\"/>"
        markup `shouldContain` "<recalled of=\"𝑛·1·6\" as=\"𝑛·2·10\"/>"
        markup `shouldNotContain` "λ=\"OP\""

    describe "--protocol" $ do
      let sum' =
            "[[ bytes ↦ ⟦ φ ↦ ∅ ⟧, number(φ) -> [[ plus(^, x) -> [[ L> L_number_plus ]] ]], @ -> 5.plus(x -> 6) ]]"
          chained =
            "[[ bytes ↦ ⟦ φ ↦ ∅ ⟧, number(φ) -> [[ plus(^, x) -> [[ L> L_number_plus ]] ]], @ -> 5.plus(x -> 6).plus(x -> 7) ]]"
          nested =
            "[[ bytes ↦ ⟦ φ ↦ ∅ ⟧, number(φ) -> [[ plus(^, x) -> [[ L> L_number_plus ]] ]], @ -> 5.plus(x -> 6.plus(x -> 7)) ]]"
          mixed =
            "[[ bytes ↦ ⟦ φ ↦ ∅ ⟧, number(φ) -> [[ plus(^, x) -> [[ L> L_number_plus ]], times(^, x) -> [[ L> L_number_times ]] ]], @ -> 5.plus(x -> 6).times(x -> 7) ]]"
      it "opens the protocol with the run it is the protocol of" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withStdin "[[ D> 01- ]]" $
            testCLISucceeded ["dataize", "--minutes=" ++ path, "--quiet"] []
          records <- readProtocol path
          records `shouldBe` "𝔻(Φ):\n  𝛿·0·1 ≔ 01-\n"

      it "adds the time, the depth, the firings and the memory to every line under --profile" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withStdin "[[ D> 01- ]]" $
            testCLISucceeded ["dataize", "--minutes=" ++ path, "--profile", "--quiet"] []
          records <- readProtocol path
          lines records
            `shouldSatisfy` all (\line -> all (`isInfixOf` line) [" ms, at ", ", depth ", ", firings ", ", heap ", ", peak "])

      it "refuses --profile without --minutes" $
        withStdin "[[ D> 01- ]]" $
          testCLIFailed ["dataize", "--profile", "--quiet"] ["The option --profile requires --minutes"]

      it "refuses --terse without --minutes" $
        withStdin "[[ D> 01- ]]" $
          testCLIFailed ["dataize", "--terse", "--quiet"] ["The option --terse requires --minutes"]

      it "refuses --terse together with --profile" $
        withStdin "[[ D> 01- ]]" $
          testCLIFailed
            ["morph", "--terse", "--profile", "--minutes=минуты.txt", "--quiet"]
            ["The options --terse and --profile cannot be used together"]

      forM_
        [
          ( "writes one line per symbol"
          , []
          , "x.foo(Φ.o-z):\n𝜎1 ≔ L_ni_ma(2.0, 0A-0B)\n𝜎2 ≔ 𝜎1.foo\n𝜎3 ≔ 𝜎2(k🌵 ↦ Φ.o-z)\n"
          )
        ,
          ( "writes one LaTeX environment"
          , ["--output=latex", "--nonumber"]
          , "\\providecommand\\phinoLooped[1]{\\text{looped }#1}\n\\providecommand\\phinoDeferred[1]{\\text{deferred }#1}\n\\begin{equation*}\n\\begin{split}\n  \\MoveEqLeft[1] \\texttt{x.foo}(\\text{\\phiq{Q . |o-z|}})\\colon \\\\\n  \\sigma_{1} &\\coloneqq \\texttt{L\\char95{}ni\\char95{}ma}(2.0, \\texttt{0A-0B}) \\\\\n  \\sigma_{2} &\\coloneqq \\text{\\phiq{\\sigma_1 . |foo|}} \\\\\n  \\sigma_{3} &\\coloneqq \\text{\\phiq{\\sigma_2 ( |k[U+1F335]| -> Q . |o-z| )}}\n\\end{split}\n\\end{equation*}\n"
          )
        ]
        ( \(desc, options, expected) ->
            it (desc ++ " under --terse") $
              withTempFile "minutesXXXXXX.txt" $ \(path, stream) -> do
                hClose stream
                withLambdasOf (T.pack "- λ: L_ni_ma\n  dataize: {𝛿1: $.a, 𝛿2: $.b}\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n") $ \file ->
                  withStdin
                    "⟦ bytes(φ) ↦ ⟦⟧, number(φ) ↦ ⟦⟧, o-z ↦ ⟦⟧, x ↦ ⟦ λ ⤍ L_ni_ma, a ↦ 2, b ↦ 0A-0B:Δ ⟧, app ↦ Φ.x.foo( k🌵 ↦ Φ.o-z ) ⟧"
                    $ testCLISucceeded
                      ( ["morph", "--symbolic=" ++ file, "--locator=Q.app", "--terse", "--minutes=" ++ path, "--quiet"]
                          ++ options
                      )
                      []
                records <- readUtf8 path
                records `shouldBe` expected
        )

      it "writes a cut through a macro of its own under --terse" $
        withTempFile "minutesXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withLambdasOf (T.pack "- λ: L_down\n  morph: {𝑛1: $.x}\n  𝑛: Φ.down( x ↦ 𝑛1 )\n") $ \file ->
            withStdin "⟦ down ↦ ⟦ x ↦ ∅, λ ⤍ L_down ⟧, y ↦ Φ.down( x ↦ ⟦ λ ⤍ 𝜎7 ⟧ ).φ ⟧" $
              testCLISucceeded
                [ "morph"
                , "--symbolic=" ++ file
                , "--locator=Q.y"
                , "--acyclic"
                , "--terse"
                , "--output=latex"
                , "--minutes=" ++ path
                , "--quiet"
                ]
                []
          records <- readUtf8 path
          lines records
            `shouldContain` ["  \\sigma_{2} &\\coloneqq \\phinoLooped{\\text{\\phiq{Q . |down| ( |x| -> \\sigma_1 ) . @}}}"]

      it "writes a deferred call through a macro of its own under --terse" $
        withTempFile "minutesXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withLambdasOf (T.pack "- λ: L_late\n  morph: {𝑛1: $.x}\n  defer: {𝑛2: 𝑛1}\n  𝑛: 𝑛2\n") $ \file ->
            withStdin "⟦ kid ↦ ⟦ u ↦ ∅, φ ↦ ξ.u ⟧, y ↦ ⟦ λ ⤍ L_late, x ↦ Φ.kid( u ↦ ⟦ λ ⤍ 𝜎7 ⟧ ) ⟧.φ ⟧" $
              testCLISucceeded
                [ "morph"
                , "--symbolic=" ++ file
                , "--locator=Q.y"
                , "--terse"
                , "--output=latex"
                , "--minutes=" ++ path
                , "--quiet"
                ]
                []
          records <- readUtf8 path
          lines records
            `shouldContain` ["  \\sigma_{2} &\\coloneqq \\phinoDeferred{\\text{\\phiq{Q . |kid| ( |u| -> \\sigma_1 )}}} \\\\"]

      it "numbers the equation of --terse without --nonumber" $
        withTempFile "minutesXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withLambdasOf (T.pack "- λ: L_one\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n") $ \file ->
            withStdin "⟦ y ↦ ⟦ λ ⤍ L_one ⟧.φ ⟧" $
              testCLISucceeded
                [ "morph"
                , "--symbolic=" ++ file
                , "--locator=Q.y"
                , "--terse"
                , "--output=latex"
                , "--minutes=" ++ path
                , "--quiet"
                ]
                []
          records <- readUtf8 path
          filter (isInfixOf "{equation") (lines records) `shouldBe` ["\\begin{equation}", "\\end{equation}"]

      it "opens the protocol with a header naming the phino that wrote it" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withStdin "[[ D> 01- ]]" $
            testCLISucceeded ["dataize", "--minutes=" ++ path, "--quiet"] []
          records <- readUtf8 path
          records `shouldSatisfy` isPrefixOf ("# Written by phino " ++ showVersion version ++ " ")

      it "writes the command line of the run into the header" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withStdin "[[ D> 01- ]]" $
            testCLISucceeded ["dataize", "--minutes=" ++ takeFileName path, "--quiet"] []
          records <- readUtf8 path
          lines records
            `shouldContain` ["# Command: phino dataize --minutes=" ++ takeFileName path ++ " --quiet"]

      it "writes the world read from the standard input into the header" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withStdin "⟦ t ↦ ⟦ Δ ⤍ 01- ⟧ ⟧" $
            testCLISucceeded ["dataize", "--locator=Q.t", "--minutes=" ++ path, "--quiet"] []
          records <- readUtf8 path
          lines records `shouldContain` ["# World: stdin, 1 line, 32 bytes, 1 object at the top, 2 bindings"]

      it "writes the world read from a file into the header" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withTempFileContent "worldXXXXXX.phi" "[[\n  t -> [[ D> 01- ]]\n]]\n" $ \world -> do
            testCLISucceeded ["dataize", "--locator=Q.t", "--minutes=" ++ path, "--quiet", world] []
            records <- readUtf8 path
            lines records
              `shouldContain` [printf "# World: %s, 3 lines, 26 bytes, 1 object at the top, 2 bindings" world]

      it "writes the λ functions of the run into the header" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withStdin sum' $
            testCLISucceeded ["dataize", symbolic, "--minutes=" ++ path, "--quiet"] []
          records <- readUtf8 path
          lines records `shouldContain` [printf "# Symbolic: %s, 5 entries" lambdasFile]

      it "writes the locator of the run into the header" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withStdin "⟦ t ↦ ⟦ Δ ⤍ 01- ⟧ ⟧" $
            testCLISucceeded ["dataize", "--locator=Q.t", "--minutes=" ++ path, "--quiet"] []
          records <- readUtf8 path
          lines records `shouldContain` ["# Locator: Φ.t"]

      it "writes the expression the locator points at into the header" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withStdin "⟦ t ↦ ⟦ Δ ⤍ 01- ⟧ ⟧" $
            testCLISucceeded ["dataize", "--locator=Q.t", "--minutes=" ++ path, "--quiet"] []
          records <- readUtf8 path
          lines records `shouldContain` ["# Expression: ⟦ Δ ⤍ 01- ⟧"]

      it "writes the expression given to --inside into the header" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withStdin "⟦ t ↦ ⟦ Δ ⤍ 01- ⟧ ⟧" $
            testCLISucceeded ["morph", "--inside=Φ.t", "--minutes=" ++ path, "--quiet"] []
          records <- readUtf8 path
          lines records `shouldContain` ["# Expression: Φ.t"]

      it "writes the header into the XML protocol" $
        withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
          hClose stream
          withStdin "⟦ t ↦ ⟦ Δ ⤍ 01- ⟧ ⟧" $
            testCLISucceeded ["dataize", "--locator=Q.t", "--protocol=" ++ path, "--quiet"] []
          records <- readUtf8 path
          lines records `shouldContain` ["  <locator>Φ.t</locator>"]

      it "closes the protocol with its msec on the third line from the end" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withStdin sum' $
            testCLISucceeded ["dataize", symbolic, "--minutes=" ++ path, "--quiet"] []
          records <- readUtf8 path
          (lines records !! (length (lines records) - 3)) `shouldSatisfy` isPrefixOf "msec "

      it "closes the protocol with the firings it counted" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withStdin sum' $
            testCLISucceeded ["dataize", symbolic, "--minutes=" ++ path, "--quiet"] []
          records <- readUtf8 path
          lines records `shouldContain` ["firings 1"]

      it "closes the protocol with its fps on the last line" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withStdin sum' $
            testCLISucceeded ["dataize", symbolic, "--minutes=" ++ path, "--quiet"] []
          records <- readUtf8 path
          last (lines records) `shouldSatisfy` isPrefixOf "fps "

      it "closes the protocol with zero firings when the run fires nothing" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withStdin "[[ D> 01- ]]" $
            testCLISucceeded ["dataize", "--minutes=" ++ path, "--quiet"] []
          records <- readUtf8 path
          lines records `shouldContain` ["firings 0"]

      it "writes one line per operand and one per answer of a firing" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withStdin sum' $
            testCLISucceeded ["dataize", symbolic, "--minutes=" ++ path, "--quiet", "--sweet", "--hide-rho"] []
          records <- readProtocol path
          lines records
            `shouldBe` [ "𝔻(Φ):"
                       , "  boxed 𝑛·0·1 ≔ Φ.φ"
                       , "  normalized 𝑛·0·2 ≔ 5.0.plus( x ↦ 6.0 )  # Φ.φ"
                       , "  𝕄(𝑛·0·1):"
                       , "    normalized 𝑛·0·3 ≔ ⟦ φ ↦ ∅, plus(x) ↦ L_number_plus:λ ⟧  # Φ.number"
                       , "    𝑛·0·4 ≔ 5.0"
                       , "    𝑛·0·5 ≔ ⟦ plus(x) ↦ L_number_plus:λ, φ ↦ Φ.bytes( φ ↦ 40-14-00-00-00-00-00-00:Δ ) ⟧"
                       , "    normalized 𝑛·0·6 ≔ ⟦ x ↦ ∅, λ ⤍ L_number_plus ⟧  # 𝑛·0·5.plus"
                       , "    𝑛·0·7 ≔ 𝑛·0·4.plus( x ↦ 6.0 )"
                       , "    𝑛·0·8 ≔ ⟦ λ ⤍ L_number_plus, x ↦ 6.0 ⟧"
                       , "    morphed 𝑛·0·9 ≔ 𝑛·0·8"
                       , "  𝔼(L_number_plus):  # 𝔻(𝑛·0·1)"
                       , "    𝔻(ξ.ρ):"
                       , "      𝕄(ξ.ρ):"
                       , "        𝑛·1·1 ≔ 5.0"
                       , "        𝑛·1·2 ≔ ⟦ plus(x) ↦ L_number_plus:λ, φ ↦ Φ.bytes( φ ↦ 40-14-00-00-00-00-00-00:Δ ) ⟧"
                       , "        morphed 𝑛·1·3 ≔ 𝑛·1·2"
                       , "      boxed 𝑛·1·4 ≔ 𝑛·1·3.φ"
                       , "      normalized 𝑛·1·5 ≔ Φ.bytes( φ ↦ 40-14-00-00-00-00-00-00:Δ )  # 𝑛·1·4"
                       , "      𝕄(𝑛·1·4):"
                       , "        normalized 𝑛·1·6 ≔ ∅:φ  # Φ.bytes"
                       , "        𝑛·1·7 ≔ Φ.bytes( φ ↦ 40-14-00-00-00-00-00-00:Δ )"
                       , "        𝑛·1·8 ≔ 40-14-00-00-00-00-00-00:Δ:φ"
                       , "        morphed 𝑛·1·9 ≔ 𝑛·1·8"
                       , "      boxed 𝑛·1·10 ≔ 𝑛·1·9.φ"
                       , "      normalized 𝑛·1·11 ≔ 40-14-00-00-00-00-00-00:Δ  # 𝑛·1·10"
                       , "      𝛿·1·1 ≔ 40-14-00-00-00-00-00-00  # 5.0"
                       , "    𝛿1·1 ≔ 𝛿·1·1  # 𝔻(ξ.ρ)"
                       , "    𝔻(ξ.x):"
                       , "      𝕄(ξ.x):"
                       , "        𝑛·1·12 ≔ 6.0"
                       , "        𝑛·1·13 ≔ ⟦ plus(x) ↦ L_number_plus:λ, φ ↦ Φ.bytes( φ ↦ 40-18-00-00-00-00-00-00:Δ ) ⟧"
                       , "        morphed 𝑛·1·14 ≔ 𝑛·1·13"
                       , "      boxed 𝑛·1·15 ≔ 𝑛·1·14.φ"
                       , "      normalized 𝑛·1·16 ≔ Φ.bytes( φ ↦ 40-18-00-00-00-00-00-00:Δ )  # 𝑛·1·15"
                       , "      𝕄(𝑛·1·15):"
                       , "        𝑛·1·17 ≔ Φ.bytes( φ ↦ 40-18-00-00-00-00-00-00:Δ )"
                       , "        𝑛·1·18 ≔ 40-18-00-00-00-00-00-00:Δ:φ"
                       , "        morphed 𝑛·1·19 ≔ 𝑛·1·18"
                       , "      boxed 𝑛·1·20 ≔ 𝑛·1·19.φ"
                       , "      normalized 𝑛·1·21 ≔ 40-18-00-00-00-00-00-00:Δ  # 𝑛·1·20"
                       , "      𝛿·1·2 ≔ 40-18-00-00-00-00-00-00  # 6.0"
                       , "    𝛿2·1 ≔ 𝛿·1·2  # 𝔻(ξ.x)"
                       , "    𝑛·1·22 ≔ Φ.number( φ ↦ 𝜎1:λ )  # 𝑛 of L_number_plus"
                       , "    𝕄(𝑛·1·22):"
                       , "      𝑛·1·23 ≔ Φ.number( φ ↦ 𝜎1:λ )"
                       , "      𝑛·1·24 ≔ ⟦ plus(x) ↦ L_number_plus:λ, φ ↦ 𝜎1:λ ⟧"
                       , "      morphed 𝑛·1·25 ≔ 𝑛·1·24"
                       , "    𝑛·1·26 ≔ 𝑛·1·25  # 𝕄(𝑛·1·22)"
                       , "    evaluated 𝑛·1·27 ≔ 𝑛·1·26  # 𝑛·0·8"
                       , "  boxed 𝑛·0·10 ≔ 𝑛·1·27.φ"
                       , "  normalized 𝑛·0·11 ≔ 𝜎1:λ  # 𝑛·0·10"
                       , "  𝛿·0·1 ≔ 𝔻(𝜎1:λ)"
                       ]

      it "writes what every morphing a dataization ran came to" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withLambdasOf (T.pack "- λ: L_make\n  𝑛: ⟦ φ ↦ Φ.bytes( φ ↦ ⟦ λ ⤍ 𝜎 ⟧ ) ⟧\n") $ \makes ->
            withStdin "⟦ bytes ↦ ⟦ φ ↦ ∅ ⟧, make ↦ ⟦ λ ⤍ L_make ⟧, foo ↦ ⟦ φ ↦ Φ.make ⟧, e ↦ Φ.foo ⟧" $
              testCLISucceeded
                [ "dataize"
                , "--symbolic=" ++ makes
                , "--locator=Q.e"
                , "--partial"
                , "--minutes=" ++ path
                , "--quiet"
                , "--sweet"
                , "--hide-rho"
                ]
                []
          records <- readProtocol path
          lines records
            `shouldBe` [ "𝔻(Φ.e):"
                       , "  𝕄(Φ.e):"
                       , "    remembered 𝑛·0·1 ≡ Φ.foo  # Φ.make:φ"
                       , "    morphed 𝑛·0·2 ≔ 𝑛·0·1"
                       , "  boxed 𝑛·0·3 ≔ 𝑛·0·2.φ"
                       , "  normalized 𝑛·0·4 ≔ Φ.make  # 𝑛·0·3"
                       , "  𝕄(𝑛·0·3):"
                       , "    remembered 𝑛·0·5 ≡ Φ.make  # L_make:λ"
                       , "    morphed 𝑛·0·6 ≔ 𝑛·0·5"
                       , "  𝔼(L_make):  # 𝔻(𝑛·0·3)"
                       , "    𝑛·1·1 ≔ Φ.bytes( φ ↦ 𝜎1:λ ):φ  # 𝑛 of L_make"
                       , "    𝕄(𝑛·1·1):"
                       , "      morphed 𝑛·1·2 ≔ Φ.bytes( φ ↦ 𝜎1:λ ):φ"
                       , "    𝑛·1·3 ≔ 𝑛·1·2  # 𝕄(𝑛·1·1)"
                       , "    remembered 𝑛·1·3 ≡ 𝑛·0·5"
                       , "    evaluated 𝑛·1·4 ≔ 𝑛·1·3  # 𝑛·0·5"
                       , "  boxed 𝑛·0·7 ≔ 𝑛·1·4.φ"
                       , "  normalized 𝑛·0·8 ≔ Φ.bytes( φ ↦ 𝜎1:λ )  # 𝑛·0·7"
                       , "  𝕄(𝑛·0·7):"
                       , "    normalized 𝑛·0·9 ≔ ∅:φ  # Φ.bytes"
                       , "    𝑛·0·10 ≔ Φ.bytes( φ ↦ 𝜎1:λ )"
                       , "    𝑛·0·11 ≔ 𝜎1:λ:φ"
                       , "    morphed 𝑛·0·12 ≔ 𝑛·0·11"
                       , "  boxed 𝑛·0·13 ≔ 𝑛·0·12.φ"
                       , "  normalized 𝑛·0·14 ≔ 𝜎1:λ  # 𝑛·0·13"
                       , "  𝛿·0·1 ≔ 𝔻(𝜎1:λ)"
                       ]

      it "numbers the firings of one entry apart and names the symbol between them" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withStdin chained $
            testCLISucceeded ["dataize", symbolic, "--minutes=" ++ path, "--quiet", "--sweet", "--hide-rho"] []
          records <- readProtocol path
          lines records
            `shouldBe` [ "𝔻(Φ):"
                       , "  boxed 𝑛·0·1 ≔ Φ.φ"
                       , "  normalized 𝑛·0·2 ≔ 5.0.plus( x ↦ 6.0 ).plus( x ↦ 7.0 )  # Φ.φ"
                       , "  𝕄(𝑛·0·1):"
                       , "    normalized 𝑛·0·3 ≔ ⟦ φ ↦ ∅, plus(x) ↦ L_number_plus:λ ⟧  # Φ.number"
                       , "    𝑛·0·4 ≔ 5.0"
                       , "    𝑛·0·5 ≔ ⟦ plus(x) ↦ L_number_plus:λ, φ ↦ Φ.bytes( φ ↦ 40-14-00-00-00-00-00-00:Δ ) ⟧"
                       , "    normalized 𝑛·0·6 ≔ ⟦ x ↦ ∅, λ ⤍ L_number_plus ⟧  # 𝑛·0·5.plus"
                       , "    𝑛·0·7 ≔ 𝑛·0·4.plus( x ↦ 6.0 )"
                       , "    𝑛·0·8 ≔ ⟦ λ ⤍ L_number_plus, x ↦ 6.0 ⟧"
                       , "    𝔼(L_number_plus):"
                       , "      𝔻(ξ.ρ):"
                       , "        𝕄(ξ.ρ):"
                       , "          𝑛·1·1 ≔ 5.0"
                       , "          𝑛·1·2 ≔ ⟦ plus(x) ↦ L_number_plus:λ, φ ↦ Φ.bytes( φ ↦ 40-14-00-00-00-00-00-00:Δ ) ⟧"
                       , "          morphed 𝑛·1·3 ≔ 𝑛·1·2"
                       , "        boxed 𝑛·1·4 ≔ 𝑛·1·3.φ"
                       , "        normalized 𝑛·1·5 ≔ Φ.bytes( φ ↦ 40-14-00-00-00-00-00-00:Δ )  # 𝑛·1·4"
                       , "        𝕄(𝑛·1·4):"
                       , "          normalized 𝑛·1·6 ≔ ∅:φ  # Φ.bytes"
                       , "          𝑛·1·7 ≔ Φ.bytes( φ ↦ 40-14-00-00-00-00-00-00:Δ )"
                       , "          𝑛·1·8 ≔ 40-14-00-00-00-00-00-00:Δ:φ"
                       , "          morphed 𝑛·1·9 ≔ 𝑛·1·8"
                       , "        boxed 𝑛·1·10 ≔ 𝑛·1·9.φ"
                       , "        normalized 𝑛·1·11 ≔ 40-14-00-00-00-00-00-00:Δ  # 𝑛·1·10"
                       , "        𝛿·1·1 ≔ 40-14-00-00-00-00-00-00  # 5.0"
                       , "      𝛿1·1 ≔ 𝛿·1·1  # 𝔻(ξ.ρ)"
                       , "      𝔻(ξ.x):"
                       , "        𝕄(ξ.x):"
                       , "          𝑛·1·12 ≔ 6.0"
                       , "          𝑛·1·13 ≔ ⟦ plus(x) ↦ L_number_plus:λ, φ ↦ Φ.bytes( φ ↦ 40-18-00-00-00-00-00-00:Δ ) ⟧"
                       , "          morphed 𝑛·1·14 ≔ 𝑛·1·13"
                       , "        boxed 𝑛·1·15 ≔ 𝑛·1·14.φ"
                       , "        normalized 𝑛·1·16 ≔ Φ.bytes( φ ↦ 40-18-00-00-00-00-00-00:Δ )  # 𝑛·1·15"
                       , "        𝕄(𝑛·1·15):"
                       , "          𝑛·1·17 ≔ Φ.bytes( φ ↦ 40-18-00-00-00-00-00-00:Δ )"
                       , "          𝑛·1·18 ≔ 40-18-00-00-00-00-00-00:Δ:φ"
                       , "          morphed 𝑛·1·19 ≔ 𝑛·1·18"
                       , "        boxed 𝑛·1·20 ≔ 𝑛·1·19.φ"
                       , "        normalized 𝑛·1·21 ≔ 40-18-00-00-00-00-00-00:Δ  # 𝑛·1·20"
                       , "        𝛿·1·2 ≔ 40-18-00-00-00-00-00-00  # 6.0"
                       , "      𝛿2·1 ≔ 𝛿·1·2  # 𝔻(ξ.x)"
                       , "      𝑛·1·22 ≔ Φ.number( φ ↦ 𝜎1:λ )  # 𝑛 of L_number_plus"
                       , "      𝕄(𝑛·1·22):"
                       , "        𝑛·1·23 ≔ Φ.number( φ ↦ 𝜎1:λ )"
                       , "        𝑛·1·24 ≔ ⟦ plus(x) ↦ L_number_plus:λ, φ ↦ 𝜎1:λ ⟧"
                       , "        morphed 𝑛·1·25 ≔ 𝑛·1·24"
                       , "      𝑛·1·26 ≔ 𝑛·1·25  # 𝕄(𝑛·1·22)"
                       , "      evaluated 𝑛·1·27 ≔ 𝑛·1·26  # 𝑛·0·8"
                       , "    normalized 𝑛·0·9 ≔ ⟦ x ↦ ∅, λ ⤍ L_number_plus ⟧  # 𝑛·1·27.plus"
                       , "    𝑛·0·10 ≔ 𝑛·1·23.plus( x ↦ 7.0 )"
                       , "    𝑛·0·11 ≔ ⟦ λ ⤍ L_number_plus, x ↦ 7.0 ⟧"
                       , "    morphed 𝑛·0·12 ≔ 𝑛·0·11"
                       , "  𝔼(L_number_plus):  # 𝔻(𝑛·0·1)"
                       , "    𝔻(ξ.ρ):"
                       , "      𝕄(ξ.ρ):"
                       , "        𝑛·2·1 ≔ Φ.number( φ ↦ 𝜎1:λ )"
                       , "        𝑛·2·2 ≔ ⟦ plus(x) ↦ L_number_plus:λ, φ ↦ 𝜎1:λ ⟧"
                       , "        morphed 𝑛·2·3 ≔ 𝑛·1·26"
                       , "      boxed 𝑛·2·4 ≔ 𝑛·2·3.φ"
                       , "      normalized 𝑛·2·5 ≔ 𝜎1:λ  # 𝑛·2·4"
                       , "      𝛿·2·1 ≔ 𝔻(𝜎1:λ)"
                       , "    𝛿1·2 ≔ 𝛿·2·1  # 𝔻(ξ.ρ)"
                       , "    𝔻(ξ.x):"
                       , "      𝕄(ξ.x):"
                       , "        𝑛·2·6 ≔ 7.0"
                       , "        𝑛·2·7 ≔ ⟦ plus(x) ↦ L_number_plus:λ, φ ↦ Φ.bytes( φ ↦ 40-1C-00-00-00-00-00-00:Δ ) ⟧"
                       , "        morphed 𝑛·2·8 ≔ 𝑛·2·7"
                       , "      boxed 𝑛·2·9 ≔ 𝑛·2·8.φ"
                       , "      normalized 𝑛·2·10 ≔ Φ.bytes( φ ↦ 40-1C-00-00-00-00-00-00:Δ )  # 𝑛·2·9"
                       , "      𝕄(𝑛·2·9):"
                       , "        𝑛·2·11 ≔ Φ.bytes( φ ↦ 40-1C-00-00-00-00-00-00:Δ )"
                       , "        𝑛·2·12 ≔ 40-1C-00-00-00-00-00-00:Δ:φ"
                       , "        morphed 𝑛·2·13 ≔ 𝑛·2·12"
                       , "      boxed 𝑛·2·14 ≔ 𝑛·2·13.φ"
                       , "      normalized 𝑛·2·15 ≔ 40-1C-00-00-00-00-00-00:Δ  # 𝑛·2·14"
                       , "      𝛿·2·2 ≔ 40-1C-00-00-00-00-00-00  # 7.0"
                       , "    𝛿2·2 ≔ 𝛿·2·2  # 𝔻(ξ.x)"
                       , "    𝑛·2·16 ≔ Φ.number( φ ↦ 𝜎2:λ )  # 𝑛 of L_number_plus"
                       , "    𝕄(𝑛·2·16):"
                       , "      𝑛·2·17 ≔ Φ.number( φ ↦ 𝜎2:λ )"
                       , "      𝑛·2·18 ≔ ⟦ plus(x) ↦ L_number_plus:λ, φ ↦ 𝜎2:λ ⟧"
                       , "      morphed 𝑛·2·19 ≔ 𝑛·2·18"
                       , "    𝑛·2·20 ≔ 𝑛·2·19  # 𝕄(𝑛·2·16)"
                       , "    evaluated 𝑛·2·21 ≔ 𝑛·2·20  # 𝑛·0·11"
                       , "  boxed 𝑛·0·13 ≔ 𝑛·2·21.φ"
                       , "  normalized 𝑛·0·14 ≔ 𝜎2:λ  # 𝑛·0·13"
                       , "  𝛿·0·1 ≔ 𝔻(𝜎2:λ)"
                       ]

      it "numbers the firings of different entries apart" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withStdin mixed $
            testCLISucceeded ["dataize", symbolic, "--minutes=" ++ path, "--quiet", "--sweet", "--hide-rho"] []
          records <- readProtocol path
          lines records
            `shouldBe` [ "𝔻(Φ):"
                       , "  boxed 𝑛·0·1 ≔ Φ.φ"
                       , "  normalized 𝑛·0·2 ≔ 5.0.plus( x ↦ 6.0 ).times( x ↦ 7.0 )  # Φ.φ"
                       , "  𝕄(𝑛·0·1):"
                       , "    normalized 𝑛·0·3 ≔ ⟦ φ ↦ ∅, plus(x) ↦ L_number_plus:λ, times(x) ↦ L_number_times:λ ⟧  # Φ.number"
                       , "    𝑛·0·4 ≔ 5.0"
                       , "    𝑛·0·5 ≔ ⟦ plus(x) ↦ L_number_plus:λ, times(x) ↦ L_number_times:λ, φ ↦ Φ.bytes( φ ↦ 40-14-00-00-00-00-00-00:Δ ) ⟧"
                       , "    normalized 𝑛·0·6 ≔ ⟦ x ↦ ∅, λ ⤍ L_number_plus ⟧  # 𝑛·0·5.plus"
                       , "    𝑛·0·7 ≔ 𝑛·0·4.plus( x ↦ 6.0 )"
                       , "    𝑛·0·8 ≔ ⟦ λ ⤍ L_number_plus, x ↦ 6.0 ⟧"
                       , "    𝔼(L_number_plus):"
                       , "      𝔻(ξ.ρ):"
                       , "        𝕄(ξ.ρ):"
                       , "          𝑛·1·1 ≔ 5.0"
                       , "          𝑛·1·2 ≔ ⟦ plus(x) ↦ L_number_plus:λ, times(x) ↦ L_number_times:λ, φ ↦ Φ.bytes( φ ↦ 40-14-00-00-00-00-00-00:Δ ) ⟧"
                       , "          morphed 𝑛·1·3 ≔ 𝑛·1·2"
                       , "        boxed 𝑛·1·4 ≔ 𝑛·1·3.φ"
                       , "        normalized 𝑛·1·5 ≔ Φ.bytes( φ ↦ 40-14-00-00-00-00-00-00:Δ )  # 𝑛·1·4"
                       , "        𝕄(𝑛·1·4):"
                       , "          normalized 𝑛·1·6 ≔ ∅:φ  # Φ.bytes"
                       , "          𝑛·1·7 ≔ Φ.bytes( φ ↦ 40-14-00-00-00-00-00-00:Δ )"
                       , "          𝑛·1·8 ≔ 40-14-00-00-00-00-00-00:Δ:φ"
                       , "          morphed 𝑛·1·9 ≔ 𝑛·1·8"
                       , "        boxed 𝑛·1·10 ≔ 𝑛·1·9.φ"
                       , "        normalized 𝑛·1·11 ≔ 40-14-00-00-00-00-00-00:Δ  # 𝑛·1·10"
                       , "        𝛿·1·1 ≔ 40-14-00-00-00-00-00-00  # 5.0"
                       , "      𝛿1·1 ≔ 𝛿·1·1  # 𝔻(ξ.ρ)"
                       , "      𝔻(ξ.x):"
                       , "        𝕄(ξ.x):"
                       , "          𝑛·1·12 ≔ 6.0"
                       , "          𝑛·1·13 ≔ ⟦ plus(x) ↦ L_number_plus:λ, times(x) ↦ L_number_times:λ, φ ↦ Φ.bytes( φ ↦ 40-18-00-00-00-00-00-00:Δ ) ⟧"
                       , "          morphed 𝑛·1·14 ≔ 𝑛·1·13"
                       , "        boxed 𝑛·1·15 ≔ 𝑛·1·14.φ"
                       , "        normalized 𝑛·1·16 ≔ Φ.bytes( φ ↦ 40-18-00-00-00-00-00-00:Δ )  # 𝑛·1·15"
                       , "        𝕄(𝑛·1·15):"
                       , "          𝑛·1·17 ≔ Φ.bytes( φ ↦ 40-18-00-00-00-00-00-00:Δ )"
                       , "          𝑛·1·18 ≔ 40-18-00-00-00-00-00-00:Δ:φ"
                       , "          morphed 𝑛·1·19 ≔ 𝑛·1·18"
                       , "        boxed 𝑛·1·20 ≔ 𝑛·1·19.φ"
                       , "        normalized 𝑛·1·21 ≔ 40-18-00-00-00-00-00-00:Δ  # 𝑛·1·20"
                       , "        𝛿·1·2 ≔ 40-18-00-00-00-00-00-00  # 6.0"
                       , "      𝛿2·1 ≔ 𝛿·1·2  # 𝔻(ξ.x)"
                       , "      𝑛·1·22 ≔ Φ.number( φ ↦ 𝜎1:λ )  # 𝑛 of L_number_plus"
                       , "      𝕄(𝑛·1·22):"
                       , "        𝑛·1·23 ≔ Φ.number( φ ↦ 𝜎1:λ )"
                       , "        𝑛·1·24 ≔ ⟦ plus(x) ↦ L_number_plus:λ, times(x) ↦ L_number_times:λ, φ ↦ 𝜎1:λ ⟧"
                       , "        morphed 𝑛·1·25 ≔ 𝑛·1·24"
                       , "      𝑛·1·26 ≔ 𝑛·1·25  # 𝕄(𝑛·1·22)"
                       , "      evaluated 𝑛·1·27 ≔ 𝑛·1·26  # 𝑛·0·8"
                       , "    normalized 𝑛·0·9 ≔ ⟦ x ↦ ∅, λ ⤍ L_number_times ⟧  # 𝑛·1·27.times"
                       , "    𝑛·0·10 ≔ 𝑛·1·23.times( x ↦ 7.0 )"
                       , "    𝑛·0·11 ≔ ⟦ λ ⤍ L_number_times, x ↦ 7.0 ⟧"
                       , "    morphed 𝑛·0·12 ≔ 𝑛·0·11"
                       , "  𝔼(L_number_times):  # 𝔻(𝑛·0·1)"
                       , "    𝔻(ξ.ρ):"
                       , "      𝕄(ξ.ρ):"
                       , "        𝑛·2·1 ≔ Φ.number( φ ↦ 𝜎1:λ )"
                       , "        𝑛·2·2 ≔ ⟦ plus(x) ↦ L_number_plus:λ, times(x) ↦ L_number_times:λ, φ ↦ 𝜎1:λ ⟧"
                       , "        morphed 𝑛·2·3 ≔ 𝑛·1·26"
                       , "      boxed 𝑛·2·4 ≔ 𝑛·2·3.φ"
                       , "      normalized 𝑛·2·5 ≔ 𝜎1:λ  # 𝑛·2·4"
                       , "      𝛿·2·1 ≔ 𝔻(𝜎1:λ)"
                       , "    𝛿1·2 ≔ 𝛿·2·1  # 𝔻(ξ.ρ)"
                       , "    𝔻(ξ.x):"
                       , "      𝕄(ξ.x):"
                       , "        𝑛·2·6 ≔ 7.0"
                       , "        𝑛·2·7 ≔ ⟦ plus(x) ↦ L_number_plus:λ, times(x) ↦ L_number_times:λ, φ ↦ Φ.bytes( φ ↦ 40-1C-00-00-00-00-00-00:Δ ) ⟧"
                       , "        morphed 𝑛·2·8 ≔ 𝑛·2·7"
                       , "      boxed 𝑛·2·9 ≔ 𝑛·2·8.φ"
                       , "      normalized 𝑛·2·10 ≔ Φ.bytes( φ ↦ 40-1C-00-00-00-00-00-00:Δ )  # 𝑛·2·9"
                       , "      𝕄(𝑛·2·9):"
                       , "        𝑛·2·11 ≔ Φ.bytes( φ ↦ 40-1C-00-00-00-00-00-00:Δ )"
                       , "        𝑛·2·12 ≔ 40-1C-00-00-00-00-00-00:Δ:φ"
                       , "        morphed 𝑛·2·13 ≔ 𝑛·2·12"
                       , "      boxed 𝑛·2·14 ≔ 𝑛·2·13.φ"
                       , "      normalized 𝑛·2·15 ≔ 40-1C-00-00-00-00-00-00:Δ  # 𝑛·2·14"
                       , "      𝛿·2·2 ≔ 40-1C-00-00-00-00-00-00  # 7.0"
                       , "    𝛿2·2 ≔ 𝛿·2·2  # 𝔻(ξ.x)"
                       , "    𝑛·2·16 ≔ Φ.number( φ ↦ 𝜎2:λ )  # 𝑛 of L_number_times"
                       , "    𝕄(𝑛·2·16):"
                       , "      𝑛·2·17 ≔ Φ.number( φ ↦ 𝜎2:λ )"
                       , "      𝑛·2·18 ≔ ⟦ plus(x) ↦ L_number_plus:λ, times(x) ↦ L_number_times:λ, φ ↦ 𝜎2:λ ⟧"
                       , "      morphed 𝑛·2·19 ≔ 𝑛·2·18"
                       , "    𝑛·2·20 ≔ 𝑛·2·19  # 𝕄(𝑛·2·16)"
                       , "    evaluated 𝑛·2·21 ≔ 𝑛·2·20  # 𝑛·0·11"
                       , "  boxed 𝑛·0·13 ≔ 𝑛·2·21.φ"
                       , "  normalized 𝑛·0·14 ≔ 𝜎2:λ  # 𝑛·0·13"
                       , "  𝛿·0·1 ≔ 𝔻(𝜎2:λ)"
                       ]

      it "nests the firing an operand of another firing brought down" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withStdin nested $
            testCLISucceeded ["dataize", symbolic, "--minutes=" ++ path, "--quiet", "--sweet", "--hide-rho"] []
          records <- readProtocol path
          lines records
            `shouldBe` [ "𝔻(Φ):"
                       , "  boxed 𝑛·0·1 ≔ Φ.φ"
                       , "  normalized 𝑛·0·2 ≔ 5.0.plus( x ↦ 6.0.plus( x ↦ 7.0 ) )  # Φ.φ"
                       , "  𝕄(𝑛·0·1):"
                       , "    normalized 𝑛·0·3 ≔ ⟦ φ ↦ ∅, plus(x) ↦ L_number_plus:λ ⟧  # Φ.number"
                       , "    𝑛·0·4 ≔ 5.0"
                       , "    𝑛·0·5 ≔ ⟦ plus(x) ↦ L_number_plus:λ, φ ↦ Φ.bytes( φ ↦ 40-14-00-00-00-00-00-00:Δ ) ⟧"
                       , "    normalized 𝑛·0·6 ≔ ⟦ x ↦ ∅, λ ⤍ L_number_plus ⟧  # 𝑛·0·5.plus"
                       , "    shared 𝑛·1 ≔ 6.0.plus( x ↦ 7.0 )"
                       , "    𝑛·0·7 ≔ 𝑛·0·4.plus( x ↦ 𝑛·1 )"
                       , "    𝑛·0·8 ≔ ⟦ λ ⤍ L_number_plus, x ↦ 𝑛·1 ⟧"
                       , "    morphed 𝑛·0·9 ≔ 𝑛·0·8"
                       , "  𝔼(L_number_plus):  # 𝔻(𝑛·0·1)"
                       , "    𝔻(ξ.ρ):"
                       , "      𝕄(ξ.ρ):"
                       , "        𝑛·1·1 ≔ 5.0"
                       , "        𝑛·1·2 ≔ ⟦ plus(x) ↦ L_number_plus:λ, φ ↦ Φ.bytes( φ ↦ 40-14-00-00-00-00-00-00:Δ ) ⟧"
                       , "        morphed 𝑛·1·3 ≔ 𝑛·1·2"
                       , "      boxed 𝑛·1·4 ≔ 𝑛·1·3.φ"
                       , "      normalized 𝑛·1·5 ≔ Φ.bytes( φ ↦ 40-14-00-00-00-00-00-00:Δ )  # 𝑛·1·4"
                       , "      𝕄(𝑛·1·4):"
                       , "        normalized 𝑛·1·6 ≔ ∅:φ  # Φ.bytes"
                       , "        𝑛·1·7 ≔ Φ.bytes( φ ↦ 40-14-00-00-00-00-00-00:Δ )"
                       , "        𝑛·1·8 ≔ 40-14-00-00-00-00-00-00:Δ:φ"
                       , "        morphed 𝑛·1·9 ≔ 𝑛·1·8"
                       , "      boxed 𝑛·1·10 ≔ 𝑛·1·9.φ"
                       , "      normalized 𝑛·1·11 ≔ 40-14-00-00-00-00-00-00:Δ  # 𝑛·1·10"
                       , "      𝛿·1·1 ≔ 40-14-00-00-00-00-00-00  # 5.0"
                       , "    𝛿1·1 ≔ 𝛿·1·1  # 𝔻(ξ.ρ)"
                       , "    𝔻(ξ.x):"
                       , "      𝕄(ξ.x):"
                       , "        𝑛·1·12 ≔ 6.0"
                       , "        𝑛·1·13 ≔ ⟦ plus(x) ↦ L_number_plus:λ, φ ↦ Φ.bytes( φ ↦ 40-18-00-00-00-00-00-00:Δ ) ⟧"
                       , "        normalized 𝑛·1·14 ≔ ⟦ x ↦ ∅, λ ⤍ L_number_plus ⟧  # 𝑛·1·13.plus"
                       , "        𝑛·1·15 ≔ 𝑛·1·12.plus( x ↦ 7.0 )"
                       , "        𝑛·1·16 ≔ ⟦ λ ⤍ L_number_plus, x ↦ 7.0 ⟧"
                       , "        morphed 𝑛·1·17 ≔ 𝑛·1·16"
                       , "      𝔼(L_number_plus):"
                       , "        𝔻(ξ.ρ):"
                       , "          𝕄(ξ.ρ):"
                       , "            𝑛·2·1 ≔ 6.0"
                       , "            𝑛·2·2 ≔ ⟦ plus(x) ↦ L_number_plus:λ, φ ↦ Φ.bytes( φ ↦ 40-18-00-00-00-00-00-00:Δ ) ⟧"
                       , "            morphed 𝑛·2·3 ≔ 𝑛·2·2"
                       , "          boxed 𝑛·2·4 ≔ 𝑛·2·3.φ"
                       , "          normalized 𝑛·2·5 ≔ Φ.bytes( φ ↦ 40-18-00-00-00-00-00-00:Δ )  # 𝑛·2·4"
                       , "          𝕄(𝑛·2·4):"
                       , "            𝑛·2·6 ≔ Φ.bytes( φ ↦ 40-18-00-00-00-00-00-00:Δ )"
                       , "            𝑛·2·7 ≔ 40-18-00-00-00-00-00-00:Δ:φ"
                       , "            morphed 𝑛·2·8 ≔ 𝑛·2·7"
                       , "          boxed 𝑛·2·9 ≔ 𝑛·2·8.φ"
                       , "          normalized 𝑛·2·10 ≔ 40-18-00-00-00-00-00-00:Δ  # 𝑛·2·9"
                       , "          𝛿·2·1 ≔ 40-18-00-00-00-00-00-00  # 6.0"
                       , "        𝛿1·2 ≔ 𝛿·2·1  # 𝔻(ξ.ρ)"
                       , "        𝔻(ξ.x):"
                       , "          𝕄(ξ.x):"
                       , "            𝑛·2·11 ≔ 7.0"
                       , "            𝑛·2·12 ≔ ⟦ plus(x) ↦ L_number_plus:λ, φ ↦ Φ.bytes( φ ↦ 40-1C-00-00-00-00-00-00:Δ ) ⟧"
                       , "            morphed 𝑛·2·13 ≔ 𝑛·2·12"
                       , "          boxed 𝑛·2·14 ≔ 𝑛·2·13.φ"
                       , "          normalized 𝑛·2·15 ≔ Φ.bytes( φ ↦ 40-1C-00-00-00-00-00-00:Δ )  # 𝑛·2·14"
                       , "          𝕄(𝑛·2·14):"
                       , "            𝑛·2·16 ≔ Φ.bytes( φ ↦ 40-1C-00-00-00-00-00-00:Δ )"
                       , "            𝑛·2·17 ≔ 40-1C-00-00-00-00-00-00:Δ:φ"
                       , "            morphed 𝑛·2·18 ≔ 𝑛·2·17"
                       , "          boxed 𝑛·2·19 ≔ 𝑛·2·18.φ"
                       , "          normalized 𝑛·2·20 ≔ 40-1C-00-00-00-00-00-00:Δ  # 𝑛·2·19"
                       , "          𝛿·2·2 ≔ 40-1C-00-00-00-00-00-00  # 7.0"
                       , "        𝛿2·2 ≔ 𝛿·2·2  # 𝔻(ξ.x)"
                       , "        𝑛·2·21 ≔ Φ.number( φ ↦ 𝜎1:λ )  # 𝑛 of L_number_plus"
                       , "        𝕄(𝑛·2·21):"
                       , "          𝑛·2·22 ≔ Φ.number( φ ↦ 𝜎1:λ )"
                       , "          𝑛·2·23 ≔ ⟦ plus(x) ↦ L_number_plus:λ, φ ↦ 𝜎1:λ ⟧"
                       , "          morphed 𝑛·2·24 ≔ 𝑛·2·23"
                       , "        𝑛·2·25 ≔ 𝑛·2·24  # 𝕄(𝑛·2·21)"
                       , "        evaluated 𝑛·2·26 ≔ 𝑛·2·25  # 𝑛·1·16"
                       , "      boxed 𝑛·1·18 ≔ 𝑛·2·26.φ"
                       , "      normalized 𝑛·1·19 ≔ 𝜎1:λ  # 𝑛·1·18"
                       , "      𝛿·1·2 ≔ 𝔻(𝜎1:λ)"
                       , "    𝛿2·1 ≔ 𝛿·1·2  # 𝔻(ξ.x)"
                       , "    𝑛·1·20 ≔ Φ.number( φ ↦ 𝜎2:λ )  # 𝑛 of L_number_plus"
                       , "    𝕄(𝑛·1·20):"
                       , "      𝑛·1·21 ≔ Φ.number( φ ↦ 𝜎2:λ )"
                       , "      𝑛·1·22 ≔ ⟦ plus(x) ↦ L_number_plus:λ, φ ↦ 𝜎2:λ ⟧"
                       , "      morphed 𝑛·1·23 ≔ 𝑛·1·22"
                       , "    𝑛·1·24 ≔ 𝑛·1·23  # 𝕄(𝑛·1·20)"
                       , "    evaluated 𝑛·1·25 ≔ 𝑛·1·24  # 𝑛·0·8"
                       , "  boxed 𝑛·0·10 ≔ 𝑛·1·25.φ"
                       , "  normalized 𝑛·0·11 ≔ 𝜎2:λ  # 𝑛·0·10"
                       , "  𝛿·0·1 ≔ 𝔻(𝜎2:λ)"
                       ]

      it "writes a stuck firing to the XML protocol" $
        withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
          hClose stream
          withLambdasOf (T.pack "- λ: L_outer\n  dataize:\n    𝛿1: ξ.arg\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n") $ \outer ->
            withStdin "⟦ x ↦ ⟦ arg ↦ ⟦ λ ⤍ L_absent ⟧, λ ⤍ L_outer ⟧.φ ⟧" $
              testCLISucceeded
                [ "morph"
                , "--symbolic=" ++ outer
                , "--locator=Q.x"
                , "--partial"
                , "--protocol=" ++ path
                , "--quiet"
                , "--sweet"
                , "--hide-rho"
                ]
                []
          records <- readProtocol path
          lines records `shouldContain` ["    <stuck λ=\"L_absent\"/>"]

      it "writes a starved step budget to the XML protocol" $
        withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
          hClose stream
          withLambdasOf (T.pack "- λ: L_outer\n  dataize:\n    𝛿1: ξ.arg\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n") $ \outer ->
            withStdin "⟦ x ↦ ⟦ arg ↦ ⟦ φ ↦ ⟦ φ ↦ ⟦ Δ ⤍ 07- ⟧ ⟧ ⟧, λ ⤍ L_outer ⟧ ⟧" $
              testCLISucceeded
                [ "dataize"
                , "--symbolic=" ++ outer
                , "--locator=Q.x"
                , "--partial"
                , "--max-steps=3"
                , "--protocol=" ++ path
                , "--quiet"
                , "--sweet"
                , "--hide-rho"
                , "--flat"
                ]
                []
          records <- readProtocol path
          lines records `shouldContain` ["      <starved limit=\"3\" by=\"dataize\" at=\"𝑛·1·3\"/>"]

      forM_
        [ ("XMLXXXXXX.xml", "<exceeded limit=\"7\" by=\"dataize\" at=")
        , ("textXXXXXX.txt", "exceeded 7  # 𝔻(")
        ]
        $ \(template, record) ->
          it ("writes the reached --max-cycles to the protocol " ++ template) $
            withTempFile template $ \(path, stream) -> do
              hClose stream
              withStdin
                "⟦ m(p) ↦ ⟦ φ ↦ ξ.a( tup ↦ ξ.p ).φ, a(ρ, tup) ↦ ⟦ φ ↦ ρ.a( tup ↦ ξ.tup.tail ).φ ⟧ ⟧, x ↦ Φ.m( p ↦ 𝜎1:λ ) ⟧"
                $ testCLISucceeded
                  [ "dataize"
                  , "--acyclic"
                  , "--max-loops=2"
                  , "--max-cycles=7"
                  , "--partial"
                  , "--locator=Q.x"
                  , recording path
                  , "--quiet"
                  , "--sweet"
                  , "--hide-rho"
                  ]
                  []
              records <- readProtocol path
              any (isPrefixOf record . dropWhile (== ' ')) (lines records) `shouldBe` True

      forM_
        [("XMLXXXXXX.xml", "<oversized limit=\"60\" by=\"morph\" at="), ("textXXXXXX.txt", "oversized 60")]
        $ \(template, record) ->
          it ("writes the reached --max-nodes to the protocol " ++ template) $
            withTempFile template $ \(path, stream) -> do
              hClose stream
              withStdin
                "⟦ m(p) ↦ ⟦ φ ↦ ξ.a( tup ↦ ξ.p ).φ, a(ρ, tup) ↦ ⟦ φ ↦ ρ.a( tup ↦ ξ.tup.tail ).φ ⟧ ⟧, x ↦ Φ.m( p ↦ 𝜎1:λ ) ⟧"
                $ testCLISucceeded
                  [ "dataize"
                  , "--acyclic"
                  , "--max-loops=2"
                  , "--max-nodes=60"
                  , "--partial"
                  , "--locator=Q.x"
                  , recording path
                  , "--quiet"
                  , "--sweet"
                  , "--hide-rho"
                  ]
                  []
              records <- readProtocol path
              any (isPrefixOf record . dropWhile (== ' ')) (lines records) `shouldBe` True

      forM_
        [("XMLXXXXXX.xml", "<blown limit=\"1K\" by="), ("textXXXXXX.txt", "blown 1K")]
        $ \(template, record) ->
          it ("writes the reached --max-memory to the protocol " ++ template) $
            withTempFile template $ \(path, stream) -> do
              hClose stream
              withStdin
                "⟦ m(p) ↦ ⟦ φ ↦ ξ.a( tup ↦ ξ.p ).φ, a(ρ, tup) ↦ ⟦ φ ↦ ρ.a( tup ↦ ξ.tup.tail ).φ ⟧ ⟧, x ↦ Φ.m( p ↦ 𝜎1:λ ) ⟧"
                $ testCLISucceeded
                  [ "dataize"
                  , "--acyclic"
                  , "--max-loops=2"
                  , "--max-memory=1K"
                  , "--partial"
                  , "--locator=Q.x"
                  , recording path
                  , "--quiet"
                  , "--sweet"
                  , "--hide-rho"
                  ]
                  []
              records <- readProtocol path
              any (isPrefixOf record . dropWhile (== ' ')) (lines records) `shouldBe` True

      forM_
        [("XMLXXXXXX.xml", "<spent limit=\"5\" by="), ("textXXXXXX.txt", "  spent 5")]
        ( \(template, record) ->
            it ("writes a spent firing budget to the protocol as " ++ record) $
              withTempFile template $ \(path, stream) -> do
                hClose stream
                loopingLambdas $ \endless ->
                  withStdin "⟦ @ ↦ ⟦ λ ⤍ L_loop ⟧ ⟧" $
                    testCLIFailed
                      ["dataize", "--symbolic=" ++ endless, "--max-steps=400", "--max-firings=5", recording path]
                      ["--max-firings=5"]
                records <- readProtocol path
                any (record `isInfixOf`) (lines records) `shouldBe` True
        )

      it "keeps the lines of a run that fails" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withStdin
            "[[ bytes ↦ ⟦ φ ↦ ∅ ⟧, number(φ) -> [[ plus(^, x) -> [[ L> L_number_plus ]], nope -> [[ ^ -> ?, L> L_number_nope ]] ]], @ -> 5.plus(x -> 6).nope ]]"
            $ testCLIFailed
              ["dataize", symbolic, "--minutes=" ++ path, "--quiet", "--sweet", "--hide-rho"]
              ["No entry of --symbolic answers the λ function 'L_number_nope'"]
          records <- readProtocol path
          lines records
            `shouldBe` [ "𝔻(Φ):"
                       , "  boxed 𝑛·0·1 ≔ Φ.φ"
                       , "  normalized 𝑛·0·2 ≔ 5.0.plus( x ↦ 6.0 ).nope  # Φ.φ"
                       , "  𝕄(𝑛·0·1):"
                       , "    normalized 𝑛·0·3 ≔ ⟦ φ ↦ ∅, plus(x) ↦ L_number_plus:λ, nope ↦ L_number_nope:λ ⟧  # Φ.number"
                       , "    𝑛·0·4 ≔ 5.0"
                       , "    𝑛·0·5 ≔ ⟦ plus(x) ↦ L_number_plus:λ, nope ↦ L_number_nope:λ, φ ↦ Φ.bytes( φ ↦ 40-14-00-00-00-00-00-00:Δ ) ⟧"
                       , "    normalized 𝑛·0·6 ≔ ⟦ x ↦ ∅, λ ⤍ L_number_plus ⟧  # 𝑛·0·5.plus"
                       , "    𝑛·0·7 ≔ 𝑛·0·4.plus( x ↦ 6.0 )"
                       , "    𝑛·0·8 ≔ ⟦ λ ⤍ L_number_plus, x ↦ 6.0 ⟧"
                       , "    𝔼(L_number_plus):"
                       , "      𝔻(ξ.ρ):"
                       , "        𝕄(ξ.ρ):"
                       , "          𝑛·1·1 ≔ 5.0"
                       , "          𝑛·1·2 ≔ ⟦ plus(x) ↦ L_number_plus:λ, nope ↦ L_number_nope:λ, φ ↦ Φ.bytes( φ ↦ 40-14-00-00-00-00-00-00:Δ ) ⟧"
                       , "          morphed 𝑛·1·3 ≔ 𝑛·1·2"
                       , "        boxed 𝑛·1·4 ≔ 𝑛·1·3.φ"
                       , "        normalized 𝑛·1·5 ≔ Φ.bytes( φ ↦ 40-14-00-00-00-00-00-00:Δ )  # 𝑛·1·4"
                       , "        𝕄(𝑛·1·4):"
                       , "          normalized 𝑛·1·6 ≔ ∅:φ  # Φ.bytes"
                       , "          𝑛·1·7 ≔ Φ.bytes( φ ↦ 40-14-00-00-00-00-00-00:Δ )"
                       , "          𝑛·1·8 ≔ 40-14-00-00-00-00-00-00:Δ:φ"
                       , "          morphed 𝑛·1·9 ≔ 𝑛·1·8"
                       , "        boxed 𝑛·1·10 ≔ 𝑛·1·9.φ"
                       , "        normalized 𝑛·1·11 ≔ 40-14-00-00-00-00-00-00:Δ  # 𝑛·1·10"
                       , "        𝛿·1·1 ≔ 40-14-00-00-00-00-00-00  # 5.0"
                       , "      𝛿1·1 ≔ 𝛿·1·1  # 𝔻(ξ.ρ)"
                       , "      𝔻(ξ.x):"
                       , "        𝕄(ξ.x):"
                       , "          𝑛·1·12 ≔ 6.0"
                       , "          𝑛·1·13 ≔ ⟦ plus(x) ↦ L_number_plus:λ, nope ↦ L_number_nope:λ, φ ↦ Φ.bytes( φ ↦ 40-18-00-00-00-00-00-00:Δ ) ⟧"
                       , "          morphed 𝑛·1·14 ≔ 𝑛·1·13"
                       , "        boxed 𝑛·1·15 ≔ 𝑛·1·14.φ"
                       , "        normalized 𝑛·1·16 ≔ Φ.bytes( φ ↦ 40-18-00-00-00-00-00-00:Δ )  # 𝑛·1·15"
                       , "        𝕄(𝑛·1·15):"
                       , "          𝑛·1·17 ≔ Φ.bytes( φ ↦ 40-18-00-00-00-00-00-00:Δ )"
                       , "          𝑛·1·18 ≔ 40-18-00-00-00-00-00-00:Δ:φ"
                       , "          morphed 𝑛·1·19 ≔ 𝑛·1·18"
                       , "        boxed 𝑛·1·20 ≔ 𝑛·1·19.φ"
                       , "        normalized 𝑛·1·21 ≔ 40-18-00-00-00-00-00-00:Δ  # 𝑛·1·20"
                       , "        𝛿·1·2 ≔ 40-18-00-00-00-00-00-00  # 6.0"
                       , "      𝛿2·1 ≔ 𝛿·1·2  # 𝔻(ξ.x)"
                       , "      𝑛·1·22 ≔ Φ.number( φ ↦ 𝜎1:λ )  # 𝑛 of L_number_plus"
                       , "      𝕄(𝑛·1·22):"
                       , "        𝑛·1·23 ≔ Φ.number( φ ↦ 𝜎1:λ )"
                       , "        𝑛·1·24 ≔ ⟦ plus(x) ↦ L_number_plus:λ, nope ↦ L_number_nope:λ, φ ↦ 𝜎1:λ ⟧"
                       , "        morphed 𝑛·1·25 ≔ 𝑛·1·24"
                       , "      𝑛·1·26 ≔ 𝑛·1·25  # 𝕄(𝑛·1·22)"
                       , "      evaluated 𝑛·1·27 ≔ 𝑛·1·26  # 𝑛·0·8"
                       , "    normalized 𝑛·0·9 ≔ L_number_nope:λ  # 𝑛·1·27.nope"
                       , "    morphed 𝑛·0·10 ≔ L_number_nope:λ"
                       , "  unanswered L_number_nope  # 𝔻(L_number_nope:λ)"
                       ]

      it "truncates the lines left over from the previous run" $
        withTempFileContent "protocolXXXXXX.txt" "𝔼(L_number_gt)\n" $ \path -> do
          withStdin "[[ D> 01- ]]" $
            testCLISucceeded ["dataize", "--minutes=" ++ path, "--quiet"] []
          records <- readProtocol path
          records `shouldBe` "𝔻(Φ):\n  𝛿·0·1 ≔ 01-\n"

      it "writes the lines in 𝜑 even with --output=xmir" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withStdin sum' $
            testCLISucceeded
              ["dataize", symbolic, "--minutes=" ++ path, "--output=xmir", "--quiet", "--sweet", "--hide-rho"]
              []
          records <- readProtocol path
          records
            `shouldEndWith` "    𝕄(𝑛·1·22):\n      𝑛·1·23 ≔ Φ.number( φ ↦ 𝜎1:λ )\n      𝑛·1·24 ≔ ⟦ plus(x) ↦ L_number_plus:λ, φ ↦ 𝜎1:λ ⟧\n      morphed 𝑛·1·25 ≔ 𝑛·1·24\n    𝑛·1·26 ≔ 𝑛·1·25  # 𝕄(𝑛·1·22)\n    evaluated 𝑛·1·27 ≔ 𝑛·1·26  # 𝑛·0·8\n  boxed 𝑛·0·10 ≔ 𝑛·1·27.φ\n  normalized 𝑛·0·11 ≔ 𝜎1:λ  # 𝑛·0·10\n  𝛿·0·1 ≔ 𝔻(𝜎1:λ)\n"

      it "numbers every step in the text as the XML of the same run numbers it" $
        withTempFile "protocolXXXXXX.txt" $ \(text, one) ->
          withTempFile "protocolXXXXXX.xml" $ \(xml, two) -> do
            hClose one
            hClose two
            withStdin nested $
              testCLISucceeded ["dataize", symbolic, "--minutes=" ++ text, "--quiet", "--sweet", "--hide-rho"] []
            withStdin nested $
              testCLISucceeded ["dataize", symbolic, "--protocol=" ++ xml, "--quiet", "--sweet", "--hide-rho"] []
            lined <- readProtocol text
            marked <- readProtocol xml
            [ meta
              | meta : "≔" : _ <-
                  map
                    (dropWhile (`elem` ["boxed", "morphed", "normalized", "fabricated", "evaluated", "shared"]) . words)
                    (lines lined)
              , "𝑛·" `isPrefixOf` meta
              ]
              `shouldBe` [takeWhile (/= '"') (drop 6 token) | token <- words marked, "meta=\"𝑛·" `isPrefixOf` token]

      describe "as XML" $ do
        it "writes the document when the file is named .xml" $
          withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
            hClose stream
            withStdin sum' $
              testCLISucceeded ["dataize", symbolic, "--protocol=" ++ path, "--quiet", "--sweet", "--hide-rho"] []
            records <- readProtocol path
            lines records
              `shouldBe` [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                         , "<dataize at=\"Φ\">"
                         , "  <boxed meta=\"𝑛·0·1\">Φ.φ</boxed>"
                         , "  <applied meta=\"𝑒·0·1\" of=\"Φ.bytes\"><datum attr=\"φ\">40-14-00-00-00-00-00-00</datum></applied>"
                         , "  <applied meta=\"𝑒·0·2\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·1</meta></applied>"
                         , "  <applied meta=\"𝑒·0·3\" of=\"Φ.bytes\"><datum attr=\"φ\">40-18-00-00-00-00-00-00</datum></applied>"
                         , "  <applied meta=\"𝑒·0·4\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·3</meta></applied>"
                         , "  <applied meta=\"𝑒·0·5\" of=\"𝑒·0·2.plus\"><meta attr=\"x\">𝑒·0·4</meta><ref attr=\"ρ\">Φ</ref></applied>"
                         , "  <normalized meta=\"𝑛·0·2\" of=\"Φ.φ\">𝑒·0·5</normalized>"
                         , "  <morph at=\"𝑛·0·1\">"
                         , "    <normalized meta=\"𝑛·0·3\" of=\"Φ.number\">Φ.number</normalized>"
                         , "    <applied meta=\"𝑛·0·4\" by=\"morph\" at=\"𝑛·0·1\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·1</meta></applied>"
                         , "    <formed meta=\"𝑛·0·5\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·1</meta></formed>"
                         , "    <normalized meta=\"𝑛·0·6\" of=\"𝑛·0·5.plus\">𝑛·0·4.plus</normalized>"
                         , "    <applied meta=\"𝑛·0·7\" by=\"morph\" at=\"𝑛·0·1\" of=\"𝑛·0·4.plus\"><meta attr=\"x\">𝑒·0·4</meta></applied>"
                         , "    <formed meta=\"𝑛·0·8\" of=\"𝑛·0·4.plus\"><meta attr=\"x\">𝑒·0·4</meta></formed>"
                         , "    <morphed meta=\"𝑛·0·9\">𝑛·0·8</morphed>"
                         , "  </morph>"
                         , "  <evaluate λ=\"L_number_plus\" by=\"dataize\" at=\"𝑛·0·1\">"
                         , "    <dataize at=\"ξ.ρ\">"
                         , "      <morph at=\"ξ.ρ\">"
                         , "        <applied meta=\"𝑛·1·1\" by=\"morph\" at=\"ξ.ρ\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·1</meta></applied>"
                         , "        <formed meta=\"𝑛·1·2\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·1</meta></formed>"
                         , "        <morphed meta=\"𝑛·1·3\">𝑛·1·2</morphed>"
                         , "      </morph>"
                         , "      <boxed meta=\"𝑛·1·4\">𝑛·1·3.φ</boxed>"
                         , "      <applied meta=\"𝑒·1·1\" of=\"𝑒·0·1\"><meta attr=\"ρ\">𝑛·1·1</meta></applied>"
                         , "      <normalized meta=\"𝑛·1·5\" of=\"𝑛·1·4\">𝑒·1·1</normalized>"
                         , "      <morph at=\"𝑛·1·4\">"
                         , "        <normalized meta=\"𝑛·1·6\" of=\"Φ.bytes\">Φ.bytes</normalized>"
                         , "        <applied meta=\"𝑛·1·7\" by=\"morph\" at=\"𝑛·1·4\" of=\"Φ.bytes\"><datum attr=\"φ\">40-14-00-00-00-00-00-00</datum></applied>"
                         , "        <formed meta=\"𝑛·1·8\"><datum attr=\"φ\">40-14-00-00-00-00-00-00</datum></formed>"
                         , "        <morphed meta=\"𝑛·1·9\">𝑛·1·8</morphed>"
                         , "      </morph>"
                         , "      <boxed meta=\"𝑛·1·10\">𝑛·1·9.φ</boxed>"
                         , "      <normalized meta=\"𝑛·1·11\" of=\"𝑛·1·10\">40-14-00-00-00-00-00-00</normalized>"
                         , "      <dataized meta=\"𝛿·1·1\" number=\"5.0\">40-14-00-00-00-00-00-00</dataized>"
                         , "    </dataize>"
                         , "    <bound meta=\"𝛿1·1\">𝛿·1·1</bound>"
                         , "    <dataize at=\"ξ.x\">"
                         , "      <morph at=\"ξ.x\">"
                         , "        <applied meta=\"𝑛·1·12\" by=\"morph\" at=\"ξ.x\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·3</meta></applied>"
                         , "        <formed meta=\"𝑛·1·13\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·3</meta></formed>"
                         , "        <morphed meta=\"𝑛·1·14\">𝑛·1·13</morphed>"
                         , "      </morph>"
                         , "      <boxed meta=\"𝑛·1·15\">𝑛·1·14.φ</boxed>"
                         , "      <applied meta=\"𝑒·1·2\" of=\"𝑒·0·3\"><meta attr=\"ρ\">𝑛·1·12</meta></applied>"
                         , "      <normalized meta=\"𝑛·1·16\" of=\"𝑛·1·15\">𝑒·1·2</normalized>"
                         , "      <morph at=\"𝑛·1·15\">"
                         , "        <applied meta=\"𝑛·1·17\" by=\"morph\" at=\"𝑛·1·15\" of=\"Φ.bytes\"><datum attr=\"φ\">40-18-00-00-00-00-00-00</datum></applied>"
                         , "        <formed meta=\"𝑛·1·18\"><datum attr=\"φ\">40-18-00-00-00-00-00-00</datum></formed>"
                         , "        <morphed meta=\"𝑛·1·19\">𝑛·1·18</morphed>"
                         , "      </morph>"
                         , "      <boxed meta=\"𝑛·1·20\">𝑛·1·19.φ</boxed>"
                         , "      <normalized meta=\"𝑛·1·21\" of=\"𝑛·1·20\">40-18-00-00-00-00-00-00</normalized>"
                         , "      <dataized meta=\"𝛿·1·2\" number=\"6.0\">40-18-00-00-00-00-00-00</dataized>"
                         , "    </dataize>"
                         , "    <bound meta=\"𝛿2·1\">𝛿·1·2</bound>"
                         , "    <minted symbol=\"𝜎1\">40-14-00-00-00-00-00-00 40-18-00-00-00-00-00-00</minted>"
                         , "    <applied meta=\"𝑒·1·3\" of=\"Φ.number\"><symbol attr=\"φ\">𝜎1</symbol></applied>"
                         , "    <built meta=\"𝑛·1·22\">𝑒·1·3</built>"
                         , "    <morph at=\"𝑛·1·22\">"
                         , "      <applied meta=\"𝑛·1·23\" by=\"morph\" at=\"𝑛·1·22\" of=\"Φ.number\"><symbol attr=\"φ\">𝜎1</symbol></applied>"
                         , "      <formed meta=\"𝑛·1·24\" of=\"Φ.number\"><symbol attr=\"φ\">𝜎1</symbol></formed>"
                         , "      <morphed meta=\"𝑛·1·25\">𝑛·1·24</morphed>"
                         , "    </morph>"
                         , "    <answered meta=\"𝑛·1·26\">𝑛·1·25</answered>"
                         , "    <evaluated meta=\"𝑛·1·27\" of=\"𝑛·0·8\">𝑛·1·26</evaluated>"
                         , "  </evaluate>"
                         , "  <boxed meta=\"𝑛·0·10\">𝑛·1·27.φ</boxed>"
                         , "  <normalized meta=\"𝑛·0·11\" of=\"𝑛·0·10\">𝜎1</normalized>"
                         , "  <manufactured meta=\"𝛿·0·1\">𝜎1</manufactured>"
                         , "</dataize>"
                         ]

        it "nests the judgment right inside the '<protocol>' root" $
          withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
            hClose stream
            withStdin "[[ D> 01- ]]" $
              testCLISucceeded ["dataize", "--protocol=" ++ path, "--quiet"] []
            records <- readUtf8 path
            take 2 (dropWhile (not . isPrefixOf "  <dataize ") (lines records))
              `shouldBe` [ "  <dataize at=\"Φ\">"
                         , "    <dataized meta=\"𝛿·0·1\">01-</dataized>"
                         ]

        it "opens the '<protocol>' root right under the declaration" $
          withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
            hClose stream
            withStdin "[[ D> 01- ]]" $
              testCLISucceeded ["dataize", "--protocol=" ++ path, "--quiet"] []
            records <- readUtf8 path
            take 2 (lines records) `shouldBe` ["<?xml version=\"1.0\" encoding=\"UTF-8\"?>", "<protocol>"]

        it "closes the '<protocol>' root with its msec" $
          withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
            hClose stream
            withStdin "[[ D> 01- ]]" $
              testCLISucceeded ["dataize", "--protocol=" ++ path, "--quiet"] []
            records <- readUtf8 path
            filter (isPrefixOf "  <msec>") (lines records) `shouldSatisfy` ((== 1) . length)

        it "closes the '<protocol>' root with its firings" $
          withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
            hClose stream
            withStdin "[[ D> 01- ]]" $
              testCLISucceeded ["dataize", "--protocol=" ++ path, "--quiet"] []
            records <- readUtf8 path
            lines records `shouldContain` ["  <firings>0</firings>"]

        it "closes the '<protocol>' root with its fps, its statistics, then '</protocol>' itself" $
          withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
            hClose stream
            withStdin "[[ D> 01- ]]" $
              testCLISucceeded ["dataize", "--protocol=" ++ path, "--quiet"] []
            records <- readUtf8 path
            dropWhile (/= "  <fps>0</fps>") (lines records)
              `shouldBe` [ "  <fps>0</fps>"
                         , "  <statistics>"
                         , "    <formations>0</formations>"
                         , "    <applications>0</applications>"
                         , "    <dispatches>0</dispatches>"
                         , "    <loops>0</loops>"
                         , "  </statistics>"
                         , "</protocol>"
                         ]

        it "counts every λ function as many times as its element stands in the same file" $
          withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
            hClose stream
            withStdin mixed $
              testCLISucceeded ["dataize", symbolic, "--protocol=" ++ path, "--quiet"] []
            records <- lines <$> readUtf8 path
            let named tag =
                  [ takeWhile (/= '"') rest
                  | line <- records
                  , Just rest <- [stripPrefix ("<" ++ tag ++ " λ=\"") (dropWhile (== ' ') line)]
                  ]
                fired = named "evaluate"
            filter (isPrefixOf "    <lambda ") records
              `shouldMatchList` [ printf "    <lambda λ=\"%s\" firings=\"%d\"/>" name (length (filter (== name) fired))
                                | name <- nub fired
                                ]

        it "counts firings of λ functions that sum up to the firings of the run" $
          withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
            hClose stream
            withStdin mixed $
              testCLISucceeded ["dataize", symbolic, "--protocol=" ++ path, "--quiet"] []
            records <- lines <$> readUtf8 path
            let counts =
                  map
                    (read . takeWhile isDigit . drop 1 . dropWhile (/= '"') . last . words)
                    (filter (isPrefixOf "    <lambda ") records) ::
                    [Int]
            records `shouldContain` [printf "  <firings>%d</firings>" (sum counts)]

        it "counts as many applications as it made while reducing" $
          withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
            hClose stream
            withStdin mixed $
              testCLISucceeded ["dataize", symbolic, "--protocol=" ++ path, "--quiet"] []
            records <- lines <$> readUtf8 path
            let made = length (filter (\line -> "<applied " `isInfixOf` line && " by=\"" `isInfixOf` line) records)
            records `shouldContain` [printf "    <applications>%d</applications>" made]

        it "nests what a φ body dataizes inside the element of the box rule that entered it" $
          withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
            hClose stream
            withStdin sum' $
              testCLISucceeded ["dataize", symbolic, "--protocol=" ++ path, "--quiet", "--sweet", "--hide-rho"] []
            records <- readProtocol path
            filter
              ( \line ->
                  not
                    (any (`isInfixOf` line) ["<applied ", "<formed ", "<morph ", "<morphed ", "<normalized ", "</morph>"])
              )
              (lines records)
              `shouldContain` [ "    <dataize at=\"ξ.ρ\">"
                              , "      <boxed meta=\"𝑛·1·4\">𝑛·1·3.φ</boxed>"
                              , "      <boxed meta=\"𝑛·1·10\">𝑛·1·9.φ</boxed>"
                              , "      <dataized meta=\"𝛿·1·1\" number=\"5.0\">40-14-00-00-00-00-00-00</dataized>"
                              , "    </dataize>"
                              ]

        it "closes the document even when nothing fires" $
          withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
            hClose stream
            withStdin "[[ D> 01- ]]" $
              testCLISucceeded ["dataize", "--protocol=" ++ path, "--quiet"] []
            records <- readProtocol path
            lines records
              `shouldBe` [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                         , "<dataize at=\"Φ\">"
                         , "  <dataized meta=\"𝛿·0·1\">01-</dataized>"
                         , "</dataize>"
                         ]

        it "tells a manufactured datum from data by the name of the element" $
          withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
            hClose stream
            withStdin chained $
              testCLISucceeded ["dataize", symbolic, "--protocol=" ++ path, "--quiet", "--sweet", "--hide-rho"] []
            records <- readProtocol path
            lines records
              `shouldBe` [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                         , "<dataize at=\"Φ\">"
                         , "  <boxed meta=\"𝑛·0·1\">Φ.φ</boxed>"
                         , "  <applied meta=\"𝑒·0·1\" of=\"Φ.bytes\"><datum attr=\"φ\">40-14-00-00-00-00-00-00</datum></applied>"
                         , "  <applied meta=\"𝑒·0·2\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·1</meta></applied>"
                         , "  <applied meta=\"𝑒·0·3\" of=\"Φ.bytes\"><datum attr=\"φ\">40-18-00-00-00-00-00-00</datum></applied>"
                         , "  <applied meta=\"𝑒·0·4\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·3</meta></applied>"
                         , "  <applied meta=\"𝑒·0·5\" of=\"𝑒·0·2.plus\"><meta attr=\"x\">𝑒·0·4</meta></applied>"
                         , "  <applied meta=\"𝑒·0·6\" of=\"Φ.bytes\"><datum attr=\"φ\">40-1C-00-00-00-00-00-00</datum></applied>"
                         , "  <applied meta=\"𝑒·0·7\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·6</meta></applied>"
                         , "  <applied meta=\"𝑒·0·8\" of=\"𝑒·0·5.plus\"><meta attr=\"x\">𝑒·0·7</meta><ref attr=\"ρ\">Φ</ref></applied>"
                         , "  <normalized meta=\"𝑛·0·2\" of=\"Φ.φ\">𝑒·0·8</normalized>"
                         , "  <morph at=\"𝑛·0·1\">"
                         , "    <normalized meta=\"𝑛·0·3\" of=\"Φ.number\">Φ.number</normalized>"
                         , "    <applied meta=\"𝑛·0·4\" by=\"morph\" at=\"𝑛·0·1\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·1</meta></applied>"
                         , "    <formed meta=\"𝑛·0·5\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·1</meta></formed>"
                         , "    <normalized meta=\"𝑛·0·6\" of=\"𝑛·0·5.plus\">𝑛·0·4.plus</normalized>"
                         , "    <applied meta=\"𝑛·0·7\" by=\"morph\" at=\"𝑛·0·1\" of=\"𝑛·0·4.plus\"><meta attr=\"x\">𝑒·0·4</meta></applied>"
                         , "    <formed meta=\"𝑛·0·8\" of=\"𝑛·0·4.plus\"><meta attr=\"x\">𝑒·0·4</meta></formed>"
                         , "    <evaluate λ=\"L_number_plus\" by=\"morph\" at=\"𝑛·0·1\">"
                         , "      <dataize at=\"ξ.ρ\">"
                         , "        <morph at=\"ξ.ρ\">"
                         , "          <applied meta=\"𝑛·1·1\" by=\"morph\" at=\"ξ.ρ\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·1</meta></applied>"
                         , "          <formed meta=\"𝑛·1·2\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·1</meta></formed>"
                         , "          <morphed meta=\"𝑛·1·3\">𝑛·1·2</morphed>"
                         , "        </morph>"
                         , "        <boxed meta=\"𝑛·1·4\">𝑛·1·3.φ</boxed>"
                         , "        <applied meta=\"𝑒·1·1\" of=\"𝑒·0·1\"><meta attr=\"ρ\">𝑛·1·1</meta></applied>"
                         , "        <normalized meta=\"𝑛·1·5\" of=\"𝑛·1·4\">𝑒·1·1</normalized>"
                         , "        <morph at=\"𝑛·1·4\">"
                         , "          <normalized meta=\"𝑛·1·6\" of=\"Φ.bytes\">Φ.bytes</normalized>"
                         , "          <applied meta=\"𝑛·1·7\" by=\"morph\" at=\"𝑛·1·4\" of=\"Φ.bytes\"><datum attr=\"φ\">40-14-00-00-00-00-00-00</datum></applied>"
                         , "          <formed meta=\"𝑛·1·8\"><datum attr=\"φ\">40-14-00-00-00-00-00-00</datum></formed>"
                         , "          <morphed meta=\"𝑛·1·9\">𝑛·1·8</morphed>"
                         , "        </morph>"
                         , "        <boxed meta=\"𝑛·1·10\">𝑛·1·9.φ</boxed>"
                         , "        <normalized meta=\"𝑛·1·11\" of=\"𝑛·1·10\">40-14-00-00-00-00-00-00</normalized>"
                         , "        <dataized meta=\"𝛿·1·1\" number=\"5.0\">40-14-00-00-00-00-00-00</dataized>"
                         , "      </dataize>"
                         , "      <bound meta=\"𝛿1·1\">𝛿·1·1</bound>"
                         , "      <dataize at=\"ξ.x\">"
                         , "        <morph at=\"ξ.x\">"
                         , "          <applied meta=\"𝑛·1·12\" by=\"morph\" at=\"ξ.x\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·3</meta></applied>"
                         , "          <formed meta=\"𝑛·1·13\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·3</meta></formed>"
                         , "          <morphed meta=\"𝑛·1·14\">𝑛·1·13</morphed>"
                         , "        </morph>"
                         , "        <boxed meta=\"𝑛·1·15\">𝑛·1·14.φ</boxed>"
                         , "        <applied meta=\"𝑒·1·2\" of=\"𝑒·0·3\"><meta attr=\"ρ\">𝑛·1·12</meta></applied>"
                         , "        <normalized meta=\"𝑛·1·16\" of=\"𝑛·1·15\">𝑒·1·2</normalized>"
                         , "        <morph at=\"𝑛·1·15\">"
                         , "          <applied meta=\"𝑛·1·17\" by=\"morph\" at=\"𝑛·1·15\" of=\"Φ.bytes\"><datum attr=\"φ\">40-18-00-00-00-00-00-00</datum></applied>"
                         , "          <formed meta=\"𝑛·1·18\"><datum attr=\"φ\">40-18-00-00-00-00-00-00</datum></formed>"
                         , "          <morphed meta=\"𝑛·1·19\">𝑛·1·18</morphed>"
                         , "        </morph>"
                         , "        <boxed meta=\"𝑛·1·20\">𝑛·1·19.φ</boxed>"
                         , "        <normalized meta=\"𝑛·1·21\" of=\"𝑛·1·20\">40-18-00-00-00-00-00-00</normalized>"
                         , "        <dataized meta=\"𝛿·1·2\" number=\"6.0\">40-18-00-00-00-00-00-00</dataized>"
                         , "      </dataize>"
                         , "      <bound meta=\"𝛿2·1\">𝛿·1·2</bound>"
                         , "      <minted symbol=\"𝜎1\">40-14-00-00-00-00-00-00 40-18-00-00-00-00-00-00</minted>"
                         , "      <applied meta=\"𝑒·1·3\" of=\"Φ.number\"><symbol attr=\"φ\">𝜎1</symbol></applied>"
                         , "      <built meta=\"𝑛·1·22\">𝑒·1·3</built>"
                         , "      <morph at=\"𝑛·1·22\">"
                         , "        <applied meta=\"𝑛·1·23\" by=\"morph\" at=\"𝑛·1·22\" of=\"Φ.number\"><symbol attr=\"φ\">𝜎1</symbol></applied>"
                         , "        <formed meta=\"𝑛·1·24\" of=\"Φ.number\"><symbol attr=\"φ\">𝜎1</symbol></formed>"
                         , "        <morphed meta=\"𝑛·1·25\">𝑛·1·24</morphed>"
                         , "      </morph>"
                         , "      <answered meta=\"𝑛·1·26\">𝑛·1·25</answered>"
                         , "      <evaluated meta=\"𝑛·1·27\" of=\"𝑛·0·8\">𝑛·1·26</evaluated>"
                         , "    </evaluate>"
                         , "    <normalized meta=\"𝑛·0·9\" of=\"𝑛·1·27.plus\">𝑛·1·23.plus</normalized>"
                         , "    <applied meta=\"𝑛·0·10\" by=\"morph\" at=\"𝑛·0·1\" of=\"𝑛·1·23.plus\"><meta attr=\"x\">𝑒·0·7</meta></applied>"
                         , "    <formed meta=\"𝑛·0·11\" of=\"𝑛·1·23.plus\"><meta attr=\"x\">𝑒·0·7</meta></formed>"
                         , "    <morphed meta=\"𝑛·0·12\">𝑛·0·11</morphed>"
                         , "  </morph>"
                         , "  <evaluate λ=\"L_number_plus\" by=\"dataize\" at=\"𝑛·0·1\">"
                         , "    <dataize at=\"ξ.ρ\">"
                         , "      <morph at=\"ξ.ρ\">"
                         , "        <applied meta=\"𝑛·2·1\" by=\"morph\" at=\"ξ.ρ\" of=\"Φ.number\"><symbol attr=\"φ\">𝜎1</symbol></applied>"
                         , "        <formed meta=\"𝑛·2·2\" of=\"Φ.number\"><symbol attr=\"φ\">𝜎1</symbol></formed>"
                         , "        <morphed meta=\"𝑛·2·3\">𝑛·2·2</morphed>"
                         , "      </morph>"
                         , "      <boxed meta=\"𝑛·2·4\">𝑛·2·3.φ</boxed>"
                         , "      <normalized meta=\"𝑛·2·5\" of=\"𝑛·2·4\">𝜎1</normalized>"
                         , "      <manufactured meta=\"𝛿·2·1\">𝜎1</manufactured>"
                         , "    </dataize>"
                         , "    <bound meta=\"𝛿1·2\">𝛿·2·1</bound>"
                         , "    <dataize at=\"ξ.x\">"
                         , "      <morph at=\"ξ.x\">"
                         , "        <applied meta=\"𝑛·2·6\" by=\"morph\" at=\"ξ.x\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·6</meta></applied>"
                         , "        <formed meta=\"𝑛·2·7\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·6</meta></formed>"
                         , "        <morphed meta=\"𝑛·2·8\">𝑛·2·7</morphed>"
                         , "      </morph>"
                         , "      <boxed meta=\"𝑛·2·9\">𝑛·2·8.φ</boxed>"
                         , "      <applied meta=\"𝑒·2·1\" of=\"𝑒·0·6\"><meta attr=\"ρ\">𝑛·2·6</meta></applied>"
                         , "      <normalized meta=\"𝑛·2·10\" of=\"𝑛·2·9\">𝑒·2·1</normalized>"
                         , "      <morph at=\"𝑛·2·9\">"
                         , "        <applied meta=\"𝑛·2·11\" by=\"morph\" at=\"𝑛·2·9\" of=\"Φ.bytes\"><datum attr=\"φ\">40-1C-00-00-00-00-00-00</datum></applied>"
                         , "        <formed meta=\"𝑛·2·12\"><datum attr=\"φ\">40-1C-00-00-00-00-00-00</datum></formed>"
                         , "        <morphed meta=\"𝑛·2·13\">𝑛·2·12</morphed>"
                         , "      </morph>"
                         , "      <boxed meta=\"𝑛·2·14\">𝑛·2·13.φ</boxed>"
                         , "      <normalized meta=\"𝑛·2·15\" of=\"𝑛·2·14\">40-1C-00-00-00-00-00-00</normalized>"
                         , "      <dataized meta=\"𝛿·2·2\" number=\"7.0\">40-1C-00-00-00-00-00-00</dataized>"
                         , "    </dataize>"
                         , "    <bound meta=\"𝛿2·2\">𝛿·2·2</bound>"
                         , "    <minted symbol=\"𝜎2\">𝜎1 40-1C-00-00-00-00-00-00</minted>"
                         , "    <applied meta=\"𝑒·2·2\" of=\"Φ.number\"><symbol attr=\"φ\">𝜎2</symbol></applied>"
                         , "    <built meta=\"𝑛·2·16\">𝑒·2·2</built>"
                         , "    <morph at=\"𝑛·2·16\">"
                         , "      <applied meta=\"𝑛·2·17\" by=\"morph\" at=\"𝑛·2·16\" of=\"Φ.number\"><symbol attr=\"φ\">𝜎2</symbol></applied>"
                         , "      <formed meta=\"𝑛·2·18\" of=\"Φ.number\"><symbol attr=\"φ\">𝜎2</symbol></formed>"
                         , "      <morphed meta=\"𝑛·2·19\">𝑛·2·18</morphed>"
                         , "    </morph>"
                         , "    <answered meta=\"𝑛·2·20\">𝑛·2·19</answered>"
                         , "    <evaluated meta=\"𝑛·2·21\" of=\"𝑛·0·11\">𝑛·2·20</evaluated>"
                         , "  </evaluate>"
                         , "  <boxed meta=\"𝑛·0·13\">𝑛·2·21.φ</boxed>"
                         , "  <normalized meta=\"𝑛·0·14\" of=\"𝑛·0·13\">𝜎2</normalized>"
                         , "  <manufactured meta=\"𝛿·0·1\">𝜎2</manufactured>"
                         , "</dataize>"
                         ]

        it "writes a firing whose two sides do not join as diverged, naming both sides" $
          withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
            hClose stream
            withLambdasOf
              (T.pack "- λ: L_fork\n  dataize:\n    𝛿1: $.c\n  join:\n    on: 𝛿1\n    left: $.a\n    right: $.b\n")
              $ \joins ->
                withStdin
                  "⟦ y ↦ ⟦ c ↦ ⟦ λ ⤍ 𝜎1 ⟧, a ↦ ⟦ φ ↦ ⟦ Δ ⤍ 01- ⟧ ⟧, b ↦ ⟦ φ ↦ ⟦ Δ ⤍ 02- ⟧ ⟧, λ ⤍ L_fork ⟧.φ ⟧"
                  $ testCLIFailed
                    [ "morph"
                    , "--symbolic=" ++ joins
                    , "--locator=Q.y"
                    , "--protocol=" ++ path
                    , "--quiet"
                    , "--sweet"
                    , "--hide-rho"
                    ]
                    ["No entry of --symbolic answers the λ function 'L_fork'"]
            records <- readProtocol path
            lines records
              `shouldBe` [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                         , "<morph at=\"Φ.y\">"
                         , "  <evaluate λ=\"L_fork\" by=\"morph\" at=\"Φ.y\">"
                         , "    <dataize at=\"ξ.c\">"
                         , "      <manufactured meta=\"𝛿·1·1\">𝜎1</manufactured>"
                         , "    </dataize>"
                         , "    <bound meta=\"𝛿1·1\">𝛿·1·1</bound>"
                         , "    <morph at=\"ξ.a\">"
                         , "      <formed meta=\"𝑒·1·1\"><datum attr=\"φ\">01-</datum></formed>"
                         , "      <morphed meta=\"𝑛·1·1\">𝑒·1·1</morphed>"
                         , "    </morph>"
                         , "    <morph at=\"ξ.b\">"
                         , "      <formed meta=\"𝑒·1·2\"><datum attr=\"φ\">02-</datum></formed>"
                         , "      <morphed meta=\"𝑛·1·2\">𝑒·1·2</morphed>"
                         , "    </morph>"
                         , "    <diverged left=\"𝑛·1·1\" right=\"𝑛·1·2\" at=\".φ.Δ\" reason=\"the join names no otherwise\"><left Δ=\"01-\"/><right Δ=\"02-\"/></diverged>"
                         , "  </evaluate>"
                         , "</morph>"
                         ]

        it
          "writes the symbol a join minted for two sides that differ only in their symbols as an element of its own"
          $ withTempFile "protocolXXXXXX.xml"
          $ \(path, stream) -> do
            hClose stream
            withLambdasOf
              (T.pack "- λ: L_fork\n  dataize:\n    𝛿1: $.c\n  join:\n    on: 𝛿1\n    left: $.a\n    right: $.b\n")
              $ \joins ->
                withStdin "⟦ y ↦ ⟦ c ↦ ⟦ λ ⤍ 𝜎1 ⟧, a ↦ ⟦ φ ↦ ⟦ λ ⤍ 𝜎2 ⟧ ⟧, b ↦ ⟦ φ ↦ ⟦ λ ⤍ 𝜎3 ⟧ ⟧, λ ⤍ L_fork ⟧.φ ⟧" $
                  testCLISucceeded
                    [ "morph"
                    , "--symbolic=" ++ joins
                    , "--locator=Q.y"
                    , "--protocol=" ++ path
                    , "--quiet"
                    , "--sweet"
                    , "--hide-rho"
                    ]
                    []
            records <- readProtocol path
            lines records
              `shouldBe` [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                         , "<morph at=\"Φ.y\">"
                         , "  <evaluate λ=\"L_fork\" by=\"morph\" at=\"Φ.y\">"
                         , "    <dataize at=\"ξ.c\">"
                         , "      <manufactured meta=\"𝛿·1·1\">𝜎1</manufactured>"
                         , "    </dataize>"
                         , "    <bound meta=\"𝛿1·1\">𝛿·1·1</bound>"
                         , "    <morph at=\"ξ.a\">"
                         , "      <formed meta=\"𝑒·1·1\"><symbol attr=\"φ\">𝜎2</symbol></formed>"
                         , "      <morphed meta=\"𝑛·1·1\">𝑒·1·1</morphed>"
                         , "    </morph>"
                         , "    <morph at=\"ξ.b\">"
                         , "      <formed meta=\"𝑒·1·2\"><symbol attr=\"φ\">𝜎3</symbol></formed>"
                         , "      <morphed meta=\"𝑛·1·2\">𝑒·1·2</morphed>"
                         , "    </morph>"
                         , "    <joined symbol=\"𝜎4\" on=\"𝛿1·1\" left=\"𝜎2\" right=\"𝜎3\"/>"
                         , "    <formed meta=\"𝑒·1·3\"><symbol attr=\"φ\">𝜎4</symbol></formed>"
                         , "    <answered meta=\"𝑛·1·3\">𝑒·1·3</answered>"
                         , "    <formed meta=\"𝑒·1·4\" λ=\"L_fork\"><symbol attr=\"c\">𝜎1</symbol><meta attr=\"a\">𝑛·1·1</meta><meta attr=\"b\">𝑛·1·2</meta></formed>"
                         , "    <evaluated meta=\"𝑛·1·4\" of=\"𝑒·1·4\">𝑛·1·3</evaluated>"
                         , "  </evaluate>"
                         , "  <normalized meta=\"𝑛·0·1\" of=\"𝑛·1·4.φ\">𝜎4</normalized>"
                         , "  <morphed meta=\"𝑛·0·2\">𝜎4</morphed>"
                         , "</morph>"
                         ]

        it "writes one 'minted' element per symbol the answer asked for" $
          withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
            hClose stream
            withLambdasOf
              (T.pack "- λ: L_pair\n  morph:\n    𝑛1: $.x\n  𝑛: ⟦ left ↦ ⟦ λ ⤍ 𝜎 ⟧, right ↦ ⟦ λ ⤍ 𝜎 ⟧ ⟧\n")
              $ \pairs ->
                withStdin "⟦ y ↦ ⟦ x ↦ ⟦ Δ ⤍ 01- ⟧, λ ⤍ L_pair ⟧.left ⟧" $
                  testCLISucceeded
                    [ "morph"
                    , "--symbolic=" ++ pairs
                    , "--locator=Q.y"
                    , "--protocol=" ++ path
                    , "--quiet"
                    , "--sweet"
                    , "--hide-rho"
                    ]
                    []
            records <- readProtocol path
            lines records
              `shouldBe` [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                         , "<morph at=\"Φ.y\">"
                         , "  <evaluate λ=\"L_pair\" by=\"morph\" at=\"Φ.y\">"
                         , "    <morph at=\"ξ.x\">"
                         , "      <morphed meta=\"𝑛·1·1\">01-</morphed>"
                         , "    </morph>"
                         , "    <bound meta=\"𝑛1·1\">01-</bound>"
                         , "    <minted symbol=\"𝜎1\"/>"
                         , "    <minted symbol=\"𝜎2\"/>"
                         , "    <formed meta=\"𝑒·1·1\"><symbol attr=\"left\">𝜎1</symbol><symbol attr=\"right\">𝜎2</symbol></formed>"
                         , "    <built meta=\"𝑛·1·2\">𝑒·1·1</built>"
                         , "    <morph at=\"𝑛·1·2\">"
                         , "      <morphed meta=\"𝑛·1·3\">𝑒·1·1</morphed>"
                         , "    </morph>"
                         , "    <answered meta=\"𝑛·1·4\">𝑛·1·3</answered>"
                         , "    <formed meta=\"𝑒·1·2\" λ=\"L_pair\"><datum attr=\"x\">01-</datum></formed>"
                         , "    <evaluated meta=\"𝑛·1·5\" of=\"𝑒·1·2\">𝑛·1·4</evaluated>"
                         , "  </evaluate>"
                         , "  <normalized meta=\"𝑛·0·1\" of=\"𝑛·1·5.left\">𝜎1</normalized>"
                         , "  <morphed meta=\"𝑛·0·2\">𝜎1</morphed>"
                         , "</morph>"
                         ]

        it "writes no 'minted' element for a firing minting nothing" $
          withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
            hClose stream
            withLambdasOf (T.pack "- λ: L_keep\n  morph:\n    𝑛1: $.x\n  𝑛: ⟦ z ↦ 𝑛1 ⟧\n") $ \keeps ->
              withStdin "⟦ y ↦ ⟦ x ↦ ⟦ Δ ⤍ 01- ⟧, λ ⤍ L_keep ⟧.z ⟧" $
                testCLISucceeded
                  [ "morph"
                  , "--symbolic=" ++ keeps
                  , "--locator=Q.y"
                  , "--protocol=" ++ path
                  , "--quiet"
                  , "--sweet"
                  , "--hide-rho"
                  ]
                  []
            records <- readProtocol path
            lines records
              `shouldBe` [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                         , "<morph at=\"Φ.y\">"
                         , "  <evaluate λ=\"L_keep\" by=\"morph\" at=\"Φ.y\">"
                         , "    <morph at=\"ξ.x\">"
                         , "      <morphed meta=\"𝑛·1·1\">01-</morphed>"
                         , "    </morph>"
                         , "    <bound meta=\"𝑛1·1\">01-</bound>"
                         , "    <formed meta=\"𝑒·1·1\"><datum attr=\"z\">01-</datum></formed>"
                         , "    <built meta=\"𝑛·1·2\">𝑒·1·1</built>"
                         , "    <morph at=\"𝑛·1·2\">"
                         , "      <morphed meta=\"𝑛·1·3\">𝑒·1·1</morphed>"
                         , "    </morph>"
                         , "    <answered meta=\"𝑛·1·4\">𝑛·1·3</answered>"
                         , "    <formed meta=\"𝑒·1·2\" λ=\"L_keep\"><datum attr=\"x\">01-</datum></formed>"
                         , "    <evaluated meta=\"𝑛·1·5\" of=\"𝑒·1·2\">𝑛·1·4</evaluated>"
                         , "  </evaluate>"
                         , "  <normalized meta=\"𝑛·0·1\" of=\"𝑛·1·5.z\">01-</normalized>"
                         , "  <morphed meta=\"𝑛·0·2\">01-</morphed>"
                         , "</morph>"
                         ]

        it "nests a firing an operand took inside the firing that asked" $
          withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
            hClose stream
            withStdin nested $
              testCLISucceeded ["dataize", symbolic, "--protocol=" ++ path, "--quiet", "--sweet", "--hide-rho"] []
            records <- readProtocol path
            lines records
              `shouldBe` [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                         , "<dataize at=\"Φ\">"
                         , "  <boxed meta=\"𝑛·0·1\">Φ.φ</boxed>"
                         , "  <applied meta=\"𝑒·0·1\" of=\"Φ.bytes\"><datum attr=\"φ\">40-14-00-00-00-00-00-00</datum></applied>"
                         , "  <applied meta=\"𝑒·0·2\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·1</meta></applied>"
                         , "  <applied meta=\"𝑒·0·3\" of=\"Φ.bytes\"><datum attr=\"φ\">40-18-00-00-00-00-00-00</datum></applied>"
                         , "  <applied meta=\"𝑒·0·4\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·3</meta></applied>"
                         , "  <applied meta=\"𝑒·0·5\" of=\"Φ.bytes\"><datum attr=\"φ\">40-1C-00-00-00-00-00-00</datum></applied>"
                         , "  <applied meta=\"𝑒·0·6\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·5</meta></applied>"
                         , "  <applied meta=\"𝑒·0·7\" of=\"𝑒·0·4.plus\"><meta attr=\"x\">𝑒·0·6</meta></applied>"
                         , "  <applied meta=\"𝑒·0·8\" of=\"𝑒·0·2.plus\"><meta attr=\"x\">𝑒·0·7</meta><ref attr=\"ρ\">Φ</ref></applied>"
                         , "  <normalized meta=\"𝑛·0·2\" of=\"Φ.φ\">𝑒·0·8</normalized>"
                         , "  <morph at=\"𝑛·0·1\">"
                         , "    <normalized meta=\"𝑛·0·3\" of=\"Φ.number\">Φ.number</normalized>"
                         , "    <applied meta=\"𝑛·0·4\" by=\"morph\" at=\"𝑛·0·1\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·1</meta></applied>"
                         , "    <formed meta=\"𝑛·0·5\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·1</meta></formed>"
                         , "    <normalized meta=\"𝑛·0·6\" of=\"𝑛·0·5.plus\">𝑛·0·4.plus</normalized>"
                         , "    <shared meta=\"𝑛·1\">𝑒·0·7</shared>"
                         , "    <applied meta=\"𝑛·0·7\" by=\"morph\" at=\"𝑛·0·1\" of=\"𝑛·0·4.plus\"><meta attr=\"x\">𝑛·1</meta></applied>"
                         , "    <formed meta=\"𝑛·0·8\" of=\"𝑛·0·4.plus\"><meta attr=\"x\">𝑛·1</meta></formed>"
                         , "    <morphed meta=\"𝑛·0·9\">𝑛·0·8</morphed>"
                         , "  </morph>"
                         , "  <evaluate λ=\"L_number_plus\" by=\"dataize\" at=\"𝑛·0·1\">"
                         , "    <dataize at=\"ξ.ρ\">"
                         , "      <morph at=\"ξ.ρ\">"
                         , "        <applied meta=\"𝑛·1·1\" by=\"morph\" at=\"ξ.ρ\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·1</meta></applied>"
                         , "        <formed meta=\"𝑛·1·2\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·1</meta></formed>"
                         , "        <morphed meta=\"𝑛·1·3\">𝑛·1·2</morphed>"
                         , "      </morph>"
                         , "      <boxed meta=\"𝑛·1·4\">𝑛·1·3.φ</boxed>"
                         , "      <applied meta=\"𝑒·1·1\" of=\"𝑒·0·1\"><meta attr=\"ρ\">𝑛·1·1</meta></applied>"
                         , "      <normalized meta=\"𝑛·1·5\" of=\"𝑛·1·4\">𝑒·1·1</normalized>"
                         , "      <morph at=\"𝑛·1·4\">"
                         , "        <normalized meta=\"𝑛·1·6\" of=\"Φ.bytes\">Φ.bytes</normalized>"
                         , "        <applied meta=\"𝑛·1·7\" by=\"morph\" at=\"𝑛·1·4\" of=\"Φ.bytes\"><datum attr=\"φ\">40-14-00-00-00-00-00-00</datum></applied>"
                         , "        <formed meta=\"𝑛·1·8\"><datum attr=\"φ\">40-14-00-00-00-00-00-00</datum></formed>"
                         , "        <morphed meta=\"𝑛·1·9\">𝑛·1·8</morphed>"
                         , "      </morph>"
                         , "      <boxed meta=\"𝑛·1·10\">𝑛·1·9.φ</boxed>"
                         , "      <normalized meta=\"𝑛·1·11\" of=\"𝑛·1·10\">40-14-00-00-00-00-00-00</normalized>"
                         , "      <dataized meta=\"𝛿·1·1\" number=\"5.0\">40-14-00-00-00-00-00-00</dataized>"
                         , "    </dataize>"
                         , "    <bound meta=\"𝛿1·1\">𝛿·1·1</bound>"
                         , "    <dataize at=\"ξ.x\">"
                         , "      <morph at=\"ξ.x\">"
                         , "        <applied meta=\"𝑛·1·12\" by=\"morph\" at=\"ξ.x\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·3</meta></applied>"
                         , "        <formed meta=\"𝑛·1·13\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·3</meta></formed>"
                         , "        <normalized meta=\"𝑛·1·14\" of=\"𝑛·1·13.plus\">𝑛·1·12.plus</normalized>"
                         , "        <applied meta=\"𝑛·1·15\" by=\"morph\" at=\"ξ.x\" of=\"𝑛·1·12.plus\"><meta attr=\"x\">𝑒·0·6</meta></applied>"
                         , "        <formed meta=\"𝑛·1·16\" of=\"𝑛·1·12.plus\"><meta attr=\"x\">𝑒·0·6</meta></formed>"
                         , "        <morphed meta=\"𝑛·1·17\">𝑛·1·16</morphed>"
                         , "      </morph>"
                         , "      <evaluate λ=\"L_number_plus\" by=\"dataize\" at=\"ξ.x\">"
                         , "        <dataize at=\"ξ.ρ\">"
                         , "          <morph at=\"ξ.ρ\">"
                         , "            <applied meta=\"𝑛·2·1\" by=\"morph\" at=\"ξ.ρ\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·3</meta></applied>"
                         , "            <formed meta=\"𝑛·2·2\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·3</meta></formed>"
                         , "            <morphed meta=\"𝑛·2·3\">𝑛·2·2</morphed>"
                         , "          </morph>"
                         , "          <boxed meta=\"𝑛·2·4\">𝑛·2·3.φ</boxed>"
                         , "          <applied meta=\"𝑒·2·1\" of=\"𝑒·0·3\"><meta attr=\"ρ\">𝑛·2·1</meta></applied>"
                         , "          <normalized meta=\"𝑛·2·5\" of=\"𝑛·2·4\">𝑒·2·1</normalized>"
                         , "          <morph at=\"𝑛·2·4\">"
                         , "            <applied meta=\"𝑛·2·6\" by=\"morph\" at=\"𝑛·2·4\" of=\"Φ.bytes\"><datum attr=\"φ\">40-18-00-00-00-00-00-00</datum></applied>"
                         , "            <formed meta=\"𝑛·2·7\"><datum attr=\"φ\">40-18-00-00-00-00-00-00</datum></formed>"
                         , "            <morphed meta=\"𝑛·2·8\">𝑛·2·7</morphed>"
                         , "          </morph>"
                         , "          <boxed meta=\"𝑛·2·9\">𝑛·2·8.φ</boxed>"
                         , "          <normalized meta=\"𝑛·2·10\" of=\"𝑛·2·9\">40-18-00-00-00-00-00-00</normalized>"
                         , "          <dataized meta=\"𝛿·2·1\" number=\"6.0\">40-18-00-00-00-00-00-00</dataized>"
                         , "        </dataize>"
                         , "        <bound meta=\"𝛿1·2\">𝛿·2·1</bound>"
                         , "        <dataize at=\"ξ.x\">"
                         , "          <morph at=\"ξ.x\">"
                         , "            <applied meta=\"𝑛·2·11\" by=\"morph\" at=\"ξ.x\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·5</meta></applied>"
                         , "            <formed meta=\"𝑛·2·12\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·5</meta></formed>"
                         , "            <morphed meta=\"𝑛·2·13\">𝑛·2·12</morphed>"
                         , "          </morph>"
                         , "          <boxed meta=\"𝑛·2·14\">𝑛·2·13.φ</boxed>"
                         , "          <applied meta=\"𝑒·2·2\" of=\"𝑒·0·5\"><meta attr=\"ρ\">𝑛·2·11</meta></applied>"
                         , "          <normalized meta=\"𝑛·2·15\" of=\"𝑛·2·14\">𝑒·2·2</normalized>"
                         , "          <morph at=\"𝑛·2·14\">"
                         , "            <applied meta=\"𝑛·2·16\" by=\"morph\" at=\"𝑛·2·14\" of=\"Φ.bytes\"><datum attr=\"φ\">40-1C-00-00-00-00-00-00</datum></applied>"
                         , "            <formed meta=\"𝑛·2·17\"><datum attr=\"φ\">40-1C-00-00-00-00-00-00</datum></formed>"
                         , "            <morphed meta=\"𝑛·2·18\">𝑛·2·17</morphed>"
                         , "          </morph>"
                         , "          <boxed meta=\"𝑛·2·19\">𝑛·2·18.φ</boxed>"
                         , "          <normalized meta=\"𝑛·2·20\" of=\"𝑛·2·19\">40-1C-00-00-00-00-00-00</normalized>"
                         , "          <dataized meta=\"𝛿·2·2\" number=\"7.0\">40-1C-00-00-00-00-00-00</dataized>"
                         , "        </dataize>"
                         , "        <bound meta=\"𝛿2·2\">𝛿·2·2</bound>"
                         , "        <minted symbol=\"𝜎1\">40-18-00-00-00-00-00-00 40-1C-00-00-00-00-00-00</minted>"
                         , "        <applied meta=\"𝑒·2·3\" of=\"Φ.number\"><symbol attr=\"φ\">𝜎1</symbol></applied>"
                         , "        <built meta=\"𝑛·2·21\">𝑒·2·3</built>"
                         , "        <morph at=\"𝑛·2·21\">"
                         , "          <applied meta=\"𝑛·2·22\" by=\"morph\" at=\"𝑛·2·21\" of=\"Φ.number\"><symbol attr=\"φ\">𝜎1</symbol></applied>"
                         , "          <formed meta=\"𝑛·2·23\" of=\"Φ.number\"><symbol attr=\"φ\">𝜎1</symbol></formed>"
                         , "          <morphed meta=\"𝑛·2·24\">𝑛·2·23</morphed>"
                         , "        </morph>"
                         , "        <answered meta=\"𝑛·2·25\">𝑛·2·24</answered>"
                         , "        <evaluated meta=\"𝑛·2·26\" of=\"𝑛·1·16\">𝑛·2·25</evaluated>"
                         , "      </evaluate>"
                         , "      <boxed meta=\"𝑛·1·18\">𝑛·2·26.φ</boxed>"
                         , "      <normalized meta=\"𝑛·1·19\" of=\"𝑛·1·18\">𝜎1</normalized>"
                         , "      <manufactured meta=\"𝛿·1·2\">𝜎1</manufactured>"
                         , "    </dataize>"
                         , "    <bound meta=\"𝛿2·1\">𝛿·1·2</bound>"
                         , "    <minted symbol=\"𝜎2\">40-14-00-00-00-00-00-00 𝜎1</minted>"
                         , "    <applied meta=\"𝑒·1·2\" of=\"Φ.number\"><symbol attr=\"φ\">𝜎2</symbol></applied>"
                         , "    <built meta=\"𝑛·1·20\">𝑒·1·2</built>"
                         , "    <morph at=\"𝑛·1·20\">"
                         , "      <applied meta=\"𝑛·1·21\" by=\"morph\" at=\"𝑛·1·20\" of=\"Φ.number\"><symbol attr=\"φ\">𝜎2</symbol></applied>"
                         , "      <formed meta=\"𝑛·1·22\" of=\"Φ.number\"><symbol attr=\"φ\">𝜎2</symbol></formed>"
                         , "      <morphed meta=\"𝑛·1·23\">𝑛·1·22</morphed>"
                         , "    </morph>"
                         , "    <answered meta=\"𝑛·1·24\">𝑛·1·23</answered>"
                         , "    <evaluated meta=\"𝑛·1·25\" of=\"𝑛·0·8\">𝑛·1·24</evaluated>"
                         , "  </evaluate>"
                         , "  <boxed meta=\"𝑛·0·10\">𝑛·1·25.φ</boxed>"
                         , "  <normalized meta=\"𝑛·0·11\" of=\"𝑛·0·10\">𝜎2</normalized>"
                         , "  <manufactured meta=\"𝛿·0·1\">𝜎2</manufactured>"
                         , "</dataize>"
                         ]

        it "records a λ function no entry answers as a childless element" $
          withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
            hClose stream
            withStdin
              "[[ bytes ↦ ⟦ φ ↦ ∅ ⟧, number(φ) -> [[ times(^, x) -> [[ L> L_number_times ]], nope -> [[ ^ -> ?, L> L_number_nope ]] ]], @ -> 2.times(x -> 3).nope ]]"
              $ testCLISucceeded
                ["dataize", symbolic, "--partial", "--protocol=" ++ path, "--quiet", "--sweet", "--hide-rho"]
                []
            records <- readProtocol path
            lines records
              `shouldBe` [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                         , "<dataize at=\"Φ\">"
                         , "  <boxed meta=\"𝑛·0·1\">Φ.φ</boxed>"
                         , "  <applied meta=\"𝑒·0·1\" of=\"Φ.bytes\"><datum attr=\"φ\">40-00-00-00-00-00-00-00</datum></applied>"
                         , "  <applied meta=\"𝑒·0·2\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·1</meta></applied>"
                         , "  <applied meta=\"𝑒·0·3\" of=\"Φ.bytes\"><datum attr=\"φ\">40-08-00-00-00-00-00-00</datum></applied>"
                         , "  <applied meta=\"𝑒·0·4\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·3</meta></applied>"
                         , "  <applied meta=\"𝑒·0·5\" of=\"𝑒·0·2.times\"><meta attr=\"x\">𝑒·0·4</meta></applied>"
                         , "  <applied meta=\"𝑒·0·6\" of=\"𝑒·0·5.nope\"><ref attr=\"ρ\">Φ</ref></applied>"
                         , "  <normalized meta=\"𝑛·0·2\" of=\"Φ.φ\">𝑒·0·6</normalized>"
                         , "  <morph at=\"𝑛·0·1\">"
                         , "    <normalized meta=\"𝑛·0·3\" of=\"Φ.number\">Φ.number</normalized>"
                         , "    <applied meta=\"𝑛·0·4\" by=\"morph\" at=\"𝑛·0·1\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·1</meta></applied>"
                         , "    <formed meta=\"𝑛·0·5\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·1</meta></formed>"
                         , "    <normalized meta=\"𝑛·0·6\" of=\"𝑛·0·5.times\">𝑛·0·4.times</normalized>"
                         , "    <applied meta=\"𝑛·0·7\" by=\"morph\" at=\"𝑛·0·1\" of=\"𝑛·0·4.times\"><meta attr=\"x\">𝑒·0·4</meta></applied>"
                         , "    <formed meta=\"𝑛·0·8\" of=\"𝑛·0·4.times\"><meta attr=\"x\">𝑒·0·4</meta></formed>"
                         , "    <evaluate λ=\"L_number_times\" by=\"morph\" at=\"𝑛·0·1\">"
                         , "      <dataize at=\"ξ.ρ\">"
                         , "        <morph at=\"ξ.ρ\">"
                         , "          <applied meta=\"𝑛·1·1\" by=\"morph\" at=\"ξ.ρ\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·1</meta></applied>"
                         , "          <formed meta=\"𝑛·1·2\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·1</meta></formed>"
                         , "          <morphed meta=\"𝑛·1·3\">𝑛·1·2</morphed>"
                         , "        </morph>"
                         , "        <boxed meta=\"𝑛·1·4\">𝑛·1·3.φ</boxed>"
                         , "        <applied meta=\"𝑒·1·1\" of=\"𝑒·0·1\"><meta attr=\"ρ\">𝑛·1·1</meta></applied>"
                         , "        <normalized meta=\"𝑛·1·5\" of=\"𝑛·1·4\">𝑒·1·1</normalized>"
                         , "        <morph at=\"𝑛·1·4\">"
                         , "          <normalized meta=\"𝑛·1·6\" of=\"Φ.bytes\">Φ.bytes</normalized>"
                         , "          <applied meta=\"𝑛·1·7\" by=\"morph\" at=\"𝑛·1·4\" of=\"Φ.bytes\"><datum attr=\"φ\">40-00-00-00-00-00-00-00</datum></applied>"
                         , "          <formed meta=\"𝑛·1·8\"><datum attr=\"φ\">40-00-00-00-00-00-00-00</datum></formed>"
                         , "          <morphed meta=\"𝑛·1·9\">𝑛·1·8</morphed>"
                         , "        </morph>"
                         , "        <boxed meta=\"𝑛·1·10\">𝑛·1·9.φ</boxed>"
                         , "        <normalized meta=\"𝑛·1·11\" of=\"𝑛·1·10\">40-00-00-00-00-00-00-00</normalized>"
                         , "        <dataized meta=\"𝛿·1·1\" number=\"2.0\">40-00-00-00-00-00-00-00</dataized>"
                         , "      </dataize>"
                         , "      <bound meta=\"𝛿1·1\">𝛿·1·1</bound>"
                         , "      <dataize at=\"ξ.x\">"
                         , "        <morph at=\"ξ.x\">"
                         , "          <applied meta=\"𝑛·1·12\" by=\"morph\" at=\"ξ.x\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·3</meta></applied>"
                         , "          <formed meta=\"𝑛·1·13\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·3</meta></formed>"
                         , "          <morphed meta=\"𝑛·1·14\">𝑛·1·13</morphed>"
                         , "        </morph>"
                         , "        <boxed meta=\"𝑛·1·15\">𝑛·1·14.φ</boxed>"
                         , "        <applied meta=\"𝑒·1·2\" of=\"𝑒·0·3\"><meta attr=\"ρ\">𝑛·1·12</meta></applied>"
                         , "        <normalized meta=\"𝑛·1·16\" of=\"𝑛·1·15\">𝑒·1·2</normalized>"
                         , "        <morph at=\"𝑛·1·15\">"
                         , "          <applied meta=\"𝑛·1·17\" by=\"morph\" at=\"𝑛·1·15\" of=\"Φ.bytes\"><datum attr=\"φ\">40-08-00-00-00-00-00-00</datum></applied>"
                         , "          <formed meta=\"𝑛·1·18\"><datum attr=\"φ\">40-08-00-00-00-00-00-00</datum></formed>"
                         , "          <morphed meta=\"𝑛·1·19\">𝑛·1·18</morphed>"
                         , "        </morph>"
                         , "        <boxed meta=\"𝑛·1·20\">𝑛·1·19.φ</boxed>"
                         , "        <normalized meta=\"𝑛·1·21\" of=\"𝑛·1·20\">40-08-00-00-00-00-00-00</normalized>"
                         , "        <dataized meta=\"𝛿·1·2\" number=\"3.0\">40-08-00-00-00-00-00-00</dataized>"
                         , "      </dataize>"
                         , "      <bound meta=\"𝛿2·1\">𝛿·1·2</bound>"
                         , "      <minted symbol=\"𝜎1\">40-00-00-00-00-00-00-00 40-08-00-00-00-00-00-00</minted>"
                         , "      <applied meta=\"𝑒·1·3\" of=\"Φ.number\"><symbol attr=\"φ\">𝜎1</symbol></applied>"
                         , "      <built meta=\"𝑛·1·22\">𝑒·1·3</built>"
                         , "      <morph at=\"𝑛·1·22\">"
                         , "        <applied meta=\"𝑛·1·23\" by=\"morph\" at=\"𝑛·1·22\" of=\"Φ.number\"><symbol attr=\"φ\">𝜎1</symbol></applied>"
                         , "        <formed meta=\"𝑛·1·24\" of=\"Φ.number\"><symbol attr=\"φ\">𝜎1</symbol></formed>"
                         , "        <morphed meta=\"𝑛·1·25\">𝑛·1·24</morphed>"
                         , "      </morph>"
                         , "      <answered meta=\"𝑛·1·26\">𝑛·1·25</answered>"
                         , "      <evaluated meta=\"𝑛·1·27\" of=\"𝑛·0·8\">𝑛·1·26</evaluated>"
                         , "    </evaluate>"
                         , "    <normalized meta=\"𝑛·0·9\" of=\"𝑛·1·27.nope\">𝑛·1·23.nope</normalized>"
                         , "    <morphed meta=\"𝑛·0·10\">𝑛·1·23.nope</morphed>"
                         , "  </morph>"
                         , "  <unanswered λ=\"L_number_nope\" by=\"dataize\">𝑛·1·23.nope</unanswered>"
                         , "</dataize>"
                         ]

        it "names the root after the judgment a morphing ran" $
          withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
            hClose stream
            withStdin "[[ x -> [[ L> L_number_nope ]].foo ]]" $
              testCLISucceeded ["morph", "--locator=Q.x", "--partial", "--protocol=" ++ path, "--quiet"] []
            records <- readProtocol path
            lines records
              `shouldBe` [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                         , "<morph at=\"Φ.x\">"
                         , "  <formed meta=\"𝑒·0·1\" λ=\"L_number_nope\"/>"
                         , "  <unanswered λ=\"L_number_nope\" by=\"morph\">𝑒·0·1.foo</unanswered>"
                         , "</morph>"
                         ]

        it "closes the document even when the run fails" $
          withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
            hClose stream
            withStdin
              "[[ bytes ↦ ⟦ φ ↦ ∅ ⟧, number(φ) -> [[ times(^, x) -> [[ L> L_number_times ]], nope -> [[ ^ -> ?, L> L_number_nope ]] ]], @ -> 2.times(x -> 3).nope ]]"
              $ testCLIFailed ["dataize", symbolic, "--protocol=" ++ path] ["No entry of --symbolic answers"]
            records <- readProtocol path
            lines records
              `shouldBe` [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                         , "<dataize at=\"Φ\">"
                         , "  <boxed meta=\"𝑛·0·1\">Φ.φ</boxed>"
                         , "  <applied meta=\"𝑒·0·1\" of=\"Φ.bytes\"><datum attr=\"φ\">40-00-00-00-00-00-00-00</datum></applied>"
                         , "  <applied meta=\"𝑒·0·2\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·1</meta></applied>"
                         , "  <applied meta=\"𝑒·0·3\" of=\"Φ.bytes\"><datum attr=\"φ\">40-08-00-00-00-00-00-00</datum></applied>"
                         , "  <applied meta=\"𝑒·0·4\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·3</meta></applied>"
                         , "  <applied meta=\"𝑒·0·5\" of=\"𝑒·0·2.times\"><meta attr=\"x\">𝑒·0·4</meta></applied>"
                         , "  <applied meta=\"𝑒·0·6\" of=\"𝑒·0·5.nope\"><ref attr=\"ρ\">Φ</ref></applied>"
                         , "  <normalized meta=\"𝑛·0·2\" of=\"Φ.φ\">𝑒·0·6</normalized>"
                         , "  <morph at=\"𝑛·0·1\">"
                         , "    <normalized meta=\"𝑛·0·3\" of=\"Φ.number\">Φ.number</normalized>"
                         , "    <applied meta=\"𝑛·0·4\" by=\"morph\" at=\"𝑛·0·1\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·1</meta></applied>"
                         , "    <formed meta=\"𝑛·0·5\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·1</meta></formed>"
                         , "    <normalized meta=\"𝑛·0·6\" of=\"𝑛·0·5.times\">𝑛·0·4.times</normalized>"
                         , "    <applied meta=\"𝑛·0·7\" by=\"morph\" at=\"𝑛·0·1\" of=\"𝑛·0·4.times\"><meta attr=\"x\">𝑒·0·4</meta></applied>"
                         , "    <formed meta=\"𝑛·0·8\" of=\"𝑛·0·4.times\"><meta attr=\"x\">𝑒·0·4</meta></formed>"
                         , "    <evaluate λ=\"L_number_times\" by=\"morph\" at=\"𝑛·0·1\">"
                         , "      <dataize at=\"ξ.ρ\">"
                         , "        <morph at=\"ξ.ρ\">"
                         , "          <applied meta=\"𝑛·1·1\" by=\"morph\" at=\"ξ.ρ\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·1</meta></applied>"
                         , "          <formed meta=\"𝑛·1·2\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·1</meta></formed>"
                         , "          <morphed meta=\"𝑛·1·3\">𝑛·1·2</morphed>"
                         , "        </morph>"
                         , "        <boxed meta=\"𝑛·1·4\">𝑛·1·3.φ</boxed>"
                         , "        <applied meta=\"𝑒·1·1\" of=\"𝑒·0·1\"><meta attr=\"ρ\">𝑛·1·1</meta></applied>"
                         , "        <normalized meta=\"𝑛·1·5\" of=\"𝑛·1·4\">𝑒·1·1</normalized>"
                         , "        <morph at=\"𝑛·1·4\">"
                         , "          <normalized meta=\"𝑛·1·6\" of=\"Φ.bytes\">Φ.bytes</normalized>"
                         , "          <applied meta=\"𝑛·1·7\" by=\"morph\" at=\"𝑛·1·4\" of=\"Φ.bytes\"><datum attr=\"φ\">40-00-00-00-00-00-00-00</datum></applied>"
                         , "          <formed meta=\"𝑛·1·8\"><datum attr=\"φ\">40-00-00-00-00-00-00-00</datum></formed>"
                         , "          <morphed meta=\"𝑛·1·9\">𝑛·1·8</morphed>"
                         , "        </morph>"
                         , "        <boxed meta=\"𝑛·1·10\">𝑛·1·9.φ</boxed>"
                         , "        <normalized meta=\"𝑛·1·11\" of=\"𝑛·1·10\">40-00-00-00-00-00-00-00</normalized>"
                         , "        <dataized meta=\"𝛿·1·1\" number=\"2.0\">40-00-00-00-00-00-00-00</dataized>"
                         , "      </dataize>"
                         , "      <bound meta=\"𝛿1·1\">𝛿·1·1</bound>"
                         , "      <dataize at=\"ξ.x\">"
                         , "        <morph at=\"ξ.x\">"
                         , "          <applied meta=\"𝑛·1·12\" by=\"morph\" at=\"ξ.x\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·3</meta></applied>"
                         , "          <formed meta=\"𝑛·1·13\" of=\"Φ.number\"><meta attr=\"φ\">𝑒·0·3</meta></formed>"
                         , "          <morphed meta=\"𝑛·1·14\">𝑛·1·13</morphed>"
                         , "        </morph>"
                         , "        <boxed meta=\"𝑛·1·15\">𝑛·1·14.φ</boxed>"
                         , "        <applied meta=\"𝑒·1·2\" of=\"𝑒·0·3\"><meta attr=\"ρ\">𝑛·1·12</meta></applied>"
                         , "        <normalized meta=\"𝑛·1·16\" of=\"𝑛·1·15\">𝑒·1·2</normalized>"
                         , "        <morph at=\"𝑛·1·15\">"
                         , "          <applied meta=\"𝑛·1·17\" by=\"morph\" at=\"𝑛·1·15\" of=\"Φ.bytes\"><datum attr=\"φ\">40-08-00-00-00-00-00-00</datum></applied>"
                         , "          <formed meta=\"𝑛·1·18\"><datum attr=\"φ\">40-08-00-00-00-00-00-00</datum></formed>"
                         , "          <morphed meta=\"𝑛·1·19\">𝑛·1·18</morphed>"
                         , "        </morph>"
                         , "        <boxed meta=\"𝑛·1·20\">𝑛·1·19.φ</boxed>"
                         , "        <normalized meta=\"𝑛·1·21\" of=\"𝑛·1·20\">40-08-00-00-00-00-00-00</normalized>"
                         , "        <dataized meta=\"𝛿·1·2\" number=\"3.0\">40-08-00-00-00-00-00-00</dataized>"
                         , "      </dataize>"
                         , "      <bound meta=\"𝛿2·1\">𝛿·1·2</bound>"
                         , "      <minted symbol=\"𝜎1\">40-00-00-00-00-00-00-00 40-08-00-00-00-00-00-00</minted>"
                         , "      <applied meta=\"𝑒·1·3\" of=\"Φ.number\"><symbol attr=\"φ\">𝜎1</symbol></applied>"
                         , "      <built meta=\"𝑛·1·22\">𝑒·1·3</built>"
                         , "      <morph at=\"𝑛·1·22\">"
                         , "        <applied meta=\"𝑛·1·23\" by=\"morph\" at=\"𝑛·1·22\" of=\"Φ.number\"><symbol attr=\"φ\">𝜎1</symbol></applied>"
                         , "        <formed meta=\"𝑛·1·24\" of=\"Φ.number\"><symbol attr=\"φ\">𝜎1</symbol></formed>"
                         , "        <morphed meta=\"𝑛·1·25\">𝑛·1·24</morphed>"
                         , "      </morph>"
                         , "      <answered meta=\"𝑛·1·26\">𝑛·1·25</answered>"
                         , "      <evaluated meta=\"𝑛·1·27\" of=\"𝑛·0·8\">𝑛·1·26</evaluated>"
                         , "    </evaluate>"
                         , "    <normalized meta=\"𝑛·0·9\" of=\"𝑛·1·27.nope\">𝑛·1·23.nope</normalized>"
                         , "    <morphed meta=\"𝑛·0·10\">𝑛·1·23.nope</morphed>"
                         , "  </morph>"
                         , "  <unanswered λ=\"L_number_nope\" by=\"dataize\">𝑛·1·23.nope</unanswered>"
                         , "</dataize>"
                         ]

        it "writes the terminator as the term a meta was bound to" $
          withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
            hClose stream
            withLambdasOf (T.pack "- λ: L_pick\n  morph:\n    𝑛1: ξ.absent\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n") $ \picks ->
              withStdin "[[ x -> [[ here -> [[ ]], L> L_pick ]].foo ]]" $
                testCLISucceeded
                  ["morph", "--symbolic=" ++ picks, "--locator=Q.x", "--protocol=" ++ path, "--quiet", "--hide-rho"]
                  []
            records <- readProtocol path
            lines records
              `shouldBe` [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                         , "<morph at=\"Φ.x\">"
                         , "  <evaluate λ=\"L_pick\" by=\"morph\" at=\"Φ.x\">"
                         , "    <morph at=\"ξ.absent\">"
                         , "      <morphed meta=\"𝑛·1·1\">⊥</morphed>"
                         , "    </morph>"
                         , "    <bound meta=\"𝑛1·1\">⊥</bound>"
                         , "    <minted symbol=\"𝜎1\"/>"
                         , "    <built meta=\"𝑛·1·2\">𝜎1</built>"
                         , "    <morph at=\"𝑛·1·2\">"
                         , "      <morphed meta=\"𝑛·1·3\">𝜎1</morphed>"
                         , "    </morph>"
                         , "    <answered meta=\"𝑛·1·4\">𝜎1</answered>"
                         , "    <formed meta=\"𝑒·1·1\"/>"
                         , "    <formed meta=\"𝑒·1·2\" λ=\"L_pick\"><meta attr=\"here\">𝑒·1·1</meta></formed>"
                         , "    <evaluated meta=\"𝑛·1·5\" of=\"𝑒·1·2\">𝜎1</evaluated>"
                         , "  </evaluate>"
                         , "  <opaque symbol=\"𝜎2\" of=\"𝜎1.foo\"/>"
                         , "  <morphed meta=\"𝑛·0·1\">𝜎2</morphed>"
                         , "</morph>"
                         ]

      it "writes XML into a file named .txt" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withStdin "[[ D> 01- ]]" $
            testCLISucceeded ["dataize", "--protocol=" ++ path, "--quiet"] []
          records <- readUtf8 path
          records `shouldSatisfy` isPrefixOf "<?xml"

    describe "--minutes" $ do
      let sum' =
            "[[ bytes ↦ ⟦ φ ↦ ∅ ⟧, number(φ) -> [[ plus(^, x) -> [[ L> L_number_plus ]] ]], @ -> 5.plus(x -> 6) ]]"
      it "writes the indented text into a file named .xml" $
        withTempFile "minutesXXXXXX.xml" $ \(path, stream) -> do
          hClose stream
          withStdin "[[ D> 01- ]]" $
            testCLISucceeded ["dataize", "--minutes=" ++ path, "--quiet"] []
          records <- readProtocol path
          records `shouldBe` "𝔻(Φ):\n  𝛿·0·1 ≔ 01-\n"

      it "writes the same text beside --protocol as alone" $
        withTempFile "minutesXXXXXX.txt" $ \(alone, one) ->
          withTempFile "minutesXXXXXX.txt" $ \(beside, two) ->
            withTempFile "protocolXXXXXX.xml" $ \(xml, three) -> do
              mapM_ hClose [one, two, three]
              withStdin sum' $
                testCLISucceeded ["dataize", symbolic, "--minutes=" ++ alone, "--quiet", "--sweet", "--hide-rho"] []
              withStdin sum' $
                testCLISucceeded
                  [ "dataize"
                  , symbolic
                  , "--protocol=" ++ xml
                  , "--minutes=" ++ beside
                  , "--quiet"
                  , "--sweet"
                  , "--hide-rho"
                  ]
                  []
              first <- readProtocol alone
              second <- readProtocol beside
              second `shouldBe` first

      it "writes the same XML beside --minutes as alone" $
        withTempFile "protocolXXXXXX.xml" $ \(alone, one) ->
          withTempFile "protocolXXXXXX.xml" $ \(beside, two) ->
            withTempFile "minutesXXXXXX.txt" $ \(text, three) -> do
              mapM_ hClose [one, two, three]
              withStdin sum' $
                testCLISucceeded
                  ["dataize", symbolic, "--protocol=" ++ alone, "--quiet", "--sweet", "--hide-rho"]
                  []
              withStdin sum' $
                testCLISucceeded
                  [ "dataize"
                  , symbolic
                  , "--protocol=" ++ beside
                  , "--minutes=" ++ text
                  , "--quiet"
                  , "--sweet"
                  , "--hide-rho"
                  ]
                  []
              first <- readProtocol alone
              second <- readProtocol beside
              second `shouldBe` first

      it "abridges the text without --protocol" $
        withTempFile "minutesXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withStdin "[[ D> 01- ]]" $
            testCLISucceeded ["dataize", "--minutes=" ++ path, "--abridged", "--quiet"] []
          records <- readProtocol path
          records `shouldBe` "𝔻(Φ):\n  𝛿·0·1 ≔ 01-\n"

    describe "--partial" $ do
      let stuck =
            "[[ bytes ↦ ⟦ φ ↦ ∅ ⟧, number(φ) -> [[ times(^, x) -> [[ L> L_number_times ]], nope -> [[ ^ -> ?, L> L_number_nope ]] ]], @ -> 2.times(x -> 3).nope ]]"
          dispatched = "[[ foo -> [[ bar -> [[ ^ -> ?, L> L_number_nope ]] ]], @ -> Q.foo.bar ]]"
          wrapped = "[[ app -> [[ foo -> [[ bar -> [[ ^ -> ?, L> L_number_nope ]] ]], @ -> Q.app.foo.bar ]] ]]"
      it "fails on a λ function that cannot fire without the flag" $
        withStdin stuck $
          testCLIFailed
            ["dataize", symbolic, "--sweet", "--hide-rho"]
            ["No entry of --symbolic answers the λ function 'L_number_nope'"]

      it "prints the residue with the stuck application intact and exits successfully" $
        withStdin stuck $
          testCLISucceeded
            ["dataize", symbolic, "--partial", "--sweet", "--hide-rho"]
            ["L_number_nope:λ"]

      it "keeps what was evaluated before the stuck site in the residue" $
        withStdin stuck $
          testCLISucceeded
            ["dataize", symbolic, "--partial", "--sweet"]
            ["φ ↦ 𝜎1:λ"]

      it "records every firing before the stuck site in --protocol" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withStdin stuck $
            testCLISucceeded
              ["dataize", symbolic, "--partial", "--minutes=" ++ path, "--quiet", "--sweet", "--hide-rho"]
              []
          records <- readProtocol path
          lines records
            `shouldBe` [ "𝔻(Φ):"
                       , "  boxed 𝑛·0·1 ≔ Φ.φ"
                       , "  normalized 𝑛·0·2 ≔ 2.0.times( x ↦ 3.0 ).nope  # Φ.φ"
                       , "  𝕄(𝑛·0·1):"
                       , "    normalized 𝑛·0·3 ≔ ⟦ φ ↦ ∅, times(x) ↦ L_number_times:λ, nope ↦ L_number_nope:λ ⟧  # Φ.number"
                       , "    𝑛·0·4 ≔ 2.0"
                       , "    𝑛·0·5 ≔ ⟦ times(x) ↦ L_number_times:λ, nope ↦ L_number_nope:λ, φ ↦ Φ.bytes( φ ↦ 40-00-00-00-00-00-00-00:Δ ) ⟧"
                       , "    normalized 𝑛·0·6 ≔ ⟦ x ↦ ∅, λ ⤍ L_number_times ⟧  # 𝑛·0·5.times"
                       , "    𝑛·0·7 ≔ 𝑛·0·4.times( x ↦ 3.0 )"
                       , "    𝑛·0·8 ≔ ⟦ λ ⤍ L_number_times, x ↦ 3.0 ⟧"
                       , "    𝔼(L_number_times):"
                       , "      𝔻(ξ.ρ):"
                       , "        𝕄(ξ.ρ):"
                       , "          𝑛·1·1 ≔ 2.0"
                       , "          𝑛·1·2 ≔ ⟦ times(x) ↦ L_number_times:λ, nope ↦ L_number_nope:λ, φ ↦ Φ.bytes( φ ↦ 40-00-00-00-00-00-00-00:Δ ) ⟧"
                       , "          morphed 𝑛·1·3 ≔ 𝑛·1·2"
                       , "        boxed 𝑛·1·4 ≔ 𝑛·1·3.φ"
                       , "        normalized 𝑛·1·5 ≔ Φ.bytes( φ ↦ 40-00-00-00-00-00-00-00:Δ )  # 𝑛·1·4"
                       , "        𝕄(𝑛·1·4):"
                       , "          normalized 𝑛·1·6 ≔ ∅:φ  # Φ.bytes"
                       , "          𝑛·1·7 ≔ Φ.bytes( φ ↦ 40-00-00-00-00-00-00-00:Δ )"
                       , "          𝑛·1·8 ≔ 40-00-00-00-00-00-00-00:Δ:φ"
                       , "          morphed 𝑛·1·9 ≔ 𝑛·1·8"
                       , "        boxed 𝑛·1·10 ≔ 𝑛·1·9.φ"
                       , "        normalized 𝑛·1·11 ≔ 40-00-00-00-00-00-00-00:Δ  # 𝑛·1·10"
                       , "        𝛿·1·1 ≔ 40-00-00-00-00-00-00-00  # 2.0"
                       , "      𝛿1·1 ≔ 𝛿·1·1  # 𝔻(ξ.ρ)"
                       , "      𝔻(ξ.x):"
                       , "        𝕄(ξ.x):"
                       , "          𝑛·1·12 ≔ 3.0"
                       , "          𝑛·1·13 ≔ ⟦ times(x) ↦ L_number_times:λ, nope ↦ L_number_nope:λ, φ ↦ Φ.bytes( φ ↦ 40-08-00-00-00-00-00-00:Δ ) ⟧"
                       , "          morphed 𝑛·1·14 ≔ 𝑛·1·13"
                       , "        boxed 𝑛·1·15 ≔ 𝑛·1·14.φ"
                       , "        normalized 𝑛·1·16 ≔ Φ.bytes( φ ↦ 40-08-00-00-00-00-00-00:Δ )  # 𝑛·1·15"
                       , "        𝕄(𝑛·1·15):"
                       , "          𝑛·1·17 ≔ Φ.bytes( φ ↦ 40-08-00-00-00-00-00-00:Δ )"
                       , "          𝑛·1·18 ≔ 40-08-00-00-00-00-00-00:Δ:φ"
                       , "          morphed 𝑛·1·19 ≔ 𝑛·1·18"
                       , "        boxed 𝑛·1·20 ≔ 𝑛·1·19.φ"
                       , "        normalized 𝑛·1·21 ≔ 40-08-00-00-00-00-00-00:Δ  # 𝑛·1·20"
                       , "        𝛿·1·2 ≔ 40-08-00-00-00-00-00-00  # 3.0"
                       , "      𝛿2·1 ≔ 𝛿·1·2  # 𝔻(ξ.x)"
                       , "      𝑛·1·22 ≔ Φ.number( φ ↦ 𝜎1:λ )  # 𝑛 of L_number_times"
                       , "      𝕄(𝑛·1·22):"
                       , "        𝑛·1·23 ≔ Φ.number( φ ↦ 𝜎1:λ )"
                       , "        𝑛·1·24 ≔ ⟦ times(x) ↦ L_number_times:λ, nope ↦ L_number_nope:λ, φ ↦ 𝜎1:λ ⟧"
                       , "        morphed 𝑛·1·25 ≔ 𝑛·1·24"
                       , "      𝑛·1·26 ≔ 𝑛·1·25  # 𝕄(𝑛·1·22)"
                       , "      evaluated 𝑛·1·27 ≔ 𝑛·1·26  # 𝑛·0·8"
                       , "    normalized 𝑛·0·9 ≔ L_number_nope:λ  # 𝑛·1·27.nope"
                       , "    morphed 𝑛·0·10 ≔ L_number_nope:λ"
                       , "  unanswered L_number_nope  # 𝔻(L_number_nope:λ)"
                       ]

      it "still prints bytes when nothing gets stuck"
        $ withStdin
          "[[ bytes ↦ ⟦ φ ↦ ∅ ⟧, number(φ) -> [[ plus(^, x) -> [[ L> L_number_plus ]] ]], @ -> 5.plus(x -> 6) ]]"
        $ testCLISucceeded ["dataize", symbolic, "--partial"] ["40-45-00-00-00-00-00-00"]

      it "prints the residual at --locator as XMIR, with ρ hidden" $
        withStdin wrapped $
          testCLISucceeded
            ["dataize", symbolic, "--partial", "--locator=Q.app", "--output=xmir", "--hide-rho"]
            ["<o name=\"λ\">L_number_nope</o>"]

      it "prints the residual at --locator, not the whole program" $
        withStdin wrapped $ do
          (out, _) <-
            withStdout (runCLI ["dataize", symbolic, "--partial", "--locator=Q.app", "--hide-rho", "--flat"])
          lines out `shouldBe` ["⟦ λ ⤍ L_number_nope ⟧"]

      it "prints a residual of several top bindings as XMIR" $
        withStdin dispatched $
          testCLISucceeded
            ["dataize", symbolic, "--partial", "--output=xmir"]
            ["<o base=\"Φ.foo\" name=\"ρ\"/>", "<o name=\"λ\">L_number_nope</o>"]

      it "prints the chain of steps ending in the residue with --sequence" $
        withStdin stuck $
          testCLISucceeded
            ["dataize", symbolic, "--partial", "--sequence", "--sweet", "--hide-rho", "--flat"]
            ["2.0.times( x ↦ 3.0 ).nope", "L_number_nope:λ"]

      it "prints the terminator ⊥ the object reduces to as the residue" $
        withStdin "[[ ]]" $
          testCLISucceeded ["dataize", "--partial"] ["⊥"]

      describe "--focus under --locator" $ do
        it "finds the same object for the steps and for the answer when --locator has no matching child" $
          withStdin "⟦ t ↦ ⟦ λ ⤍ L_nope ⟧, a ↦ ⟦ Δ ⤍ 02- ⟧ ⟧" $
            testCLISucceeded
              ["dataize", "--partial", "--locator=Q.t", "--focus=Q.a", "--flat"]
              ["⟦ Δ ⤍ 02- ⟧"]
        it
          "finds the same object for the steps and for the answer even when --locator also binds that attribute"
          $ withStdin "⟦ t ↦ ⟦ a ↦ ⟦ Δ ⤍ 01- ⟧, λ ⤍ L_nope ⟧, a ↦ ⟦ Δ ⤍ 02- ⟧ ⟧"
          $ do
            (out, _) <-
              withStdout (runCLI ["dataize", "--partial", "--locator=Q.t", "--focus=Q.a", "--flat", "--sequence"])
            filter (not . null) (lines out) `shouldSatisfy` (not . null)
            filter (not . null) (lines out) `shouldSatisfy` all (== "⟦ Δ ⤍ 02- ⟧")
        it "prints the residual when --focus names the object at --locator" $
          withStdin "⟦ t ↦ ⟦ λ ⤍ L_nope ⟧, a ↦ ⟦ Δ ⤍ 02- ⟧ ⟧" $
            testCLISucceeded
              ["dataize", "--partial", "--locator=Q.t", "--focus=Q.t", "--flat"]
              ["⟦ λ ⤍ L_nope ⟧"]
        it "respects --hide together with --focus and --locator" $
          withStdin "⟦ t ↦ ⟦ λ ⤍ L_nope ⟧, a ↦ ⟦ x ↦ ⟦ Δ ⤍ 01- ⟧, y ↦ ⟦ Δ ⤍ 02- ⟧ ⟧ ⟧" $
            testCLISucceeded
              ["dataize", "--partial", "--locator=Q.t", "--focus=Q.a", "--hide=Q.a.x", "--flat"]
              ["⟦ y ↦ ⟦ Δ ⤍ 02- ⟧ ⟧"]
        it "fails on a --focus it cannot find before it prints any step" $
          withStdin "⟦ t ↦ ⟦ λ ⤍ L_nope ⟧ ⟧" $ do
            (out, _) <-
              withStdout
                ( try (runCLI ["dataize", "--partial", "--locator=Q.t", "--focus=Q.nope", "--flat", "--sequence"]) ::
                    IO (Either ExitCode ())
                )
            out `shouldNotContain` "⟦ λ ⤍"
        it "prints the answer at --focus in LaTeX format under --locator" $
          withStdin "⟦ t ↦ ⟦ λ ⤍ L_nope ⟧, a ↦ ⟦ Δ ⤍ 02- ⟧ ⟧" $
            testCLISucceeded
              ["dataize", "--partial", "--locator=Q.t", "--focus=Q.a", "--flat", "--output=latex"]
              ["\\begin{phiquation}", "[[ D> |02-| ]]{.}", "\\end{phiquation}"]

    describe "--symbolic" $ do
      let sum' =
            "[[ bytes ↦ ⟦ φ ↦ ∅ ⟧, number(φ) -> [[ plus(^, x) -> [[ L> L_number_plus ]] ]], @ -> 5.plus(x -> 6) ]]"
      it "fires the λ function an entry of the file answers" $
        withStdin sum' $
          testCLISucceeded ["dataize", symbolic] ["40-45-00-00-00-00-00-00"]

      it "reports the progress of the run with --log-level=INFO" $
        withStdin sum' $
          testCLISucceeded ["dataize", symbolic, "--log-level=INFO", "--quiet"] ["[INFO]: Started "]

      it "gets stuck on every λ function when it is not given" $
        withStdin sum' $
          testCLIFailed ["dataize"] ["No entry of --symbolic answers the λ function 'L_number_plus'"]

      it "fails when the file is not there" $
        withStdin sum' $
          testCLIFailed ["dataize", "--symbolic=no-such-file.yaml"] ["no-such-file.yaml"]

      it "fails on a file that carries no entries at all, before dataizing anything" $
        withTempFileContent "symbolicXXXXXX.yaml" "nope: true\n" $ \path ->
          withStdin sum' $
            testCLIFailed ["dataize", "--symbolic=" ++ path] ["cannot be read"]

    describe "a join on a condition nobody decided" $ do
      let joining =
            T.pack "- λ: L_fork\n  dataize:\n    𝛿1: $.c\n  join:\n    on: 𝛿1\n    left: $.a\n    right: $.b\n"
          dataized :: String -> IO String
          dataized program =
            withLambdasOf joining $ \joins ->
              withStdin program $
                fst <$> withStdout (runCLI ["dataize", "--symbolic=" ++ joins, "--locator=Q.y"])
      it "gets stuck on two sides that do not join, instead of splitting the run" $
        withLambdasOf joining $ \joins ->
          withStdin "⟦ y ↦ ⟦ c ↦ ⟦ λ ⤍ 𝜎1 ⟧, a ↦ ⟦ Δ ⤍ 01- ⟧, b ↦ ⟦ Δ ⤍ 02- ⟧, λ ⤍ L_fork ⟧ ⟧" $
            testCLIFailed
              ["dataize", "--symbolic=" ++ joins, "--locator=Q.y"]
              ["No entry of --symbolic answers the λ function 'L_fork'"]

      it "gets stuck on a side whose morph got stuck" $
        withLambdasOf joining $ \joins ->
          withStdin "⟦ y ↦ ⟦ c ↦ ⟦ λ ⤍ 𝜎1 ⟧, a ↦ ⟦ Δ ⤍ 05- ⟧, b ↦ ⟦ λ ⤍ L_none ⟧.x, λ ⤍ L_fork ⟧ ⟧" $
            testCLIFailed
              ["dataize", "--symbolic=" ++ joins, "--locator=Q.y"]
              ["No entry of --symbolic answers the λ function 'L_none'"]

      it "dataizes two sides that come to the same term" $ do
        printed <- dataized "⟦ y ↦ ⟦ c ↦ ⟦ λ ⤍ 𝜎1 ⟧, a ↦ ⟦ Δ ⤍ 07- ⟧, b ↦ ⟦ Δ ⤍ 07- ⟧, λ ⤍ L_fork ⟧ ⟧"
        lines printed `shouldBe` ["07-"]

      it "dataizes two sides that differ only in their symbols" $ do
        printed <-
          dataized "⟦ y ↦ ⟦ c ↦ ⟦ λ ⤍ 𝜎1 ⟧, a ↦ ⟦ φ ↦ ⟦ λ ⤍ 𝜎2 ⟧ ⟧, b ↦ ⟦ φ ↦ ⟦ λ ⤍ 𝜎3 ⟧ ⟧, λ ⤍ L_fork ⟧ ⟧"
        length (lines printed) `shouldBe` 1

      it "dataizes a side and ⊥ into the symbol the join minted for both" $ do
        printed <- dataized "⟦ y ↦ ⟦ c ↦ ⟦ λ ⤍ 𝜎1 ⟧, a ↦ ⟦ λ ⤍ 𝜎2 ⟧, b ↦ ⊥, λ ⤍ L_fork ⟧ ⟧"
        lines printed `shouldBe` ["40-45-00-00-00-00-00-00"]

      it "writes the symbol a join minted for a side and ⊥ beside a symbol standing for ⊥" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withLambdasOf joining $ \joins ->
            withStdin "⟦ y ↦ ⟦ c ↦ ⟦ λ ⤍ 𝜎1 ⟧, a ↦ ⟦ λ ⤍ 𝜎2 ⟧, b ↦ ⊥, λ ⤍ L_fork ⟧ ⟧" $
              testCLISucceeded
                [ "dataize"
                , "--symbolic=" ++ joins
                , "--locator=Q.y"
                , "--minutes=" ++ path
                , "--quiet"
                , "--sweet"
                , "--hide-rho"
                ]
                []
          records <- readProtocol path
          lines records `shouldContain` ["    joined 𝜎4 ≔ 𝛿1·1 ? 𝜎2 : 𝜎3  # where 𝜎3 is ⊥"]

    describe "--inside" $ do
      let universe =
            "[[ bytes ↦ ⟦ φ ↦ ∅ ⟧, number(φ) -> [[ plus(^, x) -> [[ L> L_number_plus ]] ]], @ -> [[ D> 01- ]] ]]"
      it "dataizes an expression the input does not contain" $
        withStdin universe $
          testCLISucceeded ["dataize", symbolic, "--inside=5.plus( x -> 6 )"] ["40-45-00-00-00-00-00-00"]

      it "normalizes what it is handed before dataizing it" $
        withStdin universe $
          testCLISucceeded ["dataize", "--inside=[[ x -> [[ D> 2A- ]] ]].x"] ["2A-"]

      it "hides an object of the universe from the answer it morphs inside it" $
        withStdin universe $
          testCLISucceeded
            ["morph", "--inside=[[ x -> [[ D> 2A- ]] ]].x", "--hide=Q.bytes", "--flat", "--hide-rho"]
            ["⟦ Δ ⤍ 2A- ⟧"]

      it "morphs inside the universe just as it dataizes inside it" $
        withStdin universe $
          testCLISucceeded
            ["morph", symbolic, "--inside=5.plus( x ↦ 6 )", "--sweet", "--hide-rho", "--flat"]
            ["⟦ λ ⤍ L_number_plus, x ↦ 6.0 ⟧"]

      it "opens the text protocol before the objects it made while aiming" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withStdin universe $
            testCLISucceeded
              [ "morph"
              , symbolic
              , "--inside=5.plus( x -> 6 )"
              , "--minutes=" ++ path
              , "--sweet"
              , "--hide-rho"
              , "--quiet"
              ]
              []
          records <- readProtocol path
          takeWhile (/= '(') (concat (take 1 (lines records))) `shouldBe` "𝕄"

      it "opens the XML protocol before the objects it made while aiming" $
        withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
          hClose stream
          withStdin universe $
            testCLISucceeded
              [ "dataize"
              , symbolic
              , "--inside=5.plus( x -> 6 )"
              , "--protocol=" ++ path
              , "--sweet"
              , "--hide-rho"
              , "--quiet"
              ]
              []
          records <- readProtocol path
          take 1 (lines records) `shouldBe` ["<?xml version=\"1.0\" encoding=\"UTF-8\"?>"]

      it "sites what it made while aiming at the place it put the expression at" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withStdin universe $
            testCLISucceeded
              [ "dataize"
              , "--inside=[[ x -> ? ]]( x -> [[ D> 2A- ]] ).x"
              , "--minutes=" ++ path
              , "--sweet"
              , "--quiet"
              ]
              []
          records <- readProtocol path
          take 2 (lines records) `shouldBe` ["𝔻(Φ.a🌵0):", "  𝑛·0·1 ≔ ∅:x( x ↦ 2A-:Δ )"]

      it "opens a single morph block in the text protocol it aims inside" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withStdin "⟦ app ↦ ⟦ x ↦ ∅, φ ↦ ξ.x ⟧ ⟧" $
            testCLISucceeded
              [ "morph"
              , "--inside=Φ.app( x ↦ ⟦ Δ ⤍ 02- ⟧ )"
              , "--minutes=" ++ path
              , "--sweet"
              , "--hide-rho"
              , "--quiet"
              ]
              []
          records <- readProtocol path
          length (filter ("𝕄(Φ.a🌵0):" `isInfixOf`) (lines records)) `shouldBe` 1
          take 2 (drop 1 (lines records))
            `shouldBe` ["  remembered 𝑛·0·1 ≡ Φ.app  # ⟦ x ↦ ∅, φ ↦ x ⟧", "  𝑛·0·2 ≔ Φ.app( x ↦ 02-:Δ )"]

      it "opens a single dataize element in the XML protocol it aims inside" $
        withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
          hClose stream
          withStdin "⟦ app ↦ ⟦ x ↦ ∅, φ ↦ ξ.x ⟧ ⟧" $
            testCLISucceeded
              ["dataize", "--inside=⟦ Δ ⤍ 02- ⟧", "--protocol=" ++ path, "--sweet", "--hide-rho", "--quiet"]
              []
          records <- readProtocol path
          length (filter (isInfixOf "<dataize at=\"Φ.a🌵0\">") (lines records)) `shouldBe` 1

      it "keeps opening the block of a judgment nested in the universe it aims inside" $
        withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
          hClose stream
          withStdin universe $
            testCLISucceeded
              [ "dataize"
              , symbolic
              , "--inside=5.plus( x -> 6 )"
              , "--minutes=" ++ path
              , "--sweet"
              , "--hide-rho"
              , "--quiet"
              ]
              []
          records <- readProtocol path
          take 3 (lines records)
            `shouldBe` [ "𝔻(Φ.a🌵0):"
                       , "  𝕄(Φ.a🌵0):"
                       , "    normalized 𝑛·0·1 ≔ ⟦ φ ↦ ∅, plus(x) ↦ L_number_plus:λ ⟧  # Φ.number"
                       ]

      it "opens a single morph element in the XML protocol it aims inside" $
        withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
          hClose stream
          withStdin "⟦ app ↦ ⟦ x ↦ ∅, φ ↦ ξ.x ⟧ ⟧" $
            testCLISucceeded
              [ "morph"
              , "--inside=Φ.app( x ↦ ⟦ Δ ⤍ 02- ⟧ )"
              , "--protocol=" ++ path
              , "--sweet"
              , "--hide-rho"
              , "--quiet"
              ]
              []
          records <- readProtocol path
          length (filter (isInfixOf "<morph at=\"Φ.a🌵0\">") (lines records)) `shouldBe` 1

      it "cannot be used together with --locator" $
        withStdin universe $
          testCLIFailed
            ["dataize", "--inside=Q.@", "--locator=Q.@"]
            ["--inside and --locator cannot be used together"]

      it "accepts --locator=Φ with --inside, since Φ and Q both name the root" $
        withStdin universe $
          testCLISucceeded ["dataize", "--inside=[[ x -> [[ D> 2A- ]] ]].x", "--locator=Φ"] ["2A-"]

      it "accepts --locator=Φ with morph --inside, since Φ and Q both name the root" $
        withStdin universe $
          testCLISucceeded
            ["morph", symbolic, "--inside=5.plus( x ↦ 6 )", "--locator=Φ", "--sweet", "--hide-rho", "--flat"]
            ["⟦ λ ⤍ L_number_plus, x ↦ 6.0 ⟧"]

      it "fails when the input expression is not a formation" $
        withStdin "Q.x" $
          testCLIFailed
            ["dataize", "--inside=Q.x"]
            ["--inside requires the input expression to be a formation"]

    describe "fails" $ do
      it "with --output != latex and --nonumber" $
        withStdin "" $
          testCLIFailed
            ["dataize", "--nonumber", "--output=xmir"]
            ["The --nonumber option can stay together with --output=latex only"]

      it "with --omit-listing and --output != xmir" $
        withStdin "" $
          testCLIFailed
            ["dataize", "--omit-listing", "--output=phi"]
            ["The --omit-listing option can be used only with --output=xmir"]

      it "with --omit-comments and --output != xmir" $
        withStdin "" $
          testCLIFailed
            ["dataize", "--omit-comments", "--output=phi"]
            ["The --omit-comments option can be used only with --output=xmir"]

      it "with --omit-listing and --output = latex" $
        withStdin "" $
          testCLIFailed
            ["dataize", "--omit-listing", "--output=latex"]
            ["The --omit-listing option can be used only with --output=xmir"]

      it "with --omit-comments and --output = latex" $
        withStdin "" $
          testCLIFailed
            ["dataize", "--omit-comments", "--output=latex"]
            ["The --omit-comments option can be used only with --output=xmir"]

      it "with --expression and --output != latex" $
        withStdin "" $
          testCLIFailed
            ["dataize", "--expression=foo", "--output=phi"]
            ["--expression option can stay together with --output=latex only"]

      it "with --label and --output != latex" $
        withStdin "" $
          testCLIFailed
            ["dataize", "--label=foo", "--output=phi"]
            ["--label option can stay together with --output=latex only"]

      it "with wrong --hide option" $
        withStdin "" $
          testCLIFailed
            ["dataize", "--hide=Q.x(k -> Q.y)"]
            ["[ERROR]: Invalid set of arguments: Only dispatch expression", "but given: Φ.x( k ↦ Φ.y )"]

      it "with wrong --show option" $
        withStdin "" $
          testCLIFailed
            ["dataize", "--show=Q.x(k -> Q.y)"]
            ["[ERROR]:", "Only dispatch expression started with Φ (or Q) can be used in --show"]

      it "with wrong --locator option" $
        withStdin "" $
          testCLIFailed
            ["dataize", "--locator=Q.x(k -> Q.y)"]
            ["[ERROR]:", "Only dispatch expression started with Φ (or Q) can be used in --locator"]

      it "with wrong --focus option" $
        withStdin "" $
          testCLIFailed
            ["dataize", "--focus=Q.x(k -> Q.y)"]
            ["[ERROR]:", "Only dispatch expression started with Φ (or Q) can be used in --focus"]

      it "with wrong --locator option written through ξ, keeping ξ in the error" $
        withStdin "" $
          testCLIFailed
            ["dataize", "--locator=ξ.x"]
            ["[ERROR]:", "but given: ξ.x"]

    it "accepts --depth-sensitive" $
      withStdin "[[ D> 01- ]]" $
        testCLISucceeded ["dataize", "--depth-sensitive"] ["01-"]

    it "finishes exactly on --max-cycles without reporting the limit" $
      withStdin "⟦ φ ↦ ⟦ Δ ⤍ 01- ⟧ ⟧" $
        testCLISucceeded ["dataize", "--max-cycles=1"] ["01-"]

    it "reports --max-cycles exceeded when a rule still applies at the limit" $
      withStdin "[[ @ -> $.f(y -> [[ ]]), f -> [[ D> 00-, y -> ? ]] ]]" $
        testCLIFailed
          ["dataize", "--max-cycles=1"]
          ["[ERROR]: Normalization did not finish before reaching the limit of cycles: --max-cycles=1"]

  describe "morph" $ do
    let chained =
          "[[ bytes ↦ ⟦ φ ↦ ∅ ⟧, number(φ) -> [[ plus(^, x) -> [[ L> L_number_plus ]] ]], @ -> 5.plus(x -> 6).plus(x -> 7) ]]"
    it "prints help" $
      testCLISucceeded ["morph", "--help"] ["Morph the 𝜑-expression"]

    it "hands the top formation back untouched under the default locator" $
      withStdin "[[ D> 01- ]]" $
        testCLISucceeded ["morph", "--flat", "--hide-rho"] ["⟦ Δ ⤍ 01- ⟧"]

    it "stops at the bare saturated λ-formation" $
      withStdin chained $
        testCLISucceeded
          ["morph", symbolic, "--locator=Q.@", "--sweet", "--hide-rho", "--flat"]
          ["⟦ λ ⤍ L_number_plus, x ↦ 7.0 ⟧"]

    it "leaves to dataize the firing that takes the same term to bytes" $
      withStdin chained $
        testCLISucceeded ["dataize", symbolic] ["40-45-00-00-00-00-00-00"]

    it "morphs the subterm --locator aims at" $
      withStdin "[[ ex -> Q.x, x -> [[ D> 42- ]] ]]" $
        testCLISucceeded ["morph", "--locator=Q.ex", "--flat", "--hide-rho"] ["⟦ Δ ⤍ 42- ⟧"]

    it "canonizes the answer it prints" $
      withStdin "[[ x -> [[ L> Foo ]], y -> [[ L> Bar ]] ]]" $
        testCLISucceeded ["morph", "--canonize", "--flat", "--sweet"] ["⟦ x ↦ Fn1:λ, y ↦ Fn2:λ ⟧"]

    it "hides a binding of the answer it prints" $
      withStdin "[[ x -> [[ L> Foo ]], y -> [[ L> Bar ]] ]]" $
        testCLISucceeded ["morph", "--hide=Q.x", "--flat", "--sweet"] ["Bar:λ:y"]

    it "shows only one binding of the answer it prints" $
      withStdin "[[ x -> [[ L> Foo ]], y -> [[ L> Bar ]] ]]" $
        testCLISucceeded ["morph", "--show=Q.x", "--flat", "--sweet"] ["Foo:λ:x"]

    it "hides an object outside the answer --locator aims at" $
      withStdin "[[ t -> [[ a -> [[ D> 01- ]], b -> [[ D> 02- ]] ]], o -> [[ D> 03- ]] ]]" $
        testCLISucceeded
          ["morph", "--locator=Q.t", "--hide=Q.o", "--flat", "--hide-rho"]
          ["⟦ a ↦ ⟦ Δ ⤍ 01- ⟧, b ↦ ⟦ Δ ⤍ 02- ⟧ ⟧"]

    it "hides a binding of the answer --locator aims at" $
      withStdin "[[ t -> [[ a -> [[ D> 01- ]], b -> [[ D> 02- ]] ]], o -> [[ D> 03- ]] ]]" $
        testCLISucceeded
          ["morph", "--locator=Q.t", "--hide=Q.t.a", "--flat", "--hide-rho"]
          ["⟦ b ↦ ⟦ Δ ⤍ 02- ⟧ ⟧"]

    it "shows only one binding of the answer --locator aims at" $
      withStdin "[[ t -> [[ a -> [[ D> 01- ]], b -> [[ D> 02- ]] ]], o -> [[ D> 03- ]] ]]" $
        testCLISucceeded
          ["morph", "--locator=Q.t", "--show=Q.t.b", "--flat", "--hide-rho"]
          ["⟦ b ↦ ⟦ Δ ⤍ 02- ⟧ ⟧"]

    it "prints ⊥ instead of failing the run" $
      withStdin "[[ x -> $ ]]" $
        testCLISucceeded ["morph", "--locator=Q.x"] ["⊥"]

    it "fails to dataize what it morphs to ⊥" $
      withStdin "[[ x -> $ ]]" $
        testCLIFailed ["dataize", "--locator=Q.x"] ["terminator ⊥"]

    it "prints the chain of morphing steps with --sequence" $
      withStdin chained $
        testCLISucceeded
          ["morph", symbolic, "--locator=Q.@", "--sequence", "--headers", "--sweet", "--hide-rho", "--flat"]
          [ "Rule 'ma'"
          , "Rule 'copy'"
          , "Rule 'mf'"
          , "⟦ λ ⤍ L_number_plus, x ↦ 7.0 ⟧"
          ]

    it "writes every step of a LaTeX --sequence with the arrow of its judgment" $
      withStdin "[[ q -> [[ ]], k -> Q.q ]]" $
        testCLISucceeded
          ["morph", "--locator=Q.k", "--sequence", "--output=latex", "--flat", "--sweet", "--quiet"]
          [ intercalate
              "\n"
              [ "\\begin{phiquation}"
              , "[[ |q| -> [[]], |k| -> Q . |q| ]] \\phiMorph[\\nameref{r:md}]"
              , "  \\phiMorph [[ |q| -> [[]], |k| -> [[ |q| -> [[]], |k| -> Q . |q| ]] . |q| ]] \\phiMorph[\\nameref{r:dot}]"
              , "  \\phiMorph [[ |q| -> [[]], |k| -> [[]] ( \\phiTerminal{\\rho} -> Q ) ]] \\phiNormalize[\\nameref{r:skip}]"
              , "  \\phiNormalize [[ |q| -> [[]], |k| -> [[]] ]] \\phiMorph[\\nameref{r:mf}]"
              , "  \\phiMorph [[ |q| -> [[]], |k| -> [[]] ]]{.}"
              , "\\end{phiquation}"
              ]
          ]

    it "does not print the result with --quiet" $
      withStdin "[[ D> 01- ]]" $
        testCLISucceeded ["morph", "--quiet"] []

    it "records the λ functions it fires with --protocol" $
      withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
        hClose stream
        withStdin chained $
          testCLISucceeded
            ["morph", symbolic, "--locator=Q.@", "--minutes=" ++ path, "--quiet", "--sweet", "--hide-rho"]
            []
        records <- readProtocol path
        lines records
          `shouldBe` [ "𝕄(Φ.φ):"
                     , "  normalized 𝑛·0·1 ≔ ⟦ φ ↦ ∅, plus(x) ↦ L_number_plus:λ ⟧  # Φ.number"
                     , "  𝑛·0·2 ≔ 5.0"
                     , "  𝑛·0·3 ≔ ⟦ plus(x) ↦ L_number_plus:λ, φ ↦ Φ.bytes( φ ↦ 40-14-00-00-00-00-00-00:Δ ) ⟧"
                     , "  normalized 𝑛·0·4 ≔ ⟦ x ↦ ∅, λ ⤍ L_number_plus ⟧  # 𝑛·0·3.plus"
                     , "  𝑛·0·5 ≔ 𝑛·0·2.plus( x ↦ 6.0 )"
                     , "  𝑛·0·6 ≔ ⟦ λ ⤍ L_number_plus, x ↦ 6.0 ⟧"
                     , "  𝔼(L_number_plus):"
                     , "    𝔻(ξ.ρ):"
                     , "      𝕄(ξ.ρ):"
                     , "        𝑛·1·1 ≔ 5.0"
                     , "        𝑛·1·2 ≔ ⟦ plus(x) ↦ L_number_plus:λ, φ ↦ Φ.bytes( φ ↦ 40-14-00-00-00-00-00-00:Δ ) ⟧"
                     , "        morphed 𝑛·1·3 ≔ 𝑛·1·2"
                     , "      boxed 𝑛·1·4 ≔ 𝑛·1·3.φ"
                     , "      normalized 𝑛·1·5 ≔ Φ.bytes( φ ↦ 40-14-00-00-00-00-00-00:Δ )  # 𝑛·1·4"
                     , "      𝕄(𝑛·1·4):"
                     , "        normalized 𝑛·1·6 ≔ ∅:φ  # Φ.bytes"
                     , "        𝑛·1·7 ≔ Φ.bytes( φ ↦ 40-14-00-00-00-00-00-00:Δ )"
                     , "        𝑛·1·8 ≔ 40-14-00-00-00-00-00-00:Δ:φ"
                     , "        morphed 𝑛·1·9 ≔ 𝑛·1·8"
                     , "      boxed 𝑛·1·10 ≔ 𝑛·1·9.φ"
                     , "      normalized 𝑛·1·11 ≔ 40-14-00-00-00-00-00-00:Δ  # 𝑛·1·10"
                     , "      𝛿·1·1 ≔ 40-14-00-00-00-00-00-00  # 5.0"
                     , "    𝛿1·1 ≔ 𝛿·1·1  # 𝔻(ξ.ρ)"
                     , "    𝔻(ξ.x):"
                     , "      𝕄(ξ.x):"
                     , "        𝑛·1·12 ≔ 6.0"
                     , "        𝑛·1·13 ≔ ⟦ plus(x) ↦ L_number_plus:λ, φ ↦ Φ.bytes( φ ↦ 40-18-00-00-00-00-00-00:Δ ) ⟧"
                     , "        morphed 𝑛·1·14 ≔ 𝑛·1·13"
                     , "      boxed 𝑛·1·15 ≔ 𝑛·1·14.φ"
                     , "      normalized 𝑛·1·16 ≔ Φ.bytes( φ ↦ 40-18-00-00-00-00-00-00:Δ )  # 𝑛·1·15"
                     , "      𝕄(𝑛·1·15):"
                     , "        𝑛·1·17 ≔ Φ.bytes( φ ↦ 40-18-00-00-00-00-00-00:Δ )"
                     , "        𝑛·1·18 ≔ 40-18-00-00-00-00-00-00:Δ:φ"
                     , "        morphed 𝑛·1·19 ≔ 𝑛·1·18"
                     , "      boxed 𝑛·1·20 ≔ 𝑛·1·19.φ"
                     , "      normalized 𝑛·1·21 ≔ 40-18-00-00-00-00-00-00:Δ  # 𝑛·1·20"
                     , "      𝛿·1·2 ≔ 40-18-00-00-00-00-00-00  # 6.0"
                     , "    𝛿2·1 ≔ 𝛿·1·2  # 𝔻(ξ.x)"
                     , "    𝑛·1·22 ≔ Φ.number( φ ↦ 𝜎1:λ )  # 𝑛 of L_number_plus"
                     , "    𝕄(𝑛·1·22):"
                     , "      𝑛·1·23 ≔ Φ.number( φ ↦ 𝜎1:λ )"
                     , "      𝑛·1·24 ≔ ⟦ plus(x) ↦ L_number_plus:λ, φ ↦ 𝜎1:λ ⟧"
                     , "      morphed 𝑛·1·25 ≔ 𝑛·1·24"
                     , "    𝑛·1·26 ≔ 𝑛·1·25  # 𝕄(𝑛·1·22)"
                     , "    evaluated 𝑛·1·27 ≔ 𝑛·1·26  # 𝑛·0·6"
                     , "  normalized 𝑛·0·7 ≔ ⟦ x ↦ ∅, λ ⤍ L_number_plus ⟧  # 𝑛·1·27.plus"
                     , "  𝑛·0·8 ≔ 𝑛·1·23.plus( x ↦ 7.0 )"
                     , "  𝑛·0·9 ≔ ⟦ λ ⤍ L_number_plus, x ↦ 7.0 ⟧"
                     , "  morphed 𝑛·0·10 ≔ 𝑛·0·9"
                     ]

    it "saves morphing steps to dir with --steps-dir" $
      withTempDirectory "phino-steps-morph" $ \dir ->
        withStdin chained $ do
          testCLISucceeded
            ["morph", symbolic, "--locator=Q.@", "--steps-dir=" ++ dir, "--sweet", "--hide-rho", "--flat"]
            ["⟦ λ ⤍ L_number_plus, x ↦ 7.0 ⟧"]
          steps <- sort <$> listDirectory dir
          steps `shouldBe` map (\n -> printf "%05d.phi" (n :: Int)) [1 .. length steps]
          length steps `shouldSatisfy` (> 0)

    it "accepts --seed, --shuffle and --depth-sensitive" $
      withStdin "[[ D> 01- ]]" $
        testCLISucceeded
          ["morph", "--seed=7", "--shuffle", "--depth-sensitive", "--flat", "--hide-rho"]
          ["⟦ Δ ⤍ 01- ⟧"]

    it "returns the λ-formation dataize cannot finish on"
      $ withStdin
        "⟦ @ ↦ ⟦ λ ⤍ L_number_div, ρ ↦ ⟦ Δ ⤍ 40-45-00-00-00-00-00-00 ⟧, x ↦ ⟦ Δ ⤍ 40-00-00-00-00-00-00-00 ⟧ ⟧ ⟧"
      $ testCLISucceeded
        ["morph", "--locator=Q.@", "--max-steps=40", "--flat", "--hide-rho"]
        ["⟦ λ ⤍ L_number_div"]

    it "fails once the --max-steps budget is spent" $
      withStdin chained $
        testCLIFailed
          ["morph", "--locator=Q.@", "--max-steps=3"]
          ["[ERROR]: Morphing did not finish before reaching the limit of steps: --max-steps=3"]

    it "names morphing, not dataization, when the budget is spent before dataization starts" $
      withStdin "⟦ x ↦ Φ.x.y ⟧" $
        testCLIFailed
          ["morph", "--locator=Q.x", "--max-steps=5"]
          ["[ERROR]: Morphing did not finish before reaching the limit of steps: --max-steps=5"]

    describe "--max-firings" $ do
      let splitting =
            withLambdasOf
              (T.pack "- λ: L_split\n  morph:\n    𝑛1: Φ.s.foo\n    𝑛2: Φ.s.foo\n  𝑛: ⟦ l ↦ 𝑛1, r ↦ 𝑛2 ⟧\n")
          split = "⟦ s ↦ ⟦ λ ⤍ L_split ⟧, x ↦ Φ.s.foo ⟧"
      it "fails with non-positive --max-firings" $
        withStdin split $
          testCLIFailed ["morph", "--max-firings=0"] ["--max-firings must be positive"]

      it "fails once the --max-firings budget is spent on a widening recursion" $
        splitting $ \table ->
          withStdin split $
            testCLIFailed
              ["morph", "--symbolic=" ++ table, "--locator=Q.x", "--max-firings=64"]
              ["[ERROR]: Evaluation did not finish before reaching the limit of firings: --max-firings=64"]

      it "ends the widening recursion with --partial" $
        splitting $ \table ->
          withStdin split $
            testCLISucceeded
              [ "morph"
              , "--symbolic=" ++ table
              , "--locator=Q.x"
              , "--max-firings=64"
              , "--partial"
              , "--flat"
              , "--hide-rho"
              , "--sweet"
              ]
              ["L_split:λ.foo"]

      it "fires no more λ functions than --max-firings allows" $
        splitting $ \table ->
          withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
            hClose stream
            withStdin split $
              testCLISucceeded
                [ "morph"
                , "--symbolic=" ++ table
                , "--locator=Q.x"
                , "--max-firings=64"
                , "--partial"
                , "--minutes=" ++ path
                , "--quiet"
                ]
                []
            records <- readProtocol path
            length (filter (isInfixOf "𝔼(L_split)") (lines records)) `shouldBe` 64

    describe "--max-nodes" $ do
      let growing =
            "⟦ m(p) ↦ ⟦ φ ↦ ξ.a( tup ↦ ξ.p ).φ, a(ρ, tup) ↦ ⟦ φ ↦ ρ.a( tup ↦ ξ.tup.tail ).φ ⟧ ⟧, x ↦ Φ.m( p ↦ 𝜎1:λ ) ⟧"
      it "fails with non-positive --max-nodes" $
        withStdin growing $
          testCLIFailed ["dataize", "--max-nodes=0"] ["--max-nodes must be positive"]

      it "fails once the term grows over --max-nodes" $
        withStdin growing $
          testCLIFailed
            ["dataize", "--acyclic", "--max-loops=2", "--max-nodes=60", "--locator=Q.x"]
            ["[ERROR]: Evaluation did not finish before reaching the limit of nodes: --max-nodes=60"]

      it "ends the growing term with --partial" $
        withStdin growing $
          testCLISucceeded
            [ "morph"
            , "--acyclic"
            , "--max-loops=2"
            , "--max-nodes=60"
            , "--partial"
            , "--locator=Q.x"
            , "--flat"
            , "--hide-rho"
            , "--sweet"
            ]
            ["Φ.m( p ↦ 𝜎1:λ )"]

      it "passes a small run in a large program under --max-nodes"
        $ withStdin
          ( "⟦ x ↦ ⟦ φ ↦ ξ.y, y ↦ ⟦ Δ ⤍ 05- ⟧ ⟧, junk ↦ ⟦ "
              ++ intercalate ", " [printf "a%d ↦ ⟦ b ↦ ⟦ c ↦ ⟦ Δ ⤍ 01- ⟧ ⟧ ⟧" index | index <- [0 .. 999 :: Int]]
              ++ " ⟧ ⟧"
          )
        $ testCLISucceeded ["dataize", "--max-nodes=50", "--locator=Q.x"] ["05-"]

    describe "--max-memory" $ do
      let growing =
            "⟦ m(p) ↦ ⟦ φ ↦ ξ.a( tup ↦ ξ.p ).φ, a(ρ, tup) ↦ ⟦ φ ↦ ρ.a( tup ↦ ξ.tup.tail ).φ ⟧ ⟧, x ↦ Φ.m( p ↦ 𝜎1:λ ) ⟧"
      it "fails with non-positive --max-memory" $
        withStdin growing $
          testCLIFailed ["dataize", "--max-memory=0G"] ["--max-memory must be positive"]

      it "fails with --max-memory of an unknown unit" $
        withStdin growing $
          testCLIFailed
            ["dataize", "--max-memory=8Q"]
            ["--max-memory must be a number of bytes, optionally ending with K, M, G or T"]

      it "fails once the heap grows over --max-memory" $
        withStdin growing $
          testCLIFailed
            ["dataize", "--acyclic", "--max-loops=2", "--max-memory=1K", "--locator=Q.x"]
            ["[ERROR]: Evaluation did not finish before reaching the limit of memory: --max-memory=1K"]

      it "ends the growing term with --partial under --max-memory" $
        withStdin growing $
          testCLISucceeded
            [ "morph"
            , "--acyclic"
            , "--max-loops=2"
            , "--max-memory=1K"
            , "--partial"
            , "--locator=Q.x"
            , "--flat"
            , "--hide-rho"
            , "--sweet"
            ]
            ["Φ.m( p ↦ 𝜎1:λ )"]

      it "passes a small run in a large program under --max-memory"
        $ withStdin
          ( "⟦ x ↦ ⟦ φ ↦ ξ.y, y ↦ ⟦ Δ ⤍ 05- ⟧ ⟧, junk ↦ ⟦ "
              ++ intercalate ", " [printf "a%d ↦ ⟦ b ↦ ⟦ c ↦ ⟦ Δ ⤍ 01- ⟧ ⟧ ⟧" index | index <- [0 .. 999 :: Int]]
              ++ " ⟧ ⟧"
          )
        $ testCLISucceeded ["dataize", "--max-memory=1G", "--locator=Q.x"] ["05-"]

    describe "--max-seconds" $ do
      let ladder =
            withLambdasOf
              (T.pack "- λ: L_split\n  morph:\n    𝑛1: ξ.n.foo\n    𝑛2: ξ.n.foo\n  𝑛: ⟦ l ↦ 𝑛1, r ↦ 𝑛2 ⟧\n")
          rungs =
            "⟦ "
              ++ intercalate
                ", "
                [printf "l%d ↦ ⟦ λ ⤍ L_split, n ↦ Φ.l%d ⟧" rung (rung + 1) | rung <- [0 .. 23 :: Int]]
              ++ ", l24 ↦ ⟦⟧, x ↦ Φ.l0.foo ⟧"
          bounded :: Expectation -> Expectation
          bounded check = timeout 60000000 check >>= (`shouldBe` Just ())
          large :: String -> String
          large "xmir" =
            "<object><o><o name=\"x\" base=\"Φ.o\"/><o name=\"o\"/><o name=\"big\">"
              ++ concat
                [printf "<o name=\"q%d\"><o name=\"c\" base=\"Φ.o.k%d\"/></o>" idx idx | idx <- [0 .. 29999 :: Int]]
              ++ "</o></o></object>"
          large _ =
            "⟦ x ↦ Φ.o, o ↦ ⟦ ⟧, big ↦ ⟦ "
              ++ intercalate ", " [printf "q%d ↦ ⟦ c ↦ Φ.o.k%d ⟧" idx idx | idx <- [0 .. 39999 :: Int]]
              ++ " ⟧ ⟧"
      it "fails with non-positive --max-seconds" $
        withStdin rungs $
          testCLIFailed ["morph", "--max-seconds=0"] ["--max-seconds must be positive"]

      forM_ ["0.0", "-0.5", "-1"] $ \given ->
        it ("fails with non-positive --max-seconds=" ++ given) $
          withStdin rungs $
            testCLIFailed ["morph", "--max-seconds=" ++ given] ["--max-seconds must be positive"]

      forM_ ["NaN", "Infinity"] $ \given ->
        it ("fails with --max-seconds=" ++ given) $
          withStdin rungs $
            testCLIFailed ["morph", "--max-seconds=" ++ given] ["--max-seconds must be a finite number"]

      it "fails with a --max-seconds value that is no number" $
        withStdin rungs $
          testCLIFailed ["morph", "--max-seconds=1,5"] ["cannot parse '1,5' as a number of seconds"]

      it "fails with a fractional --max-seconds value above maxBound Int, naming the limit" $
        withStdin rungs $
          testCLIFailed
            ["morph", "--max-seconds=9223372036854775808.5"]
            ["value must be between", "9223372036854775807"]

      it "accepts a fractional --max-seconds a run fits in" $
        withStdin "⟦ x ↦ ⟦ Δ ⤍ 01- ⟧ ⟧" $
          testCLISucceeded ["morph", "--locator=Q.x", "--max-seconds=2.5", "--flat"] ["01-"]

      it "fails with a --max-seconds value above maxBound Int, naming the limit" $
        withStdin rungs $
          testCLIFailed
            ["morph", "--max-seconds=9223372036854775808"]
            ["value must be between", "9223372036854775807"]

      it "fails once the --max-seconds budget is spent" $
        ladder $ \table ->
          bounded $
            withStdin rungs $
              testCLIFailed
                ["morph", "--symbolic=" ++ table, "--locator=Q.x", "--max-seconds=0.01"]
                ["[ERROR]: Evaluation did not finish before reaching the limit of seconds: --max-seconds=0.01"]

      it "fails dataize once the --max-seconds budget is spent" $
        ladder $ \table ->
          bounded $
            withStdin rungs $
              testCLIFailed
                ["dataize", "--symbolic=" ++ table, "--locator=Q.x", "--max-seconds=0.01"]
                ["[ERROR]: Evaluation did not finish before reaching the limit of seconds: --max-seconds=0.01"]

      it "prints the residue once the --max-seconds budget is spent with --partial" $
        ladder $ \table ->
          bounded $
            withStdin rungs $
              testCLISucceeded
                [ "morph"
                , "--symbolic=" ++ table
                , "--max-seconds=0.01"
                , "--locator=Q.x"
                , "--partial"
                , "--flat"
                , "--hide-rho"
                , "--sweet"
                ]
                [".foo"]

      it "prints the residue of a dataization once the --max-seconds budget is spent with --partial" $
        ladder $ \table ->
          bounded $
            withStdin rungs $
              testCLISucceeded
                [ "dataize"
                , "--symbolic=" ++ table
                , "--max-seconds=0.01"
                , "--locator=Q.x"
                , "--partial"
                , "--flat"
                , "--hide-rho"
                , "--sweet"
                ]
                [".foo"]

      forM_
        [ (testCLIFailed, ["--max-seconds=0.01"], ["--locator=Q.x"])
        , (testCLISucceeded, [], ["--locator=Q.x", "--partial"])
        ]
        $ \(run, outputs, opts) ->
          it ("writes the timeout as the last line of the protocol with " ++ unwords opts) $
            ladder $ \table ->
              withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
                hClose stream
                bounded $
                  withStdin rungs $
                    run
                      (["morph", "--symbolic=" ++ table, "--max-seconds=0.01", "--minutes=" ++ path, "--quiet"] ++ opts)
                      outputs
                records <- readProtocol path
                take 2 (words (last (lines records))) `shouldBe` ["timeout", "0.01"]

      it "writes the timeout once to the XML protocol" $
        ladder $ \table ->
          withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
            hClose stream
            bounded $
              withStdin rungs $
                testCLISucceeded
                  [ "morph"
                  , "--symbolic=" ++ table
                  , "--locator=Q.x"
                  , "--partial"
                  , "--max-seconds=0.01"
                  , "--protocol=" ++ path
                  , "--quiet"
                  ]
                  []
            records <- readProtocol path
            length (filter (isInfixOf "<timeout limit=\"0.01\" by=\"morph\" at=\"") (lines records))
              `shouldBe` 1

      it "closes the XML protocol of a run out of time" $
        ladder $ \table ->
          withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
            hClose stream
            bounded $
              withStdin rungs $
                testCLIFailed
                  [ "morph"
                  , "--symbolic=" ++ table
                  , "--locator=Q.x"
                  , "--max-seconds=0.01"
                  , "--protocol=" ++ path
                  , "--quiet"
                  ]
                  ["--max-seconds=0.01"]
            document <- X.readFile X.def path
            X.nameLocalName (X.elementName (X.documentRoot document)) `shouldBe` T.pack "protocol"

      forM_ [("morph", 6 :: Int, "⟦ z ↦ ∅ ⟧", []), ("dataize", 5, "⟦ z ↦ ∅, Δ ⤍ 01- ⟧", ["--sequence"])] $ \(command, height, holder, options) ->
        it ("prints nothing of a result " ++ command ++ " cannot spell within --max-seconds")
          $ bounded
          $ withStdin
            ( "⟦ pick(p, q) ↦ ⟦ φ ↦ ξ.q ⟧, pair(v, w) ↦ ⟦ ⟧, g0(x) ↦ ⟦ go ↦ Φ.pick( p ↦ ξ.x, q ↦ "
                ++ holder
                ++ "( z ↦ ξ.x ) ) ⟧, "
                ++ concat
                  [ printf
                      "g%d(x) ↦ ⟦ go ↦ Φ.g%d( x ↦ Φ.pick( p ↦ ξ.x, q ↦ Φ.pair( v ↦ ξ.x, w ↦ ξ.x ) ) ).go ⟧, "
                      rung
                      (pred rung)
                  | rung <- [1 .. height]
                  ]
                ++ printf "x ↦ Φ.g%d( x ↦ ⟦ Δ ⤍ 07- ⟧ ).go ⟧" height
            )
          $ do
            (out, result) <-
              withStdout
                ( try (runCLI ([command, "--locator=Q.x", "--max-seconds=0.2", "--max-memory=500M"] ++ options)) ::
                    IO (Either ExitCode ())
                )
            (result, lines out)
              `shouldBe` ( Left (ExitFailure 1)
                         , ["[ERROR]: Evaluation did not finish before reaching the limit of seconds: --max-seconds=0.2"]
                         )

      forM_ [("morph", "Q.y"), ("dataize", "Q.x")] $ \(command, locator) ->
        it ("prints the residue of " ++ command ++ " whose spelling outlasts --max-seconds")
          $ bounded
          $ withStdin
            ( "⟦ pick(p, q) ↦ ⟦ φ ↦ ξ.q ⟧, pair(v, w) ↦ ⟦ ⟧, g0(x) ↦ ⟦ go ↦ Φ.pick( p ↦ ξ.x, q ↦ ⟦ z ↦ ∅, λ ⤍ L_none ⟧( z ↦ ξ.x ) ) ⟧, "
                ++ concat
                  [ printf
                      "g%d(x) ↦ ⟦ go ↦ Φ.g%d( x ↦ Φ.pick( p ↦ ξ.x, q ↦ Φ.pair( v ↦ ξ.x, w ↦ ξ.x ) ) ).go ⟧, "
                      rung
                      (pred rung)
                  | rung <- [1 .. 6 :: Int]
                  ]
                ++ "x ↦ Φ.g6( x ↦ ⟦ Δ ⤍ 07- ⟧ ).go, y ↦ Φ.x.lost ⟧"
            )
          $ do
            (out, result) <-
              withStdout
                ( try
                    (runCLI [command, "--partial", "--locator=" ++ locator, "--max-seconds=0.2", "--max-memory=500M"]) ::
                    IO (Either ExitCode ())
                )
            (result, null out) `shouldBe` (Right (), False)

      it "leaves in place what morph came to when --max-nodes stops it from being finished"
        $ withStdin
          ( "⟦ keep(v) ↦ ⟦ φ ↦ ⟦ Δ ⤍ 05- ⟧ ⟧, run ↦ ⟦ p ↦ ⟦ "
              ++ concat [printf "a%d ↦ ξ.a%d, " idx (succ idx) | idx <- [0 .. 39 :: Int]]
              ++ "a40 ↦ Φ.o ⟧, go ↦ Φ.keep( v ↦ ξ.p.a0 ) ⟧, y ↦ Φ.run.go ⟧"
          )
        $ testCLISucceeded
          ["morph", "--cheat", "--partial", "--max-nodes=320", "--locator=Q.y", "--flat", "--sweet"]
          ["⟦ φ ↦ 05-:Δ, v ↦ ⟦ a0 ↦ a1,"]

      forM_ [("morph", "phi"), ("dataize", "phi"), ("morph", "xmir"), ("dataize", "xmir")] $ \(command, format) ->
        forM_ [("--max-seconds=0.01", "seconds"), ("--max-memory=1K", "memory")] $ \(limit, gauge) ->
          it (printf "fails %s of a large %s program that %s cuts before it is read" command format limit) $
            withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
              hPutStr stream "untouched"
              hClose stream
              bounded $
                withStdin (large format) $ do
                  (out, result) <-
                    withStdout
                      ( try
                          (runCLI [command, "--partial", "--locator=Q.x", "--input=" ++ format, limit, "--minutes=" ++ path]) ::
                          IO (Either ExitCode ())
                      )
                  records <- readProtocol path
                  (result, lines out, records)
                    `shouldBe` ( Left (ExitFailure 1)
                               , [printf "[ERROR]: Evaluation did not finish before reaching the limit of %s: %s" gauge limit]
                               , "untouched"
                               )

      forM_ ["morph", "dataize"] $ \command ->
        it ("fails " ++ command ++ " that --max-seconds cuts before the table of --symbolic is read")
          $ withLambdasOf
            (T.pack (concat [printf "- λ: L_a%d\n  𝑛: ⟦ λ ⤍ 𝜎 ⟧\n" idx | idx <- [1 .. 3000 :: Int]]))
          $ \table ->
            bounded $
              withStdin "⟦ x ↦ ⟦ λ ⤍ L_a7 ⟧ ⟧" $
                testCLIFailed
                  [command, "--partial", "--locator=Q.x", "--symbolic=" ++ table, "--max-seconds=0.01"]
                  ["limit of seconds: --max-seconds=0.01"]

      it "writes no answer of a rule whose condition --max-seconds cut"
        $ withLambdasOf
          ( T.pack
              "- λ: L_pick\n  morph:\n    𝑛1: $.x\n  rewrite:\n    𝑛2:\n      of: 𝑛1\n      rules:\n        - name: mark\n          pattern: ⟦ v ↦ 𝑒1, 𝐵1 ⟧\n          when:\n            and:\n              - not:\n                  part-of:\n                    - Φ.nope\n                    - 𝐵1\n              - formation: 𝑒1\n          result: ⟦ marked ↦ ⟦⟧ ⟧\n  𝑛: ⟦ φ ↦ 𝑛2 ⟧\n"
          )
        $ \table ->
          withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
            hClose stream
            bounded
              $ withStdin
                ( "⟦ g0(x) ↦ ⟦ go ↦ ξ.x ⟧, "
                    ++ concat
                      [ printf "g%d(x) ↦ ⟦ go ↦ Φ.g%d( x ↦ ⟦ v ↦ ∅, w ↦ ∅ ⟧( v ↦ ξ.x, w ↦ ξ.x ) ).go ⟧, " rung (pred rung)
                      | rung <- [1 .. 27 :: Int]
                      ]
                    ++ "y ↦ ⟦ x ↦ Φ.g27( x ↦ ⟦ Δ ⤍ 07- ⟧ ).go, λ ⤍ L_pick ⟧.φ ⟧"
                )
              $ testCLIFailed
                [ "morph"
                , "--max-seconds=0.3"
                , "--max-memory=1G"
                , "--locator=Q.y"
                , "--symbolic=" ++ table
                , "--minutes=" ++ path
                , "--quiet"
                ]
                ["--max-seconds=0.3"]
            records <- readProtocol path
            filter (isInfixOf "𝑛2·1") (lines records) `shouldBe` []

      forM_ ["--minutes", "--protocol"] $ \option ->
        it ("records with " ++ option ++ " the limit that cut the normalization of --inside") $
          withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
            hClose stream
            withStdin rungs $
              testCLIFailed
                ["morph", "--inside=⟦ y ↦ ⟦ z ↦ ∅ ⟧( z ↦ Φ.x ) ⟧", "--max-seconds=0.000001", option ++ "=" ++ path]
                ["--max-seconds=0.000001"]
            records <- readProtocol path
            length (filter (isInfixOf "timeout") (lines records)) `shouldBe` 1

    it "parks the spent budget as a residual with --partial" $
      withStdin "⟦ φ ↦ 5.gt(b ↦ Φ.nan) ⟧" $
        testCLISucceeded
          ["morph", "--locator=Q.@", "--max-steps=10", "--partial", "--flat", "--hide-rho", "--sweet"]
          ["5.0.gt( b ↦ Φ.nan )"]

    describe "--partial" $ do
      let stuck = "[[ @ -> [[ L> Sym_arg_0 ]].foo ]]"
      it "fails on a λ function that cannot fire without the flag" $
        withStdin stuck $
          testCLIFailed
            ["morph", "--locator=Q.@"]
            ["No entry of --symbolic answers the λ function 'Sym_arg_0'"]

      it "prints the residue with the stuck application intact and exits successfully" $
        withStdin stuck $
          testCLISucceeded
            ["morph", "--locator=Q.@", "--partial", "--flat", "--hide-rho"]
            ["⟦ λ ⤍ Sym_arg_0 ⟧.foo"]

    describe "a copy a 'defer' line of a join defers" $ do
      let joining =
            T.pack
              "- λ: L_fork\n  dataize:\n    𝛿1: $.c\n  morph:\n    𝑛1: $.a\n    𝑛2: $.b\n  defer:\n    𝑛3: 𝑛1\n    𝑛4: 𝑛2\n  join:\n    on: 𝛿1\n    left: 𝑛3\n    right: 𝑛4\n"
          counting = T.pack "- λ: L_inc\n  dataize:\n    𝛿1: $.x\n  𝑛: Φ.num( φ ↦ ⟦ λ ⤍ 𝜎 ⟧ )\n"
          recordedWith :: T.Text -> [String] -> String -> IO [String]
          recordedWith entries options program =
            withTempFile "protocolXXXXXX.xml" $ \(path, stream) -> do
              hClose stream
              withLambdasOf entries $ \joins ->
                withStdin program $
                  testCLISucceeded
                    ( [ "dataize"
                      , "--symbolic=" ++ joins
                      , "--locator=Q.y"
                      , "--protocol=" ++ path
                      , "--quiet"
                      , "--sweet"
                      , "--hide-rho"
                      ]
                        ++ options
                    )
                    []
              lines <$> readProtocol path
          deferred :: [String] -> String -> IO [String]
          deferred = recordedWith joining
      it "writes the copy it deferred to the XML protocol as a call of the object it was made of" $ do
        records <-
          deferred
            []
            "⟦ step(tup) ↦ ⟦ φ ↦ tup.next ⟧, items ↦ ⟦ tail ↦ ⟦ λ ⤍ 𝜎1 ⟧ ⟧, y ↦ ⟦ c ↦ ⟦ λ ⤍ 𝜎2 ⟧, a ↦ ⟦ Δ ⤍ 01- ⟧, b ↦ Φ.step( tup ↦ Φ.items.tail ), λ ⤍ L_fork ⟧ ⟧"
        records
          `shouldBe` [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                     , "<dataize at=\"Φ.y\">"
                     , "  <evaluate λ=\"L_fork\" by=\"dataize\" at=\"Φ.y\">"
                     , "    <dataize at=\"ξ.c\">"
                     , "      <manufactured meta=\"𝛿·1·1\">𝜎2</manufactured>"
                     , "    </dataize>"
                     , "    <bound meta=\"𝛿1·1\">𝛿·1·1</bound>"
                     , "    <morph at=\"ξ.a\">"
                     , "      <morphed meta=\"𝑛·1·1\">01-</morphed>"
                     , "    </morph>"
                     , "    <bound meta=\"𝑛1·1\">01-</bound>"
                     , "    <morph at=\"ξ.b\">"
                     , "      <remembered meta=\"𝑛·1·2\" as=\"Φ.step\"/>"
                     , "      <applied meta=\"𝑛·1·3\" by=\"morph\" at=\"ξ.b\" of=\"Φ.step\"><ref attr=\"tup\">Φ.items.tail</ref></applied>"
                     , "      <formed meta=\"𝑛·1·4\" of=\"Φ.step\"><ref attr=\"tup\">Φ.items.tail</ref></formed>"
                     , "      <applied meta=\"𝑒·1·1\" of=\"𝑛·1·2\"><ref attr=\"tup\">Φ.items.tail</ref></applied>"
                     , "      <remembered of=\"𝑛·1·4\" as=\"𝑒·1·1\"/>"
                     , "      <morphed meta=\"𝑛·1·5\">𝑛·1·4</morphed>"
                     , "    </morph>"
                     , "    <bound meta=\"𝑛2·1\">𝑛·1·5</bound>"
                     , "    <recalled of=\"𝑛·1·4\" as=\"𝑒·1·1\"/>"
                     , "    <recalled of=\"𝑛·1·2\" as=\"Φ.step\"/>"
                     , "    <deferred symbol=\"𝜎3\" by=\"morph\" at=\"𝑛2.φ\" of=\"Φ.step\"><with><symbol attr=\"tup\">𝜎1</symbol></with></deferred>"
                     , "    <assumed symbol=\"𝜎3\" as=\"01-\"/>"
                     , "    <answered meta=\"𝑛·1·6\">01-</answered>"
                     , "    <evaluated meta=\"𝑛·1·7\" of=\"Φ.y\">01-</evaluated>"
                     , "  </evaluate>"
                     , "  <dataized meta=\"𝛿·0·1\">01-</dataized>"
                     , "</dataize>"
                     ]

      it "names the object a deferred copy was made of through the formation its ρ holds" $ do
        records <-
          deferred
            []
            "⟦ joined(items) ↦ ⟦ φ ↦ step( tup ↦ items ), step(ρ, tup) ↦ ⟦ φ ↦ tup.next ⟧ ⟧, items ↦ ⟦ tail ↦ ⟦ λ ⤍ 𝜎1 ⟧ ⟧, y ↦ ⟦ c ↦ ⟦ λ ⤍ 𝜎2 ⟧, a ↦ ⟦ Δ ⤍ 01- ⟧, b ↦ Φ.joined( items ↦ Φ.items.tail ).φ, λ ⤍ L_fork ⟧ ⟧"
        records
          `shouldContain` [ "    <deferred symbol=\"𝜎3\" by=\"morph\" at=\"𝑛2.φ\" of=\"Φ.joined.step\"><with><symbol attr=\"tup\">𝜎1</symbol></with></deferred>"
                          ]

      it
        "names an argument of a deferred copy that is no bare symbol by the meta its morph bound, though an element formed it"
        $ do
          records <-
            deferred
              []
              "⟦ box(x, w) ↦ ⟦ φ ↦ x.next ⟧, items ↦ ⟦ tail ↦ ⟦ λ ⤍ 𝜎1 ⟧ ⟧, y ↦ ⟦ c ↦ ⟦ λ ⤍ 𝜎2 ⟧, a ↦ ⟦ Δ ⤍ 01- ⟧, b ↦ Φ.box( x ↦ Φ.items.tail, w ↦ ⟦ z ↦ Φ ⟧ ), λ ⤍ L_fork ⟧ ⟧"
          records
            `shouldContain` [ "    <deferred symbol=\"𝜎3\" by=\"morph\" at=\"𝑛2.φ\" of=\"Φ.box\"><with><symbol attr=\"x\">𝜎1</symbol><meta attr=\"w\">𝑛·1·8</meta></with></deferred>"
                            ]

      it "names a deferred copy of a formation the world does not declare by the element that formed it" $ do
        records <-
          deferred
            []
            "⟦ wrap(v) ↦ ⟦⟧, items ↦ ⟦ tail ↦ ⟦ λ ⤍ 𝜎1 ⟧ ⟧, y ↦ ⟦ c ↦ ⟦ λ ⤍ 𝜎2 ⟧, a ↦ ⟦ Δ ⤍ 01- ⟧, b ↦ Φ.wrap( v ↦ ⟦ inner(x) ↦ ⟦ φ ↦ x.next ⟧ ⟧ ).v.inner( x ↦ Φ.items.tail ), λ ⤍ L_fork ⟧ ⟧"
        records
          `shouldContain` [ "    <formed meta=\"𝑒·1·3\"><ref attr=\"φ\">x.next</ref><symbol attr=\"x\">𝜎1</symbol></formed>"
                          , "    <deferred symbol=\"𝜎3\" by=\"morph\" at=\"𝑛2.φ\" of=\"𝑒·1·3\"/>"
                          ]

      it "names an argument of a deferred copy by the object its morph answered" $ do
        records <-
          recordedWith
            (joining <> counting)
            []
            "⟦ box(x, w) ↦ ⟦ φ ↦ x.next ⟧, num(φ) ↦ ⟦⟧, inc(x) ↦ ⟦ λ ⤍ L_inc ⟧, items ↦ ⟦ tail ↦ ⟦ λ ⤍ 𝜎1 ⟧ ⟧, y ↦ ⟦ c ↦ ⟦ λ ⤍ 𝜎2 ⟧, a ↦ ⟦ Δ ⤍ 01- ⟧, b ↦ Φ.box( x ↦ Φ.items.tail, w ↦ Φ.inc( x ↦ ⟦ Δ ⤍ 2A- ⟧ ) ), λ ⤍ L_fork ⟧ ⟧"
        filter (isInfixOf "<deferred") records
          `shouldBe` [ "    <deferred symbol=\"𝜎4\" by=\"morph\" at=\"𝑛2.φ\" of=\"Φ.box\"><with><symbol attr=\"x\">𝜎1</symbol><meta attr=\"w\">𝑛·2·7</meta></with></deferred>"
                     ]

    describe "a 'cast' line reading a meta a 'defer' line bound" $ do
      let pairing =
            T.pack
              "- λ: L_pair\n  morph:\n    𝑛1: $.x\n    𝑛2: $.y\n  defer:\n    𝑛3: 𝑛1\n  cast:\n    𝑛4: 𝑛3\n    𝑛5: 𝑛2\n  𝑛: ⟦ o ↦ 𝑛4 ⟧\n"
          program =
            "⟦ same(i) ↦ ⟦ φ ↦ ξ.i ⟧, pair(x, y) ↦ ⟦ λ ⤍ L_pair ⟧, app ↦ Φ.pair( x ↦ Φ.same( i ↦ ⟦ λ ⤍ 𝜎1 ⟧ ), y ↦ ⟦ φ ↦ ⟦ Δ ⤍ 01- ⟧, k ↦ ⟦⟧ ⟧ ).o ⟧"
          recorded :: T.Text -> String -> String -> IO ([String], [String])
          recorded entries world answer =
            withTempFile "minutesXXXXXX.txt" $ \(text, one) ->
              withTempFile "protocolXXXXXX.xml" $ \(xml, two) -> do
                hClose one
                hClose two
                withLambdasOf entries $ \file ->
                  withStdin world $
                    testCLISucceeded
                      [ "morph"
                      , "--partial"
                      , "--locator=Q.app"
                      , "--symbolic=" ++ file
                      , "--minutes=" ++ text
                      , "--protocol=" ++ xml
                      ]
                      [answer]
                (,) <$> (lines <$> readProtocol text) <*> (lines <$> readProtocol xml)
      it
        "names the fresh symbol a 'defer' line bound where a 'cast' line read that meta, in the minutes and in the protocol"
        $ do
          (minutes, protocol) <- recorded pairing program "⟦ φ ↦ ⟦ λ ⤍ 𝜎2 ⟧, k ↦ ⟦⟧ ⟧"
          minutes
            `shouldContain` [ "    deferred 𝜎2 ≔ Φ.same( i ↦ ⟦ λ ⤍ 𝜎1 ⟧ )  # 𝕄(𝑛1.φ)"
                            , "    cast 𝑛4·1 ≔ ⟦ φ ↦ ⟦ λ ⤍ 𝜎2 ⟧, k ↦ ⟦⟧ ⟧  # ⟦ λ ⤍ 𝜎2 ⟧ up to 𝑛2·1"
                            ]
          filter (isInfixOf "𝑛3·1") minutes `shouldBe` []
          protocol `shouldContain` ["    <cast meta=\"𝑛4·1\" of=\"𝜎2\" up-to=\"𝑛2·1\">𝑒·1·2</cast>"]
          filter (isInfixOf "𝑛3·1") protocol `shouldBe` []
      it "keeps naming a meta a 'morph' line bound where a 'cast' line read it without a 'defer' line" $ do
        (minutes, protocol) <-
          recorded
            (T.pack "- λ: L_pair\n  morph: {𝑛1: $.x, 𝑛2: $.y}\n  cast: {𝑛4: 𝑛1, 𝑛5: 𝑛2}\n  𝑛: ⟦ o ↦ 𝑛4 ⟧\n")
            "⟦ pair(x, y) ↦ ⟦ λ ⤍ L_pair ⟧, app ↦ Φ.pair( x ↦ ⟦ λ ⤍ 𝜎1 ⟧, y ↦ ⟦ φ ↦ ⟦ Δ ⤍ 01- ⟧, k ↦ ⟦⟧ ⟧ ).o ⟧"
            "⟦ φ ↦ ⟦ λ ⤍ 𝜎1 ⟧, k ↦ ⟦⟧ ⟧"
        minutes `shouldContain` ["    cast 𝑛4·1 ≔ ⟦ φ ↦ ⟦ λ ⤍ 𝜎1 ⟧, k ↦ ⟦⟧ ⟧  # 𝑛1·1 up to 𝑛2·1"]
        protocol `shouldContain` ["    <cast meta=\"𝑛4·1\" of=\"𝑛1·1\" up-to=\"𝑛2·1\">𝑒·1·1</cast>"]
      it
        "names the first of two fresh symbols two 'defer' lines bound to the same meta where a 'cast' line read it"
        $ do
          (minutes, protocol) <-
            recorded
              ( T.pack
                  "- λ: L_pair\n  morph: {𝑛1: $.x, 𝑛2: $.y}\n  defer: {𝑛3: 𝑛1, 𝑛6: 𝑛1}\n  cast: {𝑛4: 𝑛3, 𝑛5: 𝑛2}\n  𝑛: ⟦ o ↦ 𝑛4, p ↦ 𝑛6 ⟧\n"
              )
              program
              "⟦ φ ↦ ⟦ λ ⤍ 𝜎2 ⟧, k ↦ ⟦⟧ ⟧"
          filter (isInfixOf "deferred 𝜎") minutes
            `shouldBe` [ "    deferred 𝜎2 ≔ Φ.same( i ↦ ⟦ λ ⤍ 𝜎1 ⟧ )  # 𝕄(𝑛1.φ)"
                       , "    deferred 𝜎3 ≔ Φ.same( i ↦ ⟦ λ ⤍ 𝜎1 ⟧ )  # 𝕄(𝑛1.φ)"
                       ]
          minutes `shouldContain` ["    cast 𝑛4·1 ≔ ⟦ φ ↦ ⟦ λ ⤍ 𝜎2 ⟧, k ↦ ⟦⟧ ⟧  # ⟦ λ ⤍ 𝜎2 ⟧ up to 𝑛2·1"]
          protocol `shouldContain` ["    <cast meta=\"𝑛4·1\" of=\"𝜎2\" up-to=\"𝑛2·1\">𝑒·1·2</cast>"]
          filter (isInfixOf "𝑛3·1") (minutes ++ protocol) `shouldBe` []
      it "names the fresh symbol through two 'defer' lines where a 'cast' line read the second of them" $ do
        (minutes, protocol) <-
          recorded
            ( T.pack
                "- λ: L_pair\n  morph: {𝑛1: $.x, 𝑛2: $.y}\n  defer: {𝑛3: 𝑛1, 𝑛6: 𝑛3}\n  cast: {𝑛4: 𝑛6, 𝑛5: 𝑛2}\n  𝑛: ⟦ o ↦ 𝑛4 ⟧\n"
            )
            program
            "⟦ φ ↦ ⟦ λ ⤍ 𝜎2 ⟧, k ↦ ⟦⟧ ⟧"
        minutes `shouldContain` ["    cast 𝑛4·1 ≔ ⟦ φ ↦ ⟦ λ ⤍ 𝜎2 ⟧, k ↦ ⟦⟧ ⟧  # ⟦ λ ⤍ 𝜎2 ⟧ up to 𝑛2·1"]
        protocol `shouldContain` ["    <cast meta=\"𝑛4·1\" of=\"𝜎2\" up-to=\"𝑛2·1\">𝑒·1·2</cast>"]
        filter (isInfixOf "𝑛6·1") (minutes ++ protocol) `shouldBe` []
      it "names the fresh symbol a 'defer' line of a join bound where a 'cast' line read that meta" $ do
        (minutes, protocol) <-
          recorded
            ( T.pack
                "- λ: L_fork\n  dataize: {𝛿1: $.c}\n  morph: {𝑛1: $.a, 𝑛2: $.b}\n  defer: {𝑛3: 𝑛1, 𝑛4: 𝑛2}\n  cast: {𝑛5: 𝑛3, 𝑛6: 𝑛4}\n  join: {on: 𝛿1, left: 𝑛5, right: 𝑛6}\n"
            )
            "⟦ same(i) ↦ ⟦ φ ↦ ξ.i ⟧, app ↦ ⟦ λ ⤍ L_fork, c ↦ ⟦ λ ⤍ 𝜎9 ⟧, a ↦ Φ.same( i ↦ ⟦ λ ⤍ 𝜎1 ⟧ ), b ↦ ⟦ φ ↦ ⟦ Δ ⤍ 01- ⟧, k ↦ ⟦⟧ ⟧ ⟧.φ ⟧"
            "λ ⤍ L_fork"
        minutes `shouldContain` ["    cast 𝑛5·1 ≔ ⟦ φ ↦ ⟦ λ ⤍ 𝜎10 ⟧, k ↦ ⟦⟧ ⟧  # ⟦ λ ⤍ 𝜎10 ⟧ up to 𝑛·1·5"]
        protocol `shouldContain` ["    <cast meta=\"𝑛5·1\" of=\"𝜎10\" up-to=\"𝑛·1·5\">𝑒·1·4</cast>"]
        filter (isInfixOf "𝑛3·1") (minutes ++ protocol) `shouldBe` []

    describe "--acyclic" $ do
      let twins =
            "[[ bytes ↦ ⟦ φ ↦ ∅ ⟧, number(φ) -> [[ plus(^, x) -> [[ L> L_number_plus ]] ]], pair(a, b) -> [[ L> L_pair ]], t -> Φ.pair( a -> 7.plus( x -> 5.plus( x -> 6 ) ), b -> 7.plus( x -> 5.plus( x -> 6 ) ) ).φ ]]"
          pairs =
            T.pack
              "- λ: L_number_plus\n  dataize:\n    𝛿1: $.ρ\n    𝛿2: $.x\n  𝑛: Φ.number( φ ↦ ⟦ λ ⤍ 𝜎 ⟧ )\n- λ: L_pair\n  morph:\n    𝑛1: $.a\n    𝑛2: $.b\n  evaluate:\n    𝑛3: 𝑛1\n    𝑛4: 𝑛2\n  𝑛: ⟦ φ ↦ ⟦ a ↦ 𝑛3, b ↦ 𝑛4 ⟧ ⟧\n"
          recorded :: IO [String]
          recorded =
            withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
              hClose stream
              withLambdasOf pairs $ \file ->
                withStdin twins $
                  testCLISucceeded
                    ["morph", "--symbolic=" ++ file, "--locator=Q.t", "--acyclic", "--minutes=" ++ path, "--quiet"]
                    []
              lines <$> readProtocol path
      it "keeps symbols from different opaque operands distinct"
        $ withLambdasOf
          ( T.pack
              "- λ: L_hold\n  morph:\n    𝑛1: $.a\n    𝑛2: $.b\n  evaluate:\n    𝑛3: 𝑛1\n    𝑛4: 𝑛2\n  𝑛: ⟦ out ↦ ⟦ x ↦ 𝑛3, y ↦ 𝑛4 ⟧ ⟧\n- λ: L_id\n  morph:\n    𝑛1: $.a\n  𝑛: ⟦ got ↦ 𝑛1 ⟧"
          )
        $ \file ->
          withStdin
            "⟦ atom(a) ↦ ⟦ λ ⤍ L_id ⟧, go ↦ ⟦ λ ⤍ L_hold, a ↦ Φ.atom( a ↦ ⟦ λ ⤍ 𝜎3 ⟧.foo ), b ↦ Φ.atom( a ↦ ⟦ λ ⤍ 𝜎4 ⟧.foo ) ⟧, app ↦ Φ.go.out ⟧"
            $ testCLISucceeded
              ["morph", "--symbolic=" ++ file, "--locator=Q.app", "--acyclic", "--flat", "--hide-rho", "--sweet"]
              ["⟦ x ↦ 𝜎5:λ:got, y ↦ 𝜎6:λ:got ⟧"]

      it "charges a firing the memo answers" $
        withLambdasOf pairs $ \file ->
          withStdin twins $
            testCLIFailed
              ["morph", "--symbolic=" ++ file, "--locator=Q.t", "--acyclic", "--max-firings=3"]
              ["[ERROR]: Evaluation did not finish before reaching the limit of firings: --max-firings=3"]

      it "answers every firing within the budget" $
        withLambdasOf pairs $ \file ->
          withStdin twins $
            testCLISucceeded
              [ "morph"
              , "--symbolic=" ++ file
              , "--locator=Q.t"
              , "--acyclic"
              , "--max-firings=4"
              , "--flat"
              , "--hide-rho"
              , "--sweet"
              ]
              ["b ↦ ⟦ plus(x) ↦ L_number_plus:λ, φ ↦ 𝜎2:λ ⟧"]

      it "reduces the operands of a formation once for the run" $
        recorded >>= (`shouldSatisfy` ((== 2) . length . filter (isInfixOf "𝛿1·")))

      it "writes a recalled firing at its own site" $
        recorded >>= (`shouldSatisfy` ((== 3) . length . filter (isInfixOf "𝔼(L_number_plus)")))

      it "answers a recalled firing with the line of the first" $
        recorded >>= (`shouldContain` ["      𝑛·4·1 ≔ 𝑛·2·21  # 𝑛 of L_number_plus"])

      it "dataizes to the same datum" $
        withStdin chained $
          testCLISucceeded
            ["dataize", symbolic, "--acyclic", "--locator=Q.@"]
            ["40-45-00-00-00-00-00-00"]

    describe "--acyclic" $ do
      let looping = "⟦ x ↦ ⟦ λ ⤍ L_loop ⟧.foo ⟧"
      it "spends the whole budget and fails on the limit without the flag" $
        loopingLambdas $ \endless ->
          withStdin looping $
            testCLIFailed
              ["morph", "--symbolic=" ++ endless, "--locator=Q.x", "--max-steps=40"]
              ["[ERROR]: Morphing did not finish before reaching the limit of steps: --max-steps=40"]

      it "answers the looping dispatch with a symbol and exits successfully with the flag" $
        loopingLambdas $ \endless ->
          withStdin looping $
            testCLISucceeded
              [ "morph"
              , "--symbolic=" ++ endless
              , "--locator=Q.x"
              , "--acyclic"
              , "--max-steps=4000"
              , "--flat"
              , "--hide-rho"
              ]
              ["⟦ λ ⤍ 𝜎1 ⟧"]

      it "answers a terminating program the same way with the flag" $
        withStdin chained $
          testCLISucceeded
            ["morph", symbolic, "--acyclic", "--locator=Q.@", "--sweet", "--hide-rho", "--flat"]
            ["⟦ λ ⤍ L_number_plus, x ↦ 7.0 ⟧"]

    describe "--max-loops" $ do
      it "fires a looping λ function once more with --max-loops=1" $
        loopingLambdas $ \endless ->
          withTempFile "protocolXXXXXX.txt" $ \(path, stream) -> do
            hClose stream
            withStdin "⟦ x ↦ ⟦ λ ⤍ L_loop ⟧.foo ⟧" $
              testCLISucceeded
                [ "morph"
                , "--symbolic=" ++ endless
                , "--locator=Q.x"
                , "--acyclic"
                , "--max-loops=1"
                , "--minutes=" ++ path
                , "--quiet"
                ]
                []
            records <- readProtocol path
            length (filter (isInfixOf "𝔼(L_loop)") (lines records)) `shouldBe` 2

      it "refuses the flag without --acyclic" $
        withStdin "⟦ x ↦ ⟦ λ ⤍ L_loop ⟧.foo ⟧" $
          testCLIFailed
            ["morph", "--locator=Q.x", "--max-loops=3"]
            ["The option --max-loops requires --acyclic, since only --acyclic cuts a loop"]

    it "prints a top formation of several bindings as XMIR" $
      withStdin "[[ x -> [[ D> 01- ]], y -> [[ D> 02- ]] ]]" $
        testCLISucceeded
          ["morph", "--output=xmir"]
          ["<o name=\"x\">01-</o>", "<o name=\"y\">02-</o>"]

    describe "fails" $ do
      it "with --output != latex and --nonumber" $
        withStdin "" $
          testCLIFailed
            ["morph", "--nonumber", "--output=xmir"]
            ["The --nonumber option can stay together with --output=latex only"]

      it "with --omit-listing and --output != xmir" $
        withStdin "" $
          testCLIFailed
            ["morph", "--omit-listing", "--output=phi"]
            ["The --omit-listing option can be used only with --output=xmir"]

      it "with --omit-comments and --output != xmir" $
        withStdin "" $
          testCLIFailed
            ["morph", "--omit-comments", "--output=phi"]
            ["The --omit-comments option can be used only with --output=xmir"]

      it "with --omit-listing and --output = latex" $
        withStdin "" $
          testCLIFailed
            ["morph", "--omit-listing", "--output=latex"]
            ["The --omit-listing option can be used only with --output=xmir"]

      it "with --omit-comments and --output = latex" $
        withStdin "" $
          testCLIFailed
            ["morph", "--omit-comments", "--output=latex"]
            ["The --omit-comments option can be used only with --output=xmir"]

      it "with --show used more than once" $
        withStdin "" $
          testCLIFailed
            ["morph", "--show=Q.a", "--show=Q.b"]
            ["The option --show can be used only once"]

      it "with wrong --locator option" $
        withStdin "" $
          testCLIFailed
            ["morph", "--locator=Q.x(k -> Q.y)"]
            ["[ERROR]:", "Only dispatch expression started with Φ (or Q) can be used in --locator"]

  describe "ebnf" $ do
    it "prints plain Unicode productions by default" $ do
      (grammar, _) <- withStdout (runCLI ["ebnf"])
      take 1 (lines grammar)
        `shouldBe` ["<Expression> := <Formation> | <Application> | <Dispatch> | <Locator> | \"⊥\""]

    it "defines the root and current object as locators" $
      testCLISucceeded ["ebnf"] ["<Locator> := \"Φ\" | \"ξ\"\n"]

    it "prints a complete LaTeX grammar without an input program" $
      testCLISucceeded
        ["ebnf", "--output=latex"]
        [ "\\begin{ebnf}"
        , "<Expression> := <Formation> | <Application> | <Dispatch> | <Locator> | \"\\(\\bot\\)\""
        , "<Attribute> := <Label> | \"\\(\\uprho\\)\" | \"\\(\\upvarphi\\)\""
        , "<LambdaPair> := \"\\(\\uplambda\\)\" \"\\(\\dashrightarrow\\)\" <Function>"
        , "<Function> := /[A-Z][0-9a-z\\_\\(\\upvarphi\\)]*/"
        , "<Locator> := \"\\(\\Phi\\)\" | \"\\(\\upxi\\)\""
        , "<Label> := /[a-z]"
        , "<Byte> := /[0-9A-F]\\{2\\}/"
        , "\\end{ebnf}\n"
        ]

    forM_ ["text", "latex"] $ \format ->
      it ("writes the same " ++ format ++ " grammar to a file and to stdout") $
        withTempFile "grammarXXXXXX" $ \(path, h) -> do
          hClose h
          let args = ["ebnf", "--output=" ++ format]
          (console, _) <- withStdout (runCLI args)
          (output, _) <- withStdout (runCLI (args ++ ["--target", path]))
          content <- readFile path
          (output, content) `shouldBe` ("", console)

    it "rejects XMIR as a grammar format" $
      testCLIFailed ["ebnf", "--output=xmir"] ["--output", "xmir"]

    it "rejects an input program" $
      testCLIFailed ["ebnf", "program.phi"] ["Invalid argument", "program.phi"]

  describe "explain" $ do
    forM_
      ["--morph", "--dataize", "--contextualize"]
      ( \judgment ->
          it ("refuses --normalize together with " ++ judgment) $
            testCLIFailed
              ["explain", judgment, "--normalize"]
              ["The --normalize option cannot be used together with"]
      )

    it "prints help" $
      testCLISucceeded
        ["explain", "--help"]
        [ "Explain built-in morphing rules"
        , "Explain built-in dataization rules"
        , "Explain built-in contextualization rules"
        ]

    it "explains single rule" $ do
      latex <- explainPack "test-resources/explain-packs/normalize/copy.yaml"
      testCLISucceeded ["explain", "--rule=resources/normalize/copy.yaml"] [latex <> "\n"]

    it "explains single rule with a label" $
      testCLISucceeded
        ["explain", rule "labeled.yaml"]
        [ unlines
            [ "\\phinoNormalizationRule[\\lambda]{copy}"
            , "  { [[ B, \\tau -> ? ]] ( \\tau -> k ) }"
            , "  { [[ B, \\tau -> k ]] }"
            , "  { }"
            , "  { }"
            ]
        ]

    it "explains multiple rules" $
      testCLISucceeded
        ["explain", "--rule=resources/normalize/copy.yaml", "--rule=resources/normalize/stay.yaml"]
        ["\\phinoNormalizationRule{copy}", "\\phinoNormalizationRule{stay}"]

    it "reproduces the same shuffle order for the same --seed" $ do
      let args =
            [ "explain"
            , "--shuffle"
            , "--seed=42"
            , rule "swap-a.yaml"
            , rule "swap-b.yaml"
            ]
      (firstRun, _) <- withStdout (runCLI args)
      (secondRun, _) <- withStdout (runCLI args)
      firstRun `shouldBe` secondRun

    it "shuffles the normalization rules away from their file order" $ do
      (plain, _) <- withStdout (runCLI ["explain", "--normalize"])
      (mixed, _) <- withStdout (runCLI ["explain", "--normalize", "--shuffle", "--seed=1"])
      mixed `shouldNotBe` plain

    it "accepts --seed flag" $
      testCLISucceeded
        ["explain", "--seed=7", "--normalize"]
        ["\\phinoNormalizationRule{copy}"]

    forM_
      [ ("normalization", "--normalize", "normalize")
      , ("morphing", "--morph", "morphing")
      , ("dataization", "--dataize", "dataization")
      , ("contextualization", "--contextualize", "contextualization")
      ]
      ( \(judgment, option, dir) -> it ("explains " <> judgment <> " rules") $ do
          packs <- allPathsIn ("test-resources/explain-packs" </> dir)
          latex <- mapM explainPack (sort packs)
          testCLISucceeded ["explain", option] [unlines latex]
      )

    it "fails with no rules specified" $
      testCLIFailed
        ["explain"]
        ["Either --rule, --normalize, --morph, --dataize or --contextualize must be specified"]

    it "fails when more than one rule set is specified" $
      testCLIFailed
        ["explain", "--morph", "--dataize"]
        ["Only one of --morph, --dataize or --contextualize can be specified"]

    it "allows --normalize together with --rule" $
      testCLISucceeded
        ["explain", "--normalize", "--rule=resources/normalize/copy.yaml"]
        ["\\phinoNormalizationRule{copy}"]

    it "allows --shuffle together with --morph" $
      testCLISucceeded
        ["explain", "--morph", "--shuffle"]
        ["\\begin{phinoMorphingInference}"]

    it "writes to target file" $
      bracket
        ( do
            tmp <- getTemporaryDirectory
            stamp <- getPOSIXTime
            let dir = tmp </> ("phino-test-" ++ show (floor stamp :: Integer))
            createDirectoryIfMissing True dir
            pure (dir </> "explain.tex", dir)
        )
        (\(_, dir) -> removeDirectoryRecursive dir)
        ( \(path, _) -> do
            testCLISucceeded ["explain", "--normalize", printf "--target=%s" path] []
            content <- readFile path
            _ <- evaluate (length content)
            content `shouldContain` "\\phinoNormalizationRule{copy}"
        )

  describe "merge" $ do
    it "prints help" $
      testCLISucceeded ["merge", "--help"] ["Paths to input files"]

    it "merges single expression" $
      testCLISucceeded
        ["merge", resource "desugar.phi", "--sweet", "--flat"]
        ["x:foo"]

    it "merges EO expressions" $
      testCLISucceeded
        [ "merge"
        , "--sweet"
        , resource "number.phi"
        , resource "bytes.phi"
        , resource "string.phi"
        , "--margin=25"
        ]
        [ unlines
            [ "⟦"
            , "  eolang ↦ ⟦"
            , "    number(φ) ↦ ⟦⟧,"
            , "    bytes(data) ↦ ⟦⟧,"
            , "    string(φ) ↦ ⟦⟧,"
            , "    λ ⤍ Package"
            , "  ⟧,"
            , "  λ ⤍ Package"
            , "⟧:org"
            ]
        ]

    it "fails on merging non formations" $
      testCLIFailed
        ["merge", resource "dispatch.phi", resource "number.phi"]
        [ "Invalid expression format, only expressions with top level formations are supported for 'merge' command"
        ]

    it "fails on merging conflicted bindings" $
      testCLIFailed
        ["merge", resource "foo.phi", resource "desugar.phi"]
        ["Can't merge two bindings, conflict found"]

    it "fails on merging empty list of expressions" $
      testCLIFailed
        ["merge"]
        ["At least one input file must be specified for 'merge' command"]

    it "merges and prints as XMIR, with the listing rendered from the merged expression" $
      testCLISucceeded
        ["merge", resource "desugar.phi", "--output=xmir"]
        [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
        , "<listing>⟦ foo ↦ ξ.x ⟧</listing>"
        , "<o base=\"ξ.x\" name=\"foo\"/>"
        ]

    it "names an atom of XMIR after its locator and keeps its type" $ do
      let xmir =
            "<object><o name=\"number\"><o name=\"plus\"><o base=\"∅\" name=\"b\"/><o atom=\"Φ.number\" name=\"λ\"/></o></o></object>"
      withTempFileContent "phino-atom.xmir" xmir $ \file -> do
        testCLISucceeded
          ["merge", "--input=xmir", "--sweet", "--flat", file]
          ["L_number_plus:λ"]
        testCLISucceeded
          ["merge", "--input=xmir", "--output=xmir", file]
          ["<o atom=\"Φ.number\" name=\"λ\">L_number_plus</o>"]

    it "keeps the type of an atom of XMIR under --canonize" $ do
      let xmir =
            "<object><o name=\"number\"><o name=\"plus\"><o base=\"∅\" name=\"b\"/><o atom=\"Φ.number\" name=\"λ\"/></o></o></object>"
      withTempFileContent "phino-canonized-atom.xmir" xmir $ \file ->
        testCLISucceeded
          ["rewrite", "--input=xmir", "--output=xmir", "--canonize", file]
          ["<o atom=\"Φ.number\" name=\"λ\">Fn1</o>"]

    it "reproduces the same output for the same --seed" $ do
      let args =
            [ "merge"
            , "--seed=42"
            , "--sweet"
            , resource "number.phi"
            , resource "bytes.phi"
            ]
      (firstRun, _) <- withStdout (runCLI args)
      (secondRun, _) <- withStdout (runCLI args)
      firstRun `shouldBe` secondRun

  describe "compile" $ do
    it "writes the module to the target" $
      withTempDirectory "phino-compile" $ \dir -> do
        createDirectoryIfMissing True dir
        withCurrentDirectory dir (runCLI ["compile", "--target=gen/Compiled.hs"])
        doesFileExist (dir </> "gen" </> "Compiled.hs") `shouldReturn` True
    it "writes the rules of --rule into the module" $
      withTempDirectory "phino-compile" $ \dir -> do
        createDirectoryIfMissing True dir
        simple <- makeAbsolute "test-resources/cli/rules/simple.yaml"
        withCurrentDirectory dir (runCLI ["compile", "--rule=" ++ simple, "--target=Compiled.hs"])
        readFile' (dir </> "Compiled.hs") >>= (`shouldSatisfy` ("R.directed \"foo\"" `isInfixOf`))
    it "turns the flag on in a new cabal.project.local" $
      withTempDirectory "phino-compile" $ \dir -> do
        createDirectoryIfMissing True dir
        writeFile (dir </> "phino.cabal") ""
        withCurrentDirectory dir (runCLI ["compile", "--target=Compiled.hs"])
        readFile (dir </> "cabal.project.local") `shouldReturn` "package phino\n  flags: +compiled\n"
    it "prints the lines an existing cabal.project.local lacks" $
      withTempDirectory "phino-compile" $ \dir -> do
        createDirectoryIfMissing True dir
        writeFile (dir </> "phino.cabal") ""
        writeFile (dir </> "cabal.project.local") "tests: True\n"
        withCurrentDirectory
          dir
          (testCLISucceeded ["compile", "--target=Compiled.hs"] ["package phino\n  flags: +compiled"])
    it "leaves an existing cabal.project.local as it is" $
      withTempDirectory "phino-compile" $ \dir -> do
        createDirectoryIfMissing True dir
        writeFile (dir </> "phino.cabal") ""
        writeFile (dir </> "cabal.project.local") "tests: True\n"
        withStdout (withCurrentDirectory dir (runCLI ["compile", "--target=Compiled.hs"]))
        readFile (dir </> "cabal.project.local") `shouldReturn` "tests: True\n"
    it "writes cabal.project.local next to the module's project, not the current directory" $
      withTempDirectory "phino-compile" $ \dir -> do
        createDirectoryIfMissing True (dir </> "project" </> "gen")
        writeFile (dir </> "project" </> "phino.cabal") ""
        createDirectoryIfMissing True (dir </> "elsewhere")
        withCurrentDirectory
          (dir </> "elsewhere")
          (runCLI ["compile", "--target=" ++ (dir </> "project" </> "gen" </> "Compiled.hs")])
        doesFileExist (dir </> "elsewhere" </> "cabal.project.local") `shouldReturn` False
        readFile (dir </> "project" </> "cabal.project.local")
          `shouldReturn` "package phino\n  flags: +compiled\n"
    it "only prints the lines when it cannot find the project of the module" $
      withTempDirectory "phino-compile" $ \dir -> do
        createDirectoryIfMissing True dir
        withCurrentDirectory
          dir
          (testCLISucceeded ["compile", "--target=gen/Compiled.hs"] ["package phino\n  flags: +compiled"])
        doesFileExist (dir </> "cabal.project.local") `shouldReturn` False
    it "refuses a rule it cannot compile" $
      withTempDirectory "phino-compile" $ \dir -> do
        createDirectoryIfMissing True dir
        writeFile
          (dir </> "having.yaml")
          "name: hv\npattern: '[[ x -> !e1, !B1 ]]'\nresult: '[[ !B1 ]]'\nhaving:\n  eq: ['!e1', '!e1']\n"
        withCurrentDirectory
          dir
          ( testCLIFailed
              ["compile", "--rule=having.yaml", "--target=Compiled.hs"]
              ["The rule 'hv' cannot be compiled, since it has a 'having' condition"]
          )

  describe "sodg" $ do
    it "prints help" $
      testCLISucceeded
        ["sodg", "--help"]
        ["Print the SODG commands that build the graph of the 𝜑-expression"]

    it "takes from stdin" $
      withStdin "⟦ x ↦ ξ.y, y ↦ ∅ ⟧" $
        testCLISucceeded ["sodg"] ["F η0 x y\nD η1 η0 y\nP η0 x η1\n"]

    it "takes from file" $
      testCLISucceeded
        ["sodg", resource "foo.phi"]
        ["F η0 foo\nD η1 η0 org\nD η2 η1 eolang\nD η3 η2 x\nP η0 foo η3\n"]

    it "reads XMIR" $
      withStdin "<object><o name=\"app\"><o name=\"x\" base=\"Φ.number\"/></o></object>" $
        testCLISucceeded
          ["sodg", "--input=xmir"]
          ["F η0 app\nF η1 x\nD η2 η0 number\nP η1 x η2\nP η0 app η1\n"]

    it "prints ⊥ as a terminator" $
      withStdin "⟦ a ↦ ⊥ ⟧" $
        testCLISucceeded ["sodg"] ["F η0 a\nT η1\nP η0 a η1\n"]

    it "drops the tests with --drop-tests" $
      withStdin "⟦ a ↦ ⟦ x ↦ ∅, p🌵works ↦ ⟦ φ ↦ ξ.ρ.x ⟧, n🌵fails ↦ Φ.b ⟧ ⟧" $
        testCLISucceeded ["sodg", "--drop-tests"] ["F η0 a\nF η1 x\nP η0 a η1\n"]

    it "drops the tests of XMIR with --drop-tests"
      $ withStdin
        "<object><o name=\"app\"><o name=\"x\" base=\"Φ.number\"/><o name=\"p🌵works\"><o name=\"φ\" base=\"Φ.true\"/></o></o></object>"
      $ testCLISucceeded
        ["sodg", "--input=xmir", "--drop-tests"]
        ["F η0 app\nF η1 x\nD η2 η0 number\nP η1 x η2\nP η0 app η1\n"]

    it "keeps the tests without --drop-tests" $
      withStdin "⟦ p🌵works ↦ Φ.b ⟧" $
        testCLISucceeded ["sodg"] ["F η0 p🌵works\nD η1 η0 b\nP η0 p🌵works η1\n"]

    it "rejects an option of other commands" $
      withStdin "⟦⟧" $
        testCLIFailed ["sodg", "--sweet"] ["Invalid option"]

  describe "match" $ do
    it "prints help" $
      testCLISucceeded
        ["match", "--help"]
        ["Pattern expression to match against", "Predicate for matched substitutions"]

    it "describes --sweet and --flat as applying to the result only" $
      testCLISucceeded
        ["match", "--help"]
        ["Print result 𝜑-expression using syntax sugar", "Print result 𝜑-expression in one line"]

    it "rejects --sequence, which --help must not mention" $
      withStdin "[[ ]]" $
        testCLIFailed ["match", "--sequence", "--pattern=[[ !B ]]"] ["Invalid option"]

    it "takes from stdin" $
      withStdin "[[]]" $
        testCLISucceeded ["match", "--log-level=debug"] ["[DEBUG]"]

    it "takes from file" $
      testCLISucceeded ["match", resource "foo.phi", "--log-level=debug"] ["[DEBUG]"]

    it "does not print substitutions without pattern" $
      withStdin "[[]]" $
        testCLISucceeded
          ["match", "--log-level=debug"]
          ["[DEBUG]: The --pattern is not provided, no substitutions are built"]

    it "refuses --when without --pattern" $
      withStdin "[[]]" $
        testCLIFailed ["match", "--when=bogus"] ["The option --when requires --pattern"]

    it "reproduces the same output for the same --seed" $ do
      dir <- getTemporaryDirectory
      let file = dir ++ "/phino-match-seed-test.phi"
      writeFile file "[[ x -> Q.x, y -> Q.y, z -> Q.z ]]"
      let args =
            [ "match"
            , "--seed=42"
            , "--sweet"
            , "--flat"
            , "--pattern=Q.!t"
            , file
            ]
      (firstRun, _) <- withStdout (runCLI args)
      (secondRun, _) <- withStdout (runCLI args)
      firstRun `shouldBe` secondRun
      removeFile file

    it "numbers two anonymous captures of one kind, so they stay apart" $
      withStdin "[[ a -> [[ ]], b -> Q ]]" $
        testCLISucceeded
          ["match", "--pattern=[[ !t -> !e, !t -> !e ]]"]
          ["e#1 >> ⟦⟧\ne#2 >> Φ\nt#1 >> a\nt#2 >> b"]

    it "refuses a pattern holding two binding metas in one formation" $
      withStdin "⟦ a ↦ Φ.vo, b ↦ ⟦⟧ ⟧" $
        testCLIFailed
          ["match", "--pattern=⟦ 𝐵1, a ↦ Φ.vo, 𝐵2 ⟧"]
          ["The --pattern holds two binding metas in one formation"]

    it "matches two binding metas around a binding with --preserve-order" $
      withStdin "⟦ m ↦ ⟦ ka ↦ Φ.zu, we ↦ ⟦⟧ ⟧ ⟧" $
        testCLISucceeded
          ["match", "--preserve-order", "--flat", "--pattern=⟦ 𝐵1, ka ↦ Φ.zu, 𝐵2 ⟧"]
          ["B1 >> ⟦⟧\nB2 >> ⟦ we ↦ ⟦⟧ ⟧"]

    it "does not match a binding out of its place with --preserve-order" $
      withStdin "⟦ we ↦ Φ.vo, ka ↦ Φ.zu ⟧" $
        testCLIFailed
          ["match", "--preserve-order", "--pattern=⟦ ka ↦ Φ.zu, 𝐵1 ⟧"]
          ["Provided pattern was not matched"]

    it "prints many substitutions" $
      withStdin "[[ x -> Q.x, y -> Q.y ]]" $
        testCLISucceeded ["match", "--pattern=Q.!t"] ["t >> x\n------\nt >> y"]

    it "refuses a length compared with a literal that does not fit into Int" $
      withStdin "[[ a -> $, b -> Q ]]" $
        testCLIFailed
          ["match", "--pattern=[[ !B1 ]]", "--when=eq(length(!B1),18446744073709551618)"]
          ["compares a number with an expression"]

    it "builds substitutions with conditions" $
      withStdin "[[ x -> Q.y ]].x" $
        testCLISucceeded
          ["match", "--pattern=[[ !t1 -> Q.y, !B1 ]].!t1", "--when=eq(length(!B1),0)"]
          ["B1 >> ⟦⟧\nt1 >> x"]

    it "builds with condition from file" $
      testCLISucceeded
        ["match", "--pattern=[[ !B1 ]]", "--when=eq(length(!B1),1)", resource "foo.phi"]
        ["B1 >> ⟦ foo ↦ Φ.org.eolang.x ⟧"]

    it "keeps an 'or' met when a raising item comes first" $
      withStdin "[[ s -> [[ q -> ? ]] ]]" $
        testCLISucceeded
          ["match", "--flat", "--pattern=[[ s -> !e1 ]]", "--when=or(matches(\"x\", !e1), eq(1,1))"]
          ["e1 >> ⟦ q ↦ ∅ ⟧"]

    it "keeps an 'or' met when a raising item comes last" $
      withStdin "[[ s -> [[ q -> ? ]] ]]" $
        testCLISucceeded
          ["match", "--flat", "--pattern=[[ s -> !e1 ]]", "--when=or(eq(1,1), matches(\"x\", !e1))"]
          ["e1 >> ⟦ q ↦ ∅ ⟧"]

    it "logs a raising 'or' item as not met" $
      withStdin "[[ s -> [[ q -> ? ]] ]]" $
        testCLISucceeded
          [ "match"
          , "--log-level=debug"
          , "--pattern=[[ s -> !e1 ]]"
          , "--when=or(matches(\"x\", !e1), eq(1,1))"
          ]
          ["raised and was treated as not met"]

    it "rejects an anonymous meta in --when" $
      withStdin "[[ x -> Q.y ]]" $
        testCLIFailed
          ["match", "--pattern=[[ !B ]]", "--when=eq(length(!B),1)"]
          ["[ERROR]: Anonymous meta '!B' cannot be referenced in --when"]

    it "rejects a named meta in --when the pattern does not bind" $
      withStdin "[[ x -> Q.y ]]" $
        testCLIFailed
          ["match", "--pattern=[[ !B1 ]]", "--when=eq(length(!B2),1)"]
          [ "[ERROR]: The --when condition reads the meta '!B2' it never binds, since neither --pattern binds it"
          ]

    describe "disjoint in --when" $
      forM_
        [
          ( "accepts a single attribute and binding"
          , "⟦ a ↦ ⟦ b ↦ ∅ ⟧ ⟧"
          , "disjoint(zzz, !B1)"
          , ["B1 >> ⟦ a ↦ ⟦ b ↦ ∅ ⟧ ⟧", "------", "B1 >> ⟦ b ↦ ∅ ⟧"]
          )
        ,
          ( "filters formations with any of the listed attributes"
          , "⟦ a ↦ ⟦ λ ⤍ L_fun, b ↦ ∅ ⟧, c ↦ ⟦ Δ ⤍ 00-, d ↦ ∅ ⟧, e ↦ ⟦ f ↦ ∅ ⟧ ⟧"
          , "disjoint([λ, Δ, a], [!B1])"
          , ["B1 >> ⟦ f ↦ ∅ ⟧"]
          )
        ]
        ( \(description, source, condition, expected) -> it description $ do
            actual <-
              withStdin source $
                withStdout
                  (try (runCLI ["match", "--pattern=⟦ !B1 ⟧", "--when=" ++ condition]) :: IO (Either ExitCode ()))
            unless (actual == (unlines expected, Right ())) $
              expectationFailure ("The condition did not return the expected matches, got " ++ show actual)
        )

    it "fails on parsing --when condition" $
      withStdin "[[]]" $
        testCLIFailed
          ["match", "--pattern=[[!B]]", "--when=hello"]
          ["[ERROR]: Couldn't parse given condition"]

    it "fails on empty substitutions" $
      withStdin "Q.x.y" $
        testCLIFailed
          ["match", "--pattern=$.!t"]
          ["[ERROR]"]

  describe "CmdException Show instance" $
    forM_
      [ ("InvalidCLIArguments", InvalidCLIArguments "bad flag", "Invalid set of arguments: bad flag")
      ,
        ( "CouldNotReadFromStdin"
        , CouldNotReadFromStdin "broken pipe"
        , "Could not read input from stdin\nReason: broken pipe"
        )
      , ("CouldNotDataize", CouldNotDataize, "Could not dataize given expression")
      ,
        ( "CouldNotPrintExpressionInXMIR"
        , CouldNotPrintExpressionInXMIR
        , "Could not print expression with --output=xmir, only expression printing is allowed"
        )
      ,
        ( "EmptySubstsOnMatch"
        , EmptySubstsOnMatch
        , "Provided pattern was not matched, no substitutions are built"
        )
      ,
        ( "VersionMismatch"
        , VersionMismatch "1.2.3" "4.5.6"
        , "Version mismatch: --pin requires '1.2.3', but this is phino 4.5.6"
        )
      ,
        ( "CouldNotCompile"
        , CouldNotCompile "The rule 'q' cannot be compiled, since it is odd"
        , "The rule 'q' cannot be compiled, since it is odd"
        )
      ,
        ( "StaleEngine"
        , StaleEngine
        , "The compiled rules are stale, since the rules of phino changed after 'phino compile', so run it again and rebuild"
        )
      ]
      ( \(desc, exception, expected) ->
          it (desc ++ " renders its message") $ do
            show exception `shouldBe` expected
            displayException exception `shouldBe` expected
      )

  describe "IOFormat Show instance" $
    forM_
      [ ("XMIR", XMIR, "xmir")
      , ("PHI", PHI, "phi")
      , ("LATEX", LATEX, "latex")
      ]
      ( \(desc, format, expected) ->
          it (desc ++ " renders as " ++ expected) $
            show format `shouldBe` expected
      )

  describe "--monoform" $ do
    forM_
      [ ("rewrite", ["rewrite", "--monoform"])
      , ("dataize", ["dataize", "--monoform"])
      , ("morph", ["morph", "--monoform"])
      , ("match", ["match", "--monoform", "--pattern=[[ !B ]]"])
      ]
      ( \(command, args) ->
          it (command ++ " rejects a program mixing ASCII and Unicode symbols") $
            withStdin "⟦ x -> ? ]]" $
              testCLIFailed
                args
                ["The ASCII symbol \"->\" at 1:5 mixes with the Unicode \"⟦\" at 1:1, while --monoform is set"]
      )
    it "merge rejects a program mixing ASCII and Unicode symbols" $
      withTempFileContent "monoformXXXXXX.phi" "⟦ x -> ? ]]" $ \path ->
        testCLIFailed
          ["merge", "--monoform", path]
          ["The ASCII symbol \"->\" at 1:5 mixes with the Unicode \"⟦\" at 1:1, while --monoform is set"]
    forM_
      [
        ( "rewrite accepts a program spelled in ASCII alone"
        , "[[ x -> ? ]]"
        , ["rewrite", "--monoform"]
        , "⟦ x ↦ ∅ ⟧"
        )
      ,
        ( "rewrite accepts a program spelled in Unicode alone"
        , "⟦ x ↦ ∅ ⟧"
        , ["rewrite", "--monoform"]
        , "⟦ x ↦ ∅ ⟧"
        )
      ,
        ( "rewrite accepts a program mixing ASCII and Unicode symbols without --monoform"
        , "⟦ x -> ? ]]"
        , ["rewrite"]
        , "⟦ x ↦ ∅ ⟧"
        )
      ,
        ( "dataize accepts a program spelled in ASCII alone"
        , "[[ D> 01- ]]"
        , ["dataize", "--monoform"]
        , "01-"
        )
      ,
        ( "morph accepts a program spelled in ASCII alone"
        , "[[ x -> ? ]]"
        , ["morph", "--monoform"]
        , "⟦ x ↦ ∅ ⟧"
        )
      ,
        ( "match accepts a program spelled in ASCII alone"
        , "[[ x -> ? ]]"
        , ["match", "--monoform", "--pattern=[[ !B ]]"]
        , "B >> ⟦ x ↦ ∅ ⟧"
        )
      ]
      (\(desc, input, args, expected) -> it desc (withStdin input (testCLISucceeded args [expected])))
    it "merge accepts programs spelled in ASCII alone" $
      withTempFileContent "monoformXXXXXX.phi" "[[ x -> ? ]]" $ \path ->
        testCLISucceeded ["merge", "--monoform", path] ["⟦ x ↦ ∅ ⟧"]
    it "rewrite names --monoform in its help" $
      testCLISucceeded ["rewrite", "--help"] ["--monoform"]

  describe "prepareIO" $ do
    it "forces UTF-8 on the file system encoding, whatever the locale" $ do
      prepareIO
      enc <- getFileSystemEncoding
      textEncodingName enc `shouldBe` "UTF-8"
    it "forces UTF-8 on stderr, whatever the locale" $ do
      prepareIO
      enc <- hGetEncoding stderr
      maybe (expectationFailure "stderr has no encoding") (("UTF-8" `shouldBe`) . textEncodingName) enc
