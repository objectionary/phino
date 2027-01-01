{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module CLI (prepareIO, runCLI) where

import CLI.Parsers
import CLI.Runners
import CLI.Types
import Control.Exception.Base (SomeException, fromException, handle, throwIO)
import Data.Char (isSpace)
import Data.List (dropWhileEnd, isPrefixOf)
import Data.Version (showVersion)
import Files (ensuredFile)
import GHC.IO.Encoding (setFileSystemEncoding, setLocaleEncoding)
import GHC.IO.Exception (IOErrorType (ResourceVanished))
import Logger
import Options.Applicative
import Paths_phino (version)
import System.Exit (ExitCode (..), exitFailure, exitWith)
import System.IO (hPutStrLn, hSetEncoding, stderr, utf8)
import System.IO.Error (ioeGetErrorType)

prepareIO :: IO ()
prepareIO =
  setLocaleEncoding utf8
    >> setFileSystemEncoding utf8
    >> hSetEncoding stderr utf8

runCLI :: [String] -> IO ()
runCLI args = handle (handler config) $ do
  CliArgs{_pin, _command} <- case parsed of
    Success opts -> pure opts
    Failure failure -> do
      let (msg, code) = renderFailure failure "phino"
      case code of
        ExitSuccess -> do
          -- simpleVersioner / helper leave via ExitSuccess before Success, so
          -- honour --pin / --pin-file here the same way a subcommand does.
          checkPin (pinFromArgs args)
          putStrLn msg
          exitWith code
        _ -> do
          hPutStrLn stderr (prefixFirstLine "[ERROR]: " msg)
          exitWith code
    CompletionInvoked _ -> handleParseResult parsed
  checkPin _pin
  setLogger _command
  case _command of
    CmdRewrite opts -> runRewrite opts
    CmdDataize opts -> runDataize args opts
    CmdMorph opts -> runMorph args opts
    CmdEbnf opts -> runEbnf opts
    CmdExplain opts -> runExplain opts
    CmdMerge opts -> runMerge opts
    CmdMatch opts -> runMatch opts
    CmdSodg opts -> runSodg opts
    CmdCompile opts -> runCompile opts
  where
    parsed = execParserPure defaultPrefs parserInfo args
    config = case parsed of
      Success CliArgs{_command} -> logOptions _command
      _ -> (ERROR, 25)
    prefixFirstLine :: String -> String -> String
    prefixFirstLine _ "" = "Failure"
    prefixFirstLine prefix msg = prefix ++ msg
    handler :: (LogLevel, Int) -> SomeException -> IO ()
    handler (level, lns) e = case fromException e of
      Just ExitSuccess -> pure ()
      Just (ExitFailure _) -> exitFailure
      _ -> case fromException e of
        Just (ioe :: IOError) | ioeGetErrorType ioe == ResourceVanished -> exitWith (ExitFailure 141)
        _ -> do
          logErrorWith level lns (show e)
          exitFailure
    setLogger :: Command -> IO ()
    setLogger cmd = uncurry setLogConfig (logOptions cmd)
    logOptions :: Command -> (LogLevel, Int)
    logOptions cmd = case cmd of
      CmdRewrite OptsRewrite{_logLevel, _logLines} -> (_logLevel, _logLines)
      CmdDataize OptsDataize{_logLevel, _logLines} -> (_logLevel, _logLines)
      CmdMorph OptsMorph{_logLevel, _logLines} -> (_logLevel, _logLines)
      CmdEbnf OptsEbnf{_logLevel, _logLines} -> (_logLevel, _logLines)
      CmdExplain OptsExplain{_logLevel, _logLines} -> (_logLevel, _logLines)
      CmdMerge OptsMerge{_logLevel, _logLines} -> (_logLevel, _logLines)
      CmdMatch OptsMatch{_logLevel, _logLines} -> (_logLevel, _logLines)
      CmdSodg OptsSodg{_logLevel, _logLines} -> (_logLevel, _logLines)
      CmdCompile OptsCompile{_logLevel, _logLines} -> (_logLevel, _logLines)
    checkPin :: Maybe Pin -> IO ()
    checkPin Nothing = pure ()
    checkPin (Just (PinFile file)) = ensuredFile file >>= readFile >>= checkPin . Just . PinVersion . dropWhileEnd isSpace . dropWhile isSpace
    checkPin (Just (PinVersion expected))
      | expected == actual = pure ()
      | otherwise = throwIO (VersionMismatch expected actual)
      where
        actual = showVersion version
    -- Read --pin / --pin-file from argv when the parser never returns Success
    -- (--version, --help). Mutual exclusion of the two flags is enforced on the
    -- Success path only; here the first one wins.
    pinFromArgs :: [String] -> Maybe Pin
    pinFromArgs = go
      where
        go [] = Nothing
        go (a : as)
          | a == "--pin" = case as of
              (v : _) -> Just (PinVersion v)
              [] -> Just (PinVersion "")
          | "--pin=" `isPrefixOf` a = Just (PinVersion (drop 6 a))
          | a == "--pin-file" = case as of
              (f : _) -> Just (PinFile f)
              [] -> Just (PinFile "")
          | "--pin-file=" `isPrefixOf` a = Just (PinFile (drop 11 a))
          | otherwise = go as
