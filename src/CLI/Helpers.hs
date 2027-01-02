-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

module CLI.Helpers where

import AST
import Abridge (abridged)
import CLI.Types
import CLI.Validators (invalidCLIArguments)
import CST (EXPRESSION)
import Canonizer (CanonState, canonize, canonizeExpr, canonizeExpression, emptyCanon, lambdaNames)
import Compiled (compiled)
import Control.Exception
import Control.Monad (mfilter, unless, when, zipWithM, (>=>))
import qualified Data.ByteString as BS
import Data.Char (isDigit)
import Data.Functor ((<&>))
import Data.IORef
import Data.List (intercalate, nub)
import qualified Data.Map.Strict as M
import Data.Maybe
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import Data.Time (getZonedTime)
import Data.Tuple (swap)
import Data.Version (showVersion)
import qualified Data.Yaml as Yaml
import Deps
  ( DraftEvalFunc
  , Evaluation (EvBlown, EvFiring, EvHeader, EvRun, EvTimeout)
  , Header (Header)
  , Judgment
  , SaveEvalFunc
  , SaveStepFunc
  , State
  , World (World)
  , committed
  , dontDraftEval
  , draftEvalWith
  , draftEvalXml
  , emptyNesting
  , emptyProgress
  , emptyProtocol
  , endEvalWith
  , endEvalXml
  , profiling
  , progressed
  , resited
  , saveStep
  , textMinutes
  )
import Encoding
import Engine (Engine, fresh, yaml)
import Files (ensuredFile, overwrite)
import qualified Filter as F
import Functions (buildFunctions, execFunctions)
import GHC.Clock (getMonotonicTime)
import LaTeX
  ( LatexContext (LatexContext)
  , defaultMeetLength
  , defaultMeetPopularity
  , expressionToLaTeX
  , latexMinutes
  , rewrittensToLatex
  , tersely
  )
import Lambdas (Lambda (_alias), Lambdas, emptyLambdas, matched, readLambdas, sized, taken)
import Lining (LineFormat (COMPACT, SINGLELINE))
import Locator (LocatorException, locatedExpression, withLocatedExpression)
import Logger
import Matcher (Order (..), crowded)
import Morph
  ( ReduceContext (..)
  , ReduceException (..)
  , emptyState
  , halted
  , insideUniverse
  , lodging
  , supervised
  )
import Parser (Form, parseExpressionThrows, parseExpressionThrows')
import Paths_phino (version)
import qualified Printer as P
import qualified Random as R
import Rewriter (Rewritten, Rewrittens', stepHeaders)
import Sugar (SugarType (SALTY, SWEET), withoutRho)
import System.Directory
  ( createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , listDirectory
  , removeFile
  )
import System.FilePath (splitExtension, takeDirectory, (</>))
import System.IO (Handle, IOMode (WriteMode), getContents', hClose, hSetEncoding, openFile, utf8)
import Terse (Dialect, draftTerse, emptyTerse, endTerse, plainly)
import Text.Printf (printf)
import Watch (Deadline, Overrun (..), watch, watched)
import XMIR
  ( Atoms
  , expressionToXMIR
  , gitRevision
  , parseXMIRThrows
  , printXMIR
  , renameAtoms
  , xmirAtoms
  , xmirToPhi
  )
import Yaml (normalizationRules)
import qualified Yaml as Y

justMeetPopularity :: Maybe Int -> Int
justMeetPopularity = fromMaybe defaultMeetPopularity

justMeetLength :: Maybe Int -> Int
justMeetLength = fromMaybe defaultMeetLength

isStepFileName :: FilePath -> Bool
isStepFileName name = length base == 5 && all isDigit base && ext `elem` [".phi", ".xmir", ".tex"]
  where
    (base, ext) = splitExtension name

clearedStepsDir :: Maybe FilePath -> IO ()
clearedStepsDir Nothing = pure ()
clearedStepsDir (Just dir) = do
  exists <- doesDirectoryExist dir
  when exists (listDirectory dir >>= mapM_ removedIfStepFile)
  where
    removedIfStepFile :: FilePath -> IO ()
    removedIfStepFile name = when (isStepFileName name) (removedFile (dir </> name))
    removedFile :: FilePath -> IO ()
    removedFile path = do
      isFile <- doesFileExist path
      when isFile (removeFile path)

saveStepFunc ::
  Maybe FilePath -> PrintContext -> [Expression] -> [Expression] -> Expression -> IO SaveStepFunc
saveStepFunc stepsDir ctx@PrintCtx{..} included excluded start = do
  clearedStepsDir stepsDir
  counter <- newIORef (0 :: Int)
  names <- newIORef =<< seeded
  let ioToExt :: String
      ioToExt
        | _outputFormat == LATEX = "tex"
        | otherwise = show _outputFormat
      render :: Expression -> IO String
      render expr = do
        visible <- shown expr
        if _canonize
          then atomicModifyIORef' names (swap . canonizeExpression visible) >>= printCanonized ctx visible
          else printAnswer ctx visible
      save :: SaveStepFunc
      save expr = do
        step <- atomicModifyIORef' counter (\value -> (value + 1, value + 1))
        saveStep stepsDir ioToExt render step expr
  pure save
  where
    shown :: Expression -> IO Expression
    shown expr = F.exclude' expr excluded >>= (`F.include'` included)
    seeded :: IO CanonState
    seeded
      | _canonize && isJust stepsDir =
          (snd . (`canonizeExpression` emptyCanon) <$> shown start)
            `catch` (\(_ :: LocatorException) -> pure emptyCanon)
      | otherwise = pure emptyCanon

withEvalFunc ::
  forall a.
  Maybe FilePath -> Maybe FilePath -> Bool -> Bool -> PrintContext -> (SaveEvalFunc -> IO a) -> IO a
withEvalFunc = withSymbolicEval emptyLambdas

withSymbolicEval ::
  forall a.
  Lambdas ->
  Maybe FilePath ->
  Maybe FilePath ->
  Bool ->
  Bool ->
  PrintContext ->
  (SaveEvalFunc -> IO a) ->
  IO a
withSymbolicEval lambdas xml text profile terse ctx action = withSymbolicEval' lambdas xml text profile terse ctx (tracked >=> action)
  where
    tracked :: SaveEvalFunc -> IO SaveEvalFunc
    tracked record = do
      enabled <- logging INFO
      if enabled
        then do
          cursor <- newIORef . emptyProgress =<< getMonotonicTime
          pure (progressed cursor 5 (flattened ctx) record)
        else pure record

withEvalFunc' ::
  forall a.
  Maybe FilePath -> Maybe FilePath -> Bool -> Bool -> PrintContext -> (SaveEvalFunc -> IO a) -> IO a
withEvalFunc' = withSymbolicEval' emptyLambdas

withSymbolicEval' ::
  forall a.
  Lambdas ->
  Maybe FilePath ->
  Maybe FilePath ->
  Bool ->
  Bool ->
  PrintContext ->
  (SaveEvalFunc -> IO a) ->
  IO a
withSymbolicEval' lambdas xml text profile terse ctx action =
  markedUp
    xml
    ( \marked -> plain text (\lined -> action (committed (\record -> (>>) <$> marked record <*> lined record)))
    )
  where
    markedUp :: Maybe FilePath -> (DraftEvalFunc -> IO a) -> IO a
    markedUp Nothing go = go dontDraftEval
    markedUp (Just file) go = do
      logDebug
        (printf "The option '--protocol' is specified, every firing will be recorded in '%s' as XML" file)
      cursor <- newIORef emptyNesting
      began <- getMonotonicTime
      bracket (opened file) (\protocol -> endEvalXml protocol cursor began `finally` hClose protocol) $ \protocol ->
        go (draftEvalXml protocol cursor (flattened ctx))
    displayed :: Evaluation -> Evaluation
    displayed (EvFiring depth key judgment site) = EvFiring depth (fromMaybe key (matched lambdas key >>= _alias)) judgment site
    displayed report = report
    plain :: Maybe FilePath -> (DraftEvalFunc -> IO a) -> IO a
    plain Nothing go = go dontDraftEval
    plain (Just file) go
      | terse = do
          logDebug
            ( printf
                "The options '--minutes' and '--terse' are specified, every new symbol will be recorded in '%s'"
                file
            )
          cursor <- newIORef emptyTerse
          bracket (opened file) (\protocol -> endTerse protocol cursor dialect `finally` hClose protocol) $ \protocol ->
            go (draftTerse protocol cursor dialect . displayed)
    plain (Just file) go = do
      logDebug
        (printf "The option '--minutes' is specified, every firing will be recorded in '%s' as text" file)
      cursor <- newIORef emptyProtocol
      began <- getMonotonicTime
      stamps <- if profile then Just <$> profiling else pure Nothing
      let format = if ctx._outputFormat == LATEX then latexMinutes else textMinutes
      bracket
        (opened file)
        (\protocol -> endEvalWith format protocol cursor began `finally` hClose protocol)
        ( \protocol -> go (draftEvalWith format protocol cursor (flattened ctx) (salted ctx) stamps . displayed)
        )
    dialect :: Dialect
    dialect
      | ctx._outputFormat == LATEX = tersely (shaped compact) (printCtxToLatexCtx compact)
      | otherwise = plainly (flattened' COMPACT compact)
    compact :: PrintContext
    compact = case ctx of PrintCtx{_sugar = _, _hideRho = _, ..} -> PrintCtx{_sugar = SWEET, _hideRho = True, ..}
    opened :: FilePath -> IO Handle
    opened file = do
      createDirectoryIfMissing True (takeDirectory file)
      protocol <- openFile file WriteMode
      hSetEncoding protocol utf8
      pure protocol

lambdasOf :: Maybe FilePath -> IO Lambdas
lambdasOf Nothing = do
  logDebug "The option '--symbolic' is not specified, no λ function can be fired"
  pure emptyLambdas
lambdasOf (Just file) = do
  logDebug (printf "The option '--symbolic' is specified, reading the λ functions from '%s'" file)
  ensuredFile file >>= readLambdas

started :: Expression -> ReduceContext -> IO ()
started expr ctx = modifyIORef' ctx._minted (max (taken expr))

heading :: SaveEvalFunc -> PrintContext -> Judgment -> Expression -> IO ()
heading record ctx judgment locator =
  record . EvRun judgment . T.pack =<< flattened ctx locator

flattened :: PrintContext -> Expression -> IO String
flattened = flattened' SINGLELINE

flattened' :: LineFormat -> PrintContext -> Expression -> IO String
flattened' line ctx@PrintCtx{..} expr =
  pure (P.printExpressionWith (shaped ctx) expr (_sugar, UNICODE, line, _margin))

shaped :: PrintContext -> SugarType -> EXPRESSION -> EXPRESSION
shaped ctx@PrintCtx{..} sugar = maybe id (abridged _abridgedData) _abridged . hidden ctx sugar

salted :: PrintContext -> Expression -> IO String
salted ctx = flattened ctx{_sugar = SALTY}

headerOf ::
  [String] -> Maybe FilePath -> T.Text -> Expression -> Maybe FilePath -> Lambdas -> IO Header
headerOf args file input expr table lambdas = do
  now <- getZonedTime
  pure
    ( Header
        (showVersion version)
        (mfilter (/= "UNKNOWN") (Just gitRevision))
        now
        args
        (World file (length (T.lines input)) (BS.length (encodeUtf8 input)) (tops expr) (bindings expr))
        ((,sized lambdas) <$> table)
    )
  where
    tops :: Expression -> Int
    tops (ExFormation bds) = length [attr | BiTau attr _ <- bds]
    tops _ = 0
    bindings :: Expression -> Int
    bindings (ExFormation bds) = length bds + sum [bindings inner | BiTau _ inner <- bds]
    bindings (ExApplication inner (ArTau _ arg)) = bindings inner + bindings arg
    bindings (ExDispatch inner _) = bindings inner
    bindings (ExPhiMeet _ _ inner) = bindings inner
    bindings (ExPhiAgain _ _ inner) = bindings inner
    bindings _ = 0

embarked ::
  forall answer.
  ReduceContext ->
  Expression ->
  (Expression -> answer) ->
  IO () ->
  IO (answer, [Rewritten], State) ->
  IO (answer, [Rewritten], State)
embarked ctx universe residual preamble run = try (supervised ctx preamble) >>= either parked (const run)
  where
    parked :: ReduceException -> IO (answer, [Rewritten], State)
    parked (OutOfSteps _)
      | ctx._partial =
          (,[(universe, Nothing)],emptyState) . residual <$> locatedExpression ctx._locator universe
    parked failure = throwIO failure

aimed ::
  PrintContext ->
  Judgment ->
  Header ->
  Maybe String ->
  Expression ->
  ReduceContext ->
  IO (IO (), Expression, ReduceContext)
aimed printCtx judgment header Nothing expr ctx =
  pure
    ( headed
        ctx._saveEval
        printCtx
        judgment
        ctx._locator
        (ctx._saveEval . EvHeader header ctx._locator =<< locatedExpression ctx._locator expr)
    , expr
    , ctx
    )
aimed printCtx judgment header (Just src) expr@(ExFormation bds) ctx = do
  target <-
    bounded
      ctx._deadline
      ctx._maxMemory
      (parseExpressionThrows src >>= \term -> term <$ evaluate (countNodes term))
  logDebug
    ( printf
        "The option '--inside' is specified, reducing '%s' inside the given universe"
        (P.printExpression target)
    )
  held <- newIORef []
  let ahead = ctx{_saveEval = \record -> unless (stopping record) (modifyIORef' held (record :))}
  prepared <- try (supervised ahead (insideUniverse target expr ahead))
  case prepared of
    Left (OutOfSteps budget) | ctx._partial -> do
      attr <- lodging ctx
      let site = ExDispatch ExRoot attr
          aiming = ctx{Morph._locator = site, _site = site}
      pure
        ( announcement target held aiming >> halted aiming budget
        , ExFormation (BiTau attr target : bds)
        , aiming
        )
    Left (OutOfSteps budget) -> pure (announcement target held ctx >> halted ctx budget, expr, ctx)
    Left failure -> pure (announcement target held ctx >> throwIO failure, expr, ctx)
    Right (universe, aiming, _) ->
      pure
        ( announcement target held aiming
        , universe
        , aiming
            { _site = aiming._locator
            , _opened = Just (ctx._nesting, judgment, aiming._locator)
            , _saveEval = ctx._saveEval
            }
        )
  where
    stopping :: Evaluation -> Bool
    stopping EvTimeout{} = True
    stopping EvBlown{} = True
    stopping _ = False
    announcement :: Expression -> IORef [Evaluation] -> ReduceContext -> IO ()
    announcement target held aiming = do
      headed
        ctx._saveEval
        printCtx
        judgment
        aiming._locator
        (ctx._saveEval (EvHeader header aiming._locator target))
      mapM_ (ctx._saveEval . resited ctx._site aiming._locator) . reverse =<< readIORef held
aimed _ _ _ (Just _) expr _ =
  invalidCLIArguments
    ( printf
        "The option --inside requires the input expression to be a formation, but given: %s"
        (P.printExpression expr)
    )

headed :: SaveEvalFunc -> PrintContext -> Judgment -> Expression -> IO () -> IO ()
headed record ctx judgment locator announced = mask $ \restore -> do
  outcome <- try (restore announced)
  heading record ctx judgment locator
  either (\overrun -> throwIO (overrun :: Overrun)) pure outcome

readInput :: Maybe FilePath -> IO String
readInput inputFile' =
  withoutBOM <$> case inputFile' of
    Just pth -> do
      logDebug (printf "Reading from file: '%s'" pth)
      readFile =<< ensuredFile pth
    Nothing -> do
      logDebug "Reading from stdin"
      getContents' `catch` (\(e :: IOException) -> throwIO (CouldNotReadFromStdin (show e)))

withoutBOM :: String -> String
withoutBOM ('\xFEFF' : rest) = rest
withoutBOM input = input

parseInput :: String -> IOFormat -> Form -> IO Expression
parseInput phi PHI form = parseExpressionThrows' form phi
parseInput xmir XMIR _ = parseXMIRThrows xmir >>= xmirToPhi
parseInput _ LATEX _ = invalidCLIArguments "LaTeX cannot be used as input format"

loaded :: Maybe FilePath -> IOFormat -> Form -> IO (T.Text, Expression, Atoms)
loaded file format form = do
  input <- evaluate . T.pack =<< readInput file
  (expr, atoms) <- parseInputWithAtoms (T.unpack input) format form
  (input, expr, atoms) <$ evaluate (countNodes expr)

bounded :: Maybe Deadline -> Maybe Int -> IO a -> IO a
bounded deadline cap action = do
  sentry <- watch
  handle (\(Overrun budget) -> throwIO (OutOfSteps budget)) (watched sentry deadline cap action)

parseInputWithAtoms :: String -> IOFormat -> Form -> IO (Expression, Atoms)
parseInputWithAtoms xmir XMIR _ = do
  doc <- parseXMIRThrows xmir
  (,) <$> xmirToPhi doc <*> xmirAtoms doc
parseInputWithAtoms input format form = (,M.empty) <$> parseInput input format form

printRewrittens :: PrintContext -> Rewrittens' -> IO String
printRewrittens ctx@PrintCtx{..} rewrittens@(chain, _)
  | _outputFormat == LATEX && _sequence = rewrittensToLatex rewrittens (printCtxToLatexCtx ctx)
  | _canonize =
      withHeaders <$> zipWithM (printCanonized ctx) (map fst chain) (map fst (canonize chain))
  | otherwise = withHeaders <$> mapM (printAnswer ctx . fst) chain
  where
    withHeaders :: [String] -> String
    withHeaders rendered
      | _headers && _sequence = intercalate "\n" (zipWith prefixed (stepHeaders chain) rendered)
      | otherwise = intercalate "\n" rendered
      where
        prefixed :: String -> String -> String
        prefixed = printf "\n%s\n%s"

printAnswer :: PrintContext -> Expression -> IO String
printAnswer ctx@PrintCtx{..} expr
  | _canonize = printCanonized ctx expr (canonizeExpr expr)
  | otherwise = printFocused ctx expr

printCanonized :: PrintContext -> Expression -> Expression -> IO String
printCanonized ctx@PrintCtx{..} expr canonized =
  printFocused
    ctx{_xmirCtx = renameAtoms (zip (lambdaNames expr) (lambdaNames canonized)) _xmirCtx}
    canonized

printFocused :: PrintContext -> Expression -> IO String
printFocused ctx@PrintCtx{..} expr
  | _focus == ExRoot = printInFormat ctx expr
  | otherwise = locatedExpression _focus expr >>= printExpression ctx

filteredAt ::
  Expression -> Expression -> [Expression] -> [Expression] -> Expression -> IO Expression
filteredAt locator universe excluded included answer = do
  placed <- withLocatedExpression locator answer universe
  shown <- F.exclude' placed excluded >>= (`F.include'` included)
  locatedExpression locator shown

printExpression :: PrintContext -> Expression -> IO String
printExpression ctx@PrintCtx{..} ex = case _outputFormat of
  PHI -> pure (printPhi ctx ex)
  XMIR -> throwIO CouldNotPrintExpressionInXMIR
  LATEX -> pure (expressionToLaTeX ex (printCtxToLatexCtx ctx))

printInFormat :: PrintContext -> Expression -> IO String
printInFormat ctx@PrintCtx{..} expr = case _outputFormat of
  PHI -> pure (printPhi ctx expr)
  XMIR -> expressionToXMIR expr _xmirCtx <&> printXMIR
  LATEX -> pure (expressionToLaTeX expr (printCtxToLatexCtx ctx))

printPhi :: PrintContext -> Expression -> String
printPhi PrintCtx{..} expr = P.printExpression' (if _hideRho then rholess expr else expr) (_sugar, UNICODE, _line, _margin)
  where
    rholess :: Expression -> Expression
    rholess (ExFormation bds) = ExFormation [binding bd | bd <- bds, not (rho bd)]
    rholess (ExDispatch inner attr) = ExDispatch (rholess inner) attr
    rholess (ExApplication inner (ArTau AtRho _)) = rholess inner
    rholess (ExApplication inner (ArTau attr arg)) = ExApplication (rholess inner) (ArTau attr (rholess arg))
    rholess (ExPhiMeet prefix idx inner) = ExPhiMeet prefix idx (rholess inner)
    rholess (ExPhiAgain prefix idx inner) = ExPhiAgain prefix idx (rholess inner)
    rholess other = other
    binding :: Binding -> Binding
    binding (BiTau attr inner) = BiTau attr (rholess inner)
    binding other = other
    rho :: Binding -> Bool
    rho (BiTau AtRho _) = True
    rho (BiVoid AtRho) = True
    rho _ = False

hidden :: PrintContext -> SugarType -> EXPRESSION -> EXPRESSION
hidden PrintCtx{..} sugar
  | _hideRho = withoutRho sugar
  | otherwise = id

printCtxToLatexCtx :: PrintContext -> LatexContext
printCtxToLatexCtx PrintCtx{..} =
  LatexContext
    _sugar
    _line
    _margin
    _nonumber
    _compress
    _canonize
    _meetPopularity
    _meetLength
    _focus
    _expression
    _label
    _meetPrefix
    _headers
    _hideRho

getRules :: Order -> Bool -> Bool -> [FilePath] -> IO [Y.Rule]
getRules order normalize shuffle rules = do
  ordered <- (++) <$> builtin <*> custom
  if shuffle
    then do
      logDebug "The --shuffle option is provided, rules are used in random order"
      R.shuffle ordered
    else pure ordered
  where
    builtin :: IO [Y.Rule]
    builtin
      | normalize = do
          logDebug
            ( printf
                "The --normalize option is provided, %d built-it normalization rules are used"
                (length normalizationRules)
            )
          pure normalizationRules
      | otherwise = pure []
    custom :: IO [Y.Rule]
    custom
      | null rules = do
          logDebug "No --rule option is provided, no user rules are used"
          pure []
      | otherwise = do
          logDebug (printf "Using rules from files: [%s]" (intercalate ", " rules))
          yamls <- mapM ensuredFile (nub rules)
          mapM (loadRule >=> validateRewriteRule order) yamls

loadRule :: FilePath -> IO Y.Rule
loadRule file =
  catch (Y.yamlRule file) reportInvalidRule
  where
    reportInvalidRule :: Yaml.ParseException -> IO Y.Rule
    reportInvalidRule err =
      invalidCLIArguments
        ( printf
            "Could not load rule from '%s'\n%s"
            file
            (Y.shiftYamlError (Yaml.prettyPrintParseException err))
        )

validateRewriteRule :: Order -> Y.Rule -> IO Y.Rule
validateRewriteRule order rule
  | order == Unordered && crowded rule.pattern =
      invalidCLIArguments
        ( printf
            "The rule '%s' holds two binding metas in one formation of its pattern, while the bindings of a formation have no order"
            rule.name
        )
  | otherwise =
      let used = maybe [] (map Y.function) rule.where_
       in case filter (\fn -> fn `notElem` (buildFunctions ++ execFunctions)) used of
            (fn : _) -> invalidCLIArguments (printf "Function '%s' in rule '%s' is not supported" fn rule.name)
            [] -> case filter (`elem` execFunctions) used of
              [] -> case filter (\extra -> returned (Y.function extra) /= kind (Y.meta extra)) (fromMaybe [] rule.where_) of
                [] -> pure rule
                (extra : _) ->
                  invalidCLIArguments
                    ( printf
                        "Function '%s' in rule '%s' returns %s, but its meta '%s' is %s"
                        (Y.function extra)
                        rule.name
                        (returned (Y.function extra))
                        (P.printExtraArg (Y.meta extra))
                        (kind (Y.meta extra))
                    )
              (fn : _) ->
                invalidCLIArguments
                  ( printf
                      "Function '%s' in rule '%s' is available only for dataization and morphing, not for rewriting"
                      fn
                      rule.name
                  )
  where
    returned :: String -> String
    returned "random-tau" = "an attribute"
    returned "tau" = "an attribute"
    returned "join" = "bindings"
    returned "dataize" = "bytes"
    returned _ = "an expression"
    kind :: Y.ExtraArgument -> String
    kind (Y.ArgAttribute _) = "an attribute"
    kind (Y.ArgBinding _) = "bindings"
    kind (Y.ArgBytes _) = "bytes"
    kind (Y.ArgExpression _) = "an expression"

printOut :: Maybe FilePath -> String -> IO ()
printOut target content = case target of
  Nothing -> do
    logDebug "The option '--target' is not specified, printing to console..."
    putStrLn content
  Just file -> do
    logDebug (printf "The option '--target' is specified, printing to '%s'..." file)
    overwrite file (content ++ "\n")
    logDebug (printf "The command result was saved in '%s'" file)

engine :: IO Engine
engine = case compiled of
  Nothing -> pure yaml
  Just linked
    | fresh linked ->
        logDebug "The built-in rules run compiled, as 'phino compile' wrote them" >> pure linked
    | otherwise -> throwIO StaleEngine
