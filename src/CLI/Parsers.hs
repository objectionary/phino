-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module CLI.Parsers where

import CLI.Types
import Data.Char (isDigit, toLower, toUpper)
import Data.List (intercalate)
import Data.Version (showVersion)
import Deps (Duration (..), sized)
import qualified Ebnf
import LaTeX (defaultMeetLength, defaultMeetPopularity)
import Lining (LineFormat (..))
import Logger
import Margin (defaultMargin)
import Must
import Options.Applicative
import Parser (Form (..))
import Paths_phino (version)
import Sugar (SugarType (..))
import Text.Printf (printf)
import Text.Read (readMaybe)

validateIntOption :: (Int -> Bool) -> String -> Int -> ReadM Int
validateIntOption cmp msg num
  | cmp num = return num
  | otherwise = readerError msg

boundedIntOption :: ReadM Int
boundedIntOption = do
  num <- auto :: ReadM Integer
  if num < toInteger (minBound :: Int) || num > toInteger (maxBound :: Int)
    then readerError (printf "value must be between %d and %d" (minBound :: Int) (maxBound :: Int))
    else return (fromInteger num)

optLogLevel :: Parser LogLevel
optLogLevel =
  option
    parseLogLevel
    ( long "log-level"
        <> metavar "LEVEL"
        <> help ("Log level (" <> intercalate ", " (map show [DEBUG, INFO, ERROR, NONE]) <> ")")
        <> value ERROR
        <> showDefault
    )
  where
    parseLogLevel :: ReadM LogLevel
    parseLogLevel = eitherReader $ \lvl -> case map toUpper lvl of
      "DEBUG" -> Right DEBUG
      "INFO" -> Right INFO
      "ERROR" -> Right ERROR
      "ERR" -> Right ERROR
      "NONE" -> Right NONE
      _ -> Left $ "unknown log-level: " <> lvl

optLogLines :: Parser Int
optLogLines =
  option
    (boundedIntOption >>= validateIntOption (>= -1) "--log-lines must be >= -1")
    ( long "log-lines"
        <> metavar "LINES"
        <> help "Amount of lines printed to console per each log operation (0 - print nothing, -1 - no limits)"
        <> value 25
        <> showDefault
    )

optRule :: Parser [FilePath]
optRule = many (strOption (long "rule" <> metavar "[FILE]" <> help "Path to custom rule"))

optInputFormat :: Parser IOFormat
optInputFormat =
  option
    (parseIOFormat "input")
    ( long "input"
        <> metavar "FORMAT"
        <> help "Expression input format (phi, xmir)"
        <> value PHI
        <> showDefault
    )

parseIOFormat :: String -> ReadM IOFormat
parseIOFormat type' = eitherReader $ \format -> case (map toLower format, type') of
  ("xmir", _) -> Right XMIR
  ("phi", _) -> Right PHI
  ("latex", "output") -> Right LATEX
  _ ->
    Left
      ( printf
          "The value '%s' can't be used for '--%s' option, use --help to check possible values"
          format
          type'
      )

optMonoform :: Parser Form
optMonoform =
  flag
    POLYFORM
    MONOFORM
    ( long "monoform"
        <> help
          "Reject a 𝜑-expression that spells some symbols in ASCII and others in Unicode, such as -> inside ⟦ ⟧"
    )

optOutputFormat :: Parser IOFormat
optOutputFormat =
  option
    (parseIOFormat "output")
    ( long "output"
        <> metavar "FORMAT"
        <> help
          ( printf
              "Result and intermediate (see %s option(s)) expressions output format (phi, xmir, latex)"
              _intermediateOptions
          )
        <> value PHI
        <> showDefault
    )

argInputFile :: Parser (Maybe FilePath)
argInputFile = optional (argument str (metavar "FILE" <> help "Path to input file"))

optMaxDepth :: Parser Int
optMaxDepth =
  option
    (boundedIntOption >>= validateIntOption (> 0) "--max-depth must be positive")
    ( long "max-depth"
        <> metavar "DEPTH"
        <> help "Maximum number of rewriting iterations per rule"
        <> value 25
        <> showDefault
    )

optMaxCycles :: Parser Int
optMaxCycles =
  option
    (boundedIntOption >>= validateIntOption (> 0) "--max-cycles must be positive")
    ( long "max-cycles"
        <> metavar "CYCLES"
        <> help "Maximum number of rewriting cycles across all rules"
        <> value 25
        <> showDefault
    )

optMaxSteps :: Parser Int
optMaxSteps =
  option
    (boundedIntOption >>= validateIntOption (> 0) "--max-steps must be positive")
    ( long "max-steps"
        <> metavar "STEPS"
        <> help "Maximum number of nested morphing and dataization steps"
        <> value 1000
        <> showDefault
    )

optMaxFirings :: Parser (Maybe Int)
optMaxFirings =
  optional
    ( option
        (boundedIntOption >>= validateIntOption (> 0) "--max-firings must be positive")
        ( long "max-firings"
            <> metavar "FIRINGS"
            <> help "Maximum number of λ functions the whole run may fire, unlimited unless given"
        )
    )

durationOption :: ReadM Duration
durationOption = do
  given <- str
  case readMaybe given :: Maybe Integer of
    Just _ ->
      Duration given . fromIntegral
        <$> (boundedIntOption >>= validateIntOption (> 0) "--max-seconds must be positive")
    Nothing -> case readMaybe given :: Maybe Double of
      Just span'
        | isNaN span' || isInfinite span' ->
            readerError (printf "--max-seconds must be a finite number, not '%s'" given)
        | span' >= fromIntegral (maxBound :: Int) ->
            readerError (printf "value must be between %d and %d" (minBound :: Int) (maxBound :: Int))
        | span' > 0 -> return (Duration given span')
        | otherwise -> readerError "--max-seconds must be positive"
      Nothing -> readerError (printf "cannot parse '%s' as a number of seconds" given)

optMaxSeconds :: Parser (Maybe Duration)
optMaxSeconds =
  optional
    ( option
        durationOption
        ( long "max-seconds"
            <> metavar "SECONDS"
            <> help "Maximum number of seconds the whole run may take, such as 2 or 0.5, unlimited unless given"
        )
    )

optMaxNodes :: Parser (Maybe Int)
optMaxNodes =
  optional
    ( option
        (boundedIntOption >>= validateIntOption (> 0) "--max-nodes must be positive")
        ( long "max-nodes"
            <> metavar "NODES"
            <> help "Maximum number of nodes the term of the run may grow to, unlimited unless given"
        )
    )

defaultMaxMemory :: Int
defaultMaxMemory = 4 * 1024 * 1024 * 1024

optMaxMemory :: Parser Int
optMaxMemory =
  option
    (eitherReader bytes >>= validateIntOption (> 0) "--max-memory must be positive")
    ( long "max-memory"
        <> metavar "BYTES"
        <> help "Maximum size of the live heap the run may grow to, such as 512M or 8G"
        <> value defaultMaxMemory
        <> showDefaultWith sized
    )
  where
    bytes :: String -> Either String Int
    bytes spelling = case span isDigit spelling of
      (digits@(_ : _), unit) ->
        maybe
          malformed
          (bounded . (read digits *))
          (lookup (map toUpper unit) (zip ["", "K", "M", "G", "T"] (iterate (* 1024) 1)))
      _ -> malformed
    bounded :: Integer -> Either String Int
    bounded num
      | num > toInteger (maxBound :: Int) =
          Left (printf "--max-memory must not exceed %d bytes" (maxBound :: Int))
      | otherwise = Right (fromInteger num)
    malformed :: Either String Int
    malformed = Left "--max-memory must be a number of bytes, optionally ending with K, M, G or T"

optMargin :: Parser Int
optMargin =
  option
    (boundedIntOption >>= validateIntOption (> 0) "--margin must be positive")
    ( long "margin"
        <> help "The maximum right margin for the printed 𝜑-expressions"
        <> value defaultMargin
        <> showDefault
    )

optMeetPopularity :: Parser (Maybe Int)
optMeetPopularity =
  optional
    ( option
        ( boundedIntOption
            >>= validateIntOption (> 0) "--meet-popularity must be positive"
            >>= validateIntOption (<= 100) "--meet-popularity must be <= 100"
        )
        ( long "meet-popularity"
            <> metavar "PERCENTAGE"
            <> help
              ( printf
                  "The minimum popularity of an expression in order to be suitable for \\phinoMeet{}, in percentage (default: %d)"
                  defaultMeetPopularity
              )
        )
    )

optMeetLength :: Parser (Maybe Int)
optMeetLength =
  optional
    ( option
        (boundedIntOption >>= validateIntOption (> 0) "--meet-length must be positive")
        ( long "meet-length"
            <> metavar "NODES"
            <> help
              ( printf
                  "The minimum length of an expression that fits into \\phinoMeet{}, in AST nodes (default: %d)"
                  defaultMeetLength
              )
        )
    )

optDepthSensitive :: Parser Bool
optDepthSensitive =
  switch
    ( long "depth-sensitive"
        <> help
          "Fail if rewriting is not finished after reaching max attempts (see --max-cycles or --max-depth)"
    )

optNonumber :: Parser Bool
optNonumber =
  switch
    (long "nonumber" <> help "Turn off equation auto numbering in LaTeX rendering (see --output option)")

optSequence :: Parser Bool
optSequence =
  switch
    ( long "sequence"
        <> help "Result output contains all intermediate 𝜑-expressions concatenated with EOL"
    )

optHeaders :: Parser Bool
optHeaders =
  switch
    ( long "headers"
        <> help
          "Prefix every intermediate step (see --sequence) with a header line: step number, the rule that produced it, and AST node count before and after that rule"
    )

optCanonize :: Parser Bool
optCanonize = switch (long "canonize" <> help "Rename all functions attached to λ binding with Fn1, Fn2, etc.")

optExpression :: Parser (Maybe String)
optExpression =
  optional
    ( strOption
        ( long "expression"
            <> metavar "NAME"
            <> help "Name for 'phiExpression' element when rendering to LaTeX (see --output option)"
        )
    )

optLabel :: Parser (Maybe String)
optLabel =
  optional
    ( strOption
        ( long "label"
            <> metavar "NAME"
            <> help "Name for 'label' element when rendering to LaTeX (see --output option)"
        )
    )

optMeetPrefix :: Parser (Maybe String)
optMeetPrefix =
  optional
    ( strOption
        ( long "meet-prefix"
            <> metavar "PREFIX"
            <> help
              "Prefix to be inserted before index in \\phinoMeet{} and \\phinoAgain{} LaTeX functions, e.g. \\phinoMeet{foo:1}"
        )
    )

optBreakpoint :: Parser (Maybe FilePath)
optBreakpoint =
  optional
    ( strOption
        ( long "breakpoint"
            <> metavar "FILE"
            <> help
              "The name of the first unmatched rule which leads to stopping entire rewriting process and returning original expression"
        )
    )

optHide :: Parser [String]
optHide =
  many
    ( strOption
        ( long "hide"
            <> metavar "FQN"
            <> help
              "Location of object to exclude from result and intermediate expressions after rewriting. Must be a valid dispatch expression; e.g. Q.org.eolang"
        )
    )

optShow :: Parser [String]
optShow =
  many
    ( strOption
        ( long "show"
            <> metavar "FQN"
            <> help
              "Location of object to include to result and intermediate expressions after rewriting. \
              \Must be a valid dispatch expression; e.g. Q.org.eolang. Unlike --hide, can be used only once"
        )
    )

optLocator :: Parser String
optLocator =
  strOption
    ( long "locator"
        <> metavar "FQN"
        <> help
          "Location of object to rewrite, dataize or morph. Must be a valid dispatch expression; e.g. Q.foo.bar"
        <> value "Q"
        <> showDefault
    )

optFocus :: Parser String
optFocus =
  strOption
    ( long "focus"
        <> metavar "FQN"
        <> help
          "Location of only object to be printed in entire expression. Must be a valid dispatch expression; e.g. Q.foo.bar"
        <> value "Q"
        <> showDefault
    )

optNormalize :: Parser Bool
optNormalize = switch (long "normalize" <> help "Use built-in normalization rules")

optMorph :: Parser Bool
optMorph = switch (long "morph" <> help "Explain built-in morphing rules")

optDataize :: Parser Bool
optDataize = switch (long "dataize" <> help "Explain built-in dataization rules")

optContextualize :: Parser Bool
optContextualize = switch (long "contextualize" <> help "Explain built-in contextualization rules")

optTarget :: Parser (Maybe FilePath)
optTarget =
  optional (strOption (long "target" <> short 't' <> metavar "FILE" <> help "File to save output to"))

optStepsDir :: Parser (Maybe FilePath)
optStepsDir =
  optional
    ( strOption
        ( long "steps-dir"
            <> metavar "FILE"
            <> help "Directory to save intermediate steps during rewriting/dataizing"
        )
    )

optPartial :: Parser Bool
optPartial =
  switch
    ( long "partial"
        <> help
          "Partial evaluation: compute what the known inputs decide and, instead of failing on a λ function that cannot fire (no entry of the --symbolic file answers it), leave it in place and print the residual 𝜑-program"
    )

optAcyclic :: Parser Bool
optAcyclic =
  switch
    ( long "acyclic"
        <> help
          "Stop reducing as soon as the reduction enters a formation it is already inside (fires its λ function or dataizes its φ body again), or one more copy made at the place of the program where the copies it is inside were made, instead of going round until --max-steps runs out, answering a copy of an object binding φ with a fresh symbol and leaving any other term in place the way --partial leaves a λ function that cannot fire"
    )

optMaxLoops :: Parser Int
optMaxLoops =
  option
    (boundedIntOption >>= validateIntOption (>= 0) "--max-loops must be >= 0")
    ( long "max-loops"
        <> metavar "LOOPS"
        <> help
          "Number of times the reduction may enter again a formation like one it is already inside before --acyclic cuts it, so that a recursion stopping after that many rounds is not cut"
        <> value 0
        <> showDefault
    )

optSymbolic :: Parser (Maybe FilePath)
optSymbolic =
  optional
    ( strOption
        ( long "symbolic"
            <> metavar "FILE"
            <> help
              "Path to the YAML file of λ functions this run may fire, each entry keyed by a regular expression \
              \over λ names under \"λ\", naming the operands it brings down to data under \"dataize\", the ones \
              \it reduces to a normal form under \"morph\", the ones it reduces to a normal form and takes the \
              \φ of while it is a formation binding φ alone under \"undress\", the terms it fires through 𝔼 \
              \under \"evaluate\", \
              \the copies one of whose arguments reads to a bare symbol it answers with a fresh symbol under \
              \\"defer\", the terms it keeps with every ρ applied to a dispatch dropped under \"stay\", the terms \
              \it rewrites with rules spelled as in a rule file under \"rewrite\", the terms it keeps with \
              \every datum they hold turned into a fresh symbol under \"symbolize\", the pair of terms whose \
              \bare symbol it casts into the shape of the other under \"cast\", the λ functions that only \
              \raise, whose objects pass every line as they are and join as ⊥, under \"terminators\", and \
              \answering with the term under \"𝑛\", or joining under \"join\" the two sides of a datum of \
              \\"dataize\" into one term, with a fresh symbol where they differ"
        )
    )

optInside :: Parser (Maybe String)
optInside =
  optional
    ( strOption
        ( long "inside"
            <> metavar "EXPRESSION"
            <> help
              "The 𝜑-expression to dataize or morph inside the input expression, which is taken as the universe \
              \Φ: a synthetic binding holding it is prepended to the universe and the locator is aimed at that \
              \binding. Cannot be used together with --locator"
        )
    )

optProtocol :: Parser (Maybe FilePath)
optProtocol =
  optional
    ( strOption
        ( long "protocol"
            <> metavar "FILE"
            <> help
              "File to record every λ function fired during the run as XML, for a program to read: the run at \
              \the top, one block per firing under it, and inside each block the operands it bound and the term \
              \it answered with, with a firing nested in the reduction of an operand one level deeper again"
        )
    )

optMinutes :: Parser (Maybe FilePath)
optMinutes =
  optional
    ( strOption
        ( long "minutes"
            <> metavar "FILE"
            <> help
              "File to record the same tree as --protocol does, as indented text for a person to read; \
              \given together with --protocol, one run writes both files"
        )
    )

optProfile :: Parser Bool
optProfile =
  switch
    ( long "profile"
        <> help
          "Close every record of the --minutes file with a comment holding the milliseconds since the record \
          \above and since the start, the depth of the record, the firings so far, the live heap and the peak memory, \
          \so a slow or memory-hungry spot shows next to the lines that caused it"
    )

optTerse :: Parser Bool
optTerse =
  switch
    ( long "terse"
        <> help
          "Write to the --minutes file nothing but one line per new symbol, telling where it came from, with \
          \the symbols numbered from one in the order they appear; with --output=latex the lines make one LaTeX \
          \environment"
    )

optAbridged :: Parser (Maybe Int)
optAbridged =
  optional
    ( flag'
        64
        ( long "abridged"
            <> help
              "Shorten every 𝜑-expression written to the --protocol and --minutes files: a formation longer \
              \than the width keeps its φ, Δ and λ bindings and folds the rest into a count, as '+34', an \
              \application longer than the width keeps its head and folds its arguments the same way, while \
              \every byte string it writes stays whole; the width is 64 characters unless given as --abridged=WIDTH"
        )
        <|> option
          (boundedIntOption >>= validateIntOption (> 0) "--abridged must be positive")
          (long "abridged" <> metavar "WIDTH" <> internal)
    )

optAbridgedData :: Parser Bool
optAbridgedData =
  switch
    ( long "abridged-data"
        <> help
          "Cut every byte string longer than eight bytes that the --abridged protocol writes to its first \
          \two bytes and its last two with the count of the bytes between them, as '00-00-..(45b)..-FF-EE'"
    )

optShuffle :: Parser Bool
optShuffle = switch (long "shuffle" <> help "Shuffle rules before applying")

optSeed :: Parser Int
optSeed =
  option
    boundedIntOption
    ( long "seed"
        <> metavar "SEED"
        <> help
          "Seed for the random generator that mints fresh synthetic names, making output reproducible across runs"
        <> value 0
        <> showDefault
    )

optSugar :: Parser SugarType
optSugar =
  flag
    SALTY
    SWEET
    ( long "sweet"
        <> help
          ( printf
              "Print result and intermediate (see %s option(s)) 𝜑-expressions using syntax sugar"
              _intermediateOptions
          )
    )

optCheat :: Parser Bool
optCheat =
  switch
    ( long "cheat"
        <> help
          "Let normalization take shortcuts its rules do not spell, such as dropping a ρ applied to a term that already ends with one; the steps then differ from what the rules prescribe"
    )

optHideRho :: Parser Bool
optHideRho =
  switch
    ( long "hide-rho"
        <> help "Remove every ρ binding from result and intermediate 𝜑-expressions for cleaner output"
    )

optSugar' :: Parser SugarType
optSugar' = flag SALTY SWEET (long "sweet" <> help "Print result 𝜑-expression using syntax sugar")

optLineFormat :: Parser LineFormat
optLineFormat =
  flag
    MULTILINE
    SINGLELINE
    ( long "flat"
        <> help
          ( printf
              "Print result and intermediate (see %s option(s)) 𝜑-expressions in one line"
              _intermediateOptions
          )
    )

optLineFormat' :: Parser LineFormat
optLineFormat' = flag MULTILINE SINGLELINE (long "flat" <> help "Print result 𝜑-expression in one line")

optMust :: Parser Must
optMust =
  option
    auto
    ( long "must"
        <> metavar "RANGE"
        <> help
          "Must-rewrite range (e.g., '3', '..5', '3..', '3..5'). Stops execution if number of rewriting cycles is not in range. Use 0 to disable."
        <> value MtDisabled
        <> showDefaultWith show
    )

optOmitListing :: Parser Bool
optOmitListing = switch (long "omit-listing" <> help "Omit full expression listing in XMIR output")

optOmitComments :: Parser Bool
optOmitComments = switch (long "omit-comments" <> help "Omit comments in XMIR output")

optCompress :: Parser Bool
optCompress =
  switch
    ( long "compress"
        <> help "Compress expressions in LaTeX output using \\phinoMeet{} and \\phinoAgain{} functions"
    )

_intermediateOptions :: String
_intermediateOptions = intercalate ", " ["--sequence", "--steps-dir"]

ebnfParser :: Parser Command
ebnfParser = CmdEbnf <$> (OptsEbnf <$> optLogLevel <*> optLogLines <*> output <*> optTarget)
  where
    output =
      option
        (eitherReader parse)
        ( long "output"
            <> metavar "FORMAT"
            <> help "Grammar output format (text, latex)"
            <> value Ebnf.Plain
            <> showDefaultWith (const "text")
        )
    parse name = case map toLower name of
      "text" -> Right Ebnf.Plain
      "latex" -> Right Ebnf.Latex
      _ -> Left (printf "Unknown grammar format '%s', use text or latex" name)

explainParser :: Parser Command
explainParser =
  CmdExplain
    <$> ( OptsExplain
            <$> optLogLevel
            <*> optLogLines
            <*> optRule
            <*> optNormalize
            <*> optMorph
            <*> optDataize
            <*> optContextualize
            <*> optShuffle
            <*> optSeed
            <*> optTarget
        )

dataizeParser :: Parser Command
dataizeParser =
  CmdDataize
    <$> ( OptsDataize
            <$> optLogLevel
            <*> optLogLines
            <*> optInputFormat
            <*> optMonoform
            <*> optOutputFormat
            <*> optSugar
            <*> optHideRho
            <*> optLineFormat
            <*> optOmitListing
            <*> optOmitComments
            <*> optNonumber
            <*> optSequence
            <*> optHeaders
            <*> optCanonize
            <*> optDepthSensitive
            <*> optCheat
            <*> optShuffle
            <*> optSeed
            <*> switch (long "quiet" <> help "Don't print the result of dataization")
            <*> optPartial
            <*> optAcyclic
            <*> optMaxLoops
            <*> optCompress
            <*> optMaxDepth
            <*> optMaxCycles
            <*> optMaxSteps
            <*> optMaxFirings
            <*> optMaxSeconds
            <*> optMaxNodes
            <*> optMaxMemory
            <*> optMargin
            <*> optMeetPopularity
            <*> optMeetLength
            <*> optHide
            <*> optShow
            <*> optLocator
            <*> optFocus
            <*> optExpression
            <*> optLabel
            <*> optMeetPrefix
            <*> optInside
            <*> optStepsDir
            <*> optProtocol
            <*> optMinutes
            <*> optProfile
            <*> optTerse
            <*> optAbridged
            <*> optAbridgedData
            <*> optSymbolic
            <*> argInputFile
        )

morphParser :: Parser Command
morphParser =
  CmdMorph
    <$> ( OptsMorph
            <$> optLogLevel
            <*> optLogLines
            <*> optInputFormat
            <*> optMonoform
            <*> optOutputFormat
            <*> optSugar
            <*> optHideRho
            <*> optLineFormat
            <*> optOmitListing
            <*> optOmitComments
            <*> optNonumber
            <*> optSequence
            <*> optHeaders
            <*> optCanonize
            <*> optDepthSensitive
            <*> optCheat
            <*> optShuffle
            <*> optSeed
            <*> switch (long "quiet" <> help "Don't print the result of morphing")
            <*> optPartial
            <*> optAcyclic
            <*> optMaxLoops
            <*> optCompress
            <*> optMaxDepth
            <*> optMaxCycles
            <*> optMaxSteps
            <*> optMaxFirings
            <*> optMaxSeconds
            <*> optMaxNodes
            <*> optMaxMemory
            <*> optMargin
            <*> optMeetPopularity
            <*> optMeetLength
            <*> optHide
            <*> optShow
            <*> optLocator
            <*> optFocus
            <*> optExpression
            <*> optLabel
            <*> optMeetPrefix
            <*> optInside
            <*> optStepsDir
            <*> optProtocol
            <*> optMinutes
            <*> optProfile
            <*> optTerse
            <*> optAbridged
            <*> optAbridgedData
            <*> optSymbolic
            <*> argInputFile
        )

rewriteParser :: Parser Command
rewriteParser =
  CmdRewrite
    <$> ( OptsRewrite
            <$> optLogLevel
            <*> optLogLines
            <*> optInputFormat
            <*> optMonoform
            <*> optOutputFormat
            <*> optSugar
            <*> optHideRho
            <*> optLineFormat
            <*> optMust
            <*> optNormalize
            <*> optShuffle
            <*> optSeed
            <*> optOmitListing
            <*> optOmitComments
            <*> optDepthSensitive
            <*> optCheat
            <*> switch
              ( long "preserve-order"
                  <> help
                    "Match the bindings of every formation of a --rule pattern by their position, allowing two binding metas in one formation, as hone-maven-plugin needs"
              )
            <*> optNonumber
            <*> switch (long "in-place" <> help "Edit file in-place instead of printing to output")
            <*> switch (long "update" <> help "Skip rewriting if --target file is newer than the input file")
            <*> optSequence
            <*> optHeaders
            <*> optCanonize
            <*> optCompress
            <*> optMaxDepth
            <*> optMaxCycles
            <*> optMargin
            <*> optMeetPopularity
            <*> optMeetLength
            <*> optRule
            <*> optHide
            <*> optShow
            <*> optLocator
            <*> optFocus
            <*> optExpression
            <*> optLabel
            <*> optMeetPrefix
            <*> optBreakpoint
            <*> optTarget
            <*> optStepsDir
            <*> argInputFile
        )

mergeParser :: Parser Command
mergeParser =
  CmdMerge
    <$> ( OptsMerge
            <$> optLogLevel
            <*> optLogLines
            <*> optInputFormat
            <*> optMonoform
            <*> option
              (parseIOFormat "output")
              ( long "output"
                  <> metavar "FORMAT"
                  <> help (printf "Result expression output format (phi, xmir, latex)")
                  <> value PHI
                  <> showDefault
              )
            <*> optSugar'
            <*> optLineFormat'
            <*> optOmitListing
            <*> optOmitComments
            <*> optMargin
            <*> optTarget
            <*> many (argument str (metavar "[FILE]" <> help "Paths to input files"))
            <*> optSeed
        )

matchParser :: Parser Command
matchParser =
  CmdMatch
    <$> ( OptsMatch
            <$> optLogLevel
            <*> optLogLines
            <*> optMonoform
            <*> optSugar'
            <*> optLineFormat'
            <*> optional
              (strOption (long "pattern" <> metavar "EXPRESSION" <> help "Pattern expression to match against"))
            <*> optional
              (strOption (long "when" <> metavar "CONDITION" <> help "Predicate for matched substitutions"))
            <*> switch
              ( long "preserve-order"
                  <> help
                    "Match the bindings of every formation of the --pattern by their position, allowing two binding metas in one formation, as hone-maven-plugin needs"
              )
            <*> argInputFile
            <*> optSeed
        )

sodgParser :: Parser Command
sodgParser =
  CmdSodg
    <$> ( OptsSodg
            <$> optLogLevel
            <*> optLogLines
            <*> optInputFormat
            <*> switch
              ( long "drop-tests"
                  <> help "Drop the unit tests of every object, the attributes named p🌵… or n🌵…, with all they hold"
              )
            <*> argInputFile
        )

compileParser :: Parser Command
compileParser =
  CmdCompile
    <$> ( OptsCompile
            <$> optLogLevel
            <*> optLogLines
            <*> optRule
            <*> strOption
              ( long "target"
                  <> short 't'
                  <> metavar "FILE"
                  <> value "compiled/generated/Compiled.hs"
                  <> showDefault
                  <> help "File to write the Haskell module to"
              )
        )

commandParser :: Parser Command
commandParser =
  hsubparser
    ( command "rewrite" (info rewriteParser (progDesc "Rewrite the 𝜑-expression"))
        <> command "dataize" (info dataizeParser (progDesc "Dataize the 𝜑-expression"))
        <> command "morph" (info morphParser (progDesc "Morph the 𝜑-expression"))
        <> command "ebnf" (info ebnfParser (progDesc "Print the canonical 𝜑 grammar in EBNF"))
        <> command "explain" (info explainParser (progDesc "Explain rules in LaTeX format"))
        <> command
          "merge"
          ( info
              mergeParser
              (progDesc "Merge 𝜑-expressions into single one by merging their top level formations")
          )
        <> command
          "match"
          ( info
              matchParser
              (progDesc "Match 𝜑-expression against provided pattern and build matched substitutions")
          )
        <> command
          "sodg"
          (info sodgParser (progDesc "Print the SODG commands that build the graph of the 𝜑-expression"))
        <> command
          "compile"
          ( info
              compileParser
              (progDesc "Compile the rules into a Haskell module a build with the flag 'compiled' links in")
          )
    )

optPin :: Parser (Maybe Pin)
optPin = optional (PinVersion <$> literal <|> PinFile <$> file)
  where
    literal :: Parser String
    literal =
      strOption
        ( long "pin"
            <> metavar "VERSION"
            <> help "Fail if this version doesn't match the version of phino"
        )
    file :: Parser FilePath
    file =
      strOption
        ( long "pin-file"
            <> metavar "FILE"
            <> help "Fail if the version written in this file doesn't match the version of phino"
        )

cliArgsParser :: Parser CliArgs
cliArgsParser = CliArgs <$> optPin <*> commandParser

parserInfo :: ParserInfo CliArgs
parserInfo =
  info
    (cliArgsParser <**> helper <**> simpleVersioner (showVersion version))
    (fullDesc <> header "Phino - CLI Manipulator of 𝜑-Calculus Expressions")
