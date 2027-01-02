{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE RecordWildCards #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module Parser
  ( expression
  , parseExpression
  , parseExpression'
  , parseExpressionThrows
  , parseExpressionThrows'
  , Form (..)
  , parseAttribute
  , parseAttributeThrows
  , ParserException (..)
  , parseNumber
  , parseNumberThrows
  , parseBinding
  , parseBytes
  , PhiParser (..)
  , phiParser
  )
where

import AST
import Bytes (nonFiniteBts, nonFiniteOf, numToBts, strToBts)
import qualified Control.Applicative as A
import Control.Exception (Exception)
import Control.Monad (unless, when)
import Control.Monad.Trans.State.Strict (evalStateT, put)
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Scientific (scientific, toRealFloat)
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Void
import GHC.Char
import Grammar
import qualified Lexical
import Misc
import Numeric
import Text.Megaparsec
import Text.Megaparsec.Char
import qualified Text.Megaparsec.Char.Lexer as L
import Text.Printf (printf)

data Form = MONOFORM | POLYFORM
  deriving (Eq, Show)

data ParserException
  = CouldNotParseExpression {message :: String}
  | CouldNotParseAttribute {message :: String}
  | CouldNotParseNumber {message :: String}
  deriving (Exception)

data PhiParser = PhiParser
  { _attribute :: Parsec Void T.Text Attribute
  , _binding :: Parsec Void T.Text Binding
  , _expression :: Parsec Void T.Text Expression
  , _string :: Parsec Void T.Text String
  }

phiParser :: PhiParser
phiParser = PhiParser (free attribute) (free binding) (free expression) (free quotedStr)

instance Show ParserException where
  show CouldNotParseExpression{..} = printf "Couldn't parse given phi expression, cause: %s" message
  show CouldNotParseAttribute{..} = printf "Couldn't parse given attribute, cause: %s" message
  show CouldNotParseNumber{..} = printf "Couldn't parse given number to 'Φ.number', cause: %s" message

label' :: Grammar g => g T.Text
label' = lexeme (lexical Lexical.label)

function :: Grammar g => g String
function = lexeme (lexical Lexical.function)

delta :: Grammar g => g String
delta = twofold (symbol "D>") ("Δ ⤍" <$ (symbol "Δ" *> dashedArrow))

lambda :: Grammar g => g String
lambda = twofold (symbol "L>") ("λ ⤍" <$ (symbol "λ" *> dashedArrow))

dashedArrow :: Grammar g => g String
dashedArrow = symbol "⤍"

arrow :: Grammar g => g String
arrow = twofold (symbol "->") (symbol "↦")

global :: Grammar g => g String
global = twofold (ascii 'Q') (symbol "Φ")

ascii :: Char -> Parser String
ascii letter = lexeme (try (pure <$> char letter <* notFollowedBy (satisfy named <|> '_' <$ lambdaOf)))
  where
    named :: Char -> Bool
    named ch = isDigit ch || isAsciiLower ch || ch == '_' || ch == 'φ'
    lambdaOf :: Parser Char
    lambdaOf = whiteSpace >> char ':' >> whiteSpace >> oneOf ['L', 'λ']

metaSuffix :: Parser String
metaSuffix =
  lexeme
    ( many
        ( choice
            [ try (char '-' <* notFollowedBy (char '>'))
            , oneOf ('_' : ['0' .. '9'] ++ ['a' .. 'z'] ++ ['A' .. 'Z'])
            ]
            <?> "meta suffix"
        )
    )

metaVar :: Char -> String -> Parser (Either Slot T.Text)
metaVar ch uni = do
  offset <- getOffset
  suf <- twofold (['!', ch] <$ (char '!' >> char ch)) (T.unpack <$> string (T.pack uni)) >> metaSuffix
  when
    (suf == "0")
    (fail (printf "the meta variable '!%c0' is indexed with zero, while indexes start with one" ch))
  return
    ( if null suf
        then Left (Slot (T.singleton ch) offset)
        else Right (T.pack (ch : suf))
    )

sigma :: Parser Function
sigma = metaVar 'S' "𝜎" >>= either (pure . FnFresh) numbered
  where
    numbered :: T.Text -> Parser Function
    numbered named = case T.unpack (T.drop 1 named) of
      digits@(first : _)
        | all isDigit digits && first /= '0' && (read digits :: Integer) <= toInteger (maxBound :: Int) ->
            pure (FnSymbol (read digits))
      _ ->
        fail
          ( printf
              "the symbol '%s' is not numbered by a positive integer without leading zeros that fits into Int"
              (T.unpack named)
          )

byte :: Grammar g => g String
byte = lexical Lexical.byte

bytes :: Grammar g => g Bytes
bytes =
  rule "Bytes" $
    lexeme $
      expect "bytes" $
        choice
          [ exclude Meta (either BtAny BtMeta <$> metaVar 'd' "𝛿")
          , BtEmpty <$ symbol "--"
          , attempt (BtMany <$> ((:) <$> byte <*> A.some (terminal "-" *> byte)))
          , BtOne <$> byte <* terminal "-"
          ]

number :: Parser Expression
number = do
  sign <- optional (try (choice [char '-', char '+'] <* lookAhead digitChar))
  unsigned <- lexeme magnitude
  return
    ( DataNumber
        ( numToBts
            ( case sign of
                Just '-' -> negate unsigned
                _ -> unsigned
            )
        )
    )
  where
    magnitude :: Parser Double
    magnitude = do
      whole <- some digitChar
      fraction <- option "" (try (char '.' >> some digitChar))
      power <- option 0 (try (oneOf ['e', 'E'] >> L.signed (pure ()) L.decimal))
      pure
        ( scaled
            (read (whole ++ fraction))
            (power - toInteger (length fraction))
            (toInteger (length (whole ++ fraction)))
        )
    scaled :: Integer -> Integer -> Integer -> Double
    scaled coefficient power digits
      | coefficient == 0 = 0
      | power > 400 = 1 / 0
      | power < negate (400 + digits) = 0
      | otherwise = toRealFloat (scientific coefficient (fromInteger power))

dot :: Grammar g => g String
dot = symbol "."

locator :: Grammar g => g Locator
locator = rule "Locator" (Root <$ global <|> Xi <$ twofold (symbol "$") (symbol "ξ"))

located :: Locator -> Parser Expression
located Xi = pure ExXi
located Root = try labelled <|> pure ExRoot
  where
    labelled :: Parser Expression
    labelled = do
      _ <- dot
      named <$> label'
    named :: T.Text -> Expression
    named name = maybe (ExDispatch ExRoot (AtLabel name)) (DataNumber . nonFiniteBts) (nonFiniteOf name)

quotedStr :: Parser String
quotedStr = char '"' >> manyTill (choice [escapedChar, noneOf ['\\', '"']]) (char '"')
  where
    escapedChar :: Parser Char
    escapedChar = do
      _ <- char '\\'
      c <- oneOf ['\\', '"', 'n', 'r', 't', 'b', 'f', 'u', 'x']
      case c of
        '\\' -> return '\\'
        '"' -> return '"'
        'n' -> return '\n'
        'r' -> return '\r'
        't' -> return '\t'
        'b' -> return '\b'
        'f' -> return '\f'
        'u' -> unicodeEscape
        'x' -> hexEscape
        _ -> fail ("Unknown escape: \\" ++ [c])
    unicodeEscape :: Parser Char
    unicodeEscape = do
      hexDigits <- count 4 hexDigitChar
      case readHex hexDigits of
        [(n, "")] ->
          if n >= 0xD800 && n <= 0xDBFF
            then do
              _ <- string (T.pack "\\u")
              lowHexDigits <- count 4 hexDigitChar
              case readHex lowHexDigits of
                [(low, "")] ->
                  if low >= 0xDC00 && low <= 0xDFFF
                    then do
                      let codePoint = 0x10000 + ((n - 0xD800) * 0x400) + (low - 0xDC00)
                      return (chr codePoint)
                    else fail ("Invalid low surrogate: \\u" ++ lowHexDigits)
                _ -> fail ("Invalid low surrogate hex: \\u" ++ lowHexDigits)
            else
              if n >= 0xDC00 && n <= 0xDFFF
                then fail ("Unexpected low surrogate: \\u" ++ hexDigits)
                else
                  if n >= 0 && n <= 0x10FFFF
                    then return (chr n)
                    else fail ("Invalid Unicode code point: \\u" ++ hexDigits)
        _ -> fail ("Invalid Unicode escape: \\u" ++ hexDigits)
    hexEscape :: Parser Char
    hexEscape = do
      digits <- count 2 hexDigitChar
      case readHex digits of
        [(n, "")] -> return (chr n)
        _ -> fail ("Invalid hex escape: \\x" ++ digits)

tauValue :: Grammar g => g Expression
tauValue = arrow *> expression <|> exclude Sugar inline
  where
    inline :: Parser Expression
    inline = do
      _ <- symbol "("
      voids <-
        choice
          [ rb >> return []
          , do
              voids' <- ((,) <$> getOffset <*> (BiVoid <$> void')) `sepBy1` symbol ","
              rb >> return voids'
          ]
      _ <- arrow
      choice
        [ do
            bds <- formationBindingsOffsets
            tailed <- option False (True <$ lookAhead (oneOf ".(:"))
            if tailed
              then continued (ExFormation <$> reportDuplicates bds) operations >>= opening voids
              else ExFormation <$> reportDuplicates (voids ++ bds)
        , expression >>= opening voids
        ]
    rb :: Parser String
    rb = symbol ")"
    opening :: [(Int, Binding)] -> Expression -> Parser Expression
    opening voids (ExFormation bds) = ExFormation <$> validatedBindings (map snd voids ++ bds)
    opening _ _ = fail "Inline voids open a formation, so nothing but a formation may follow their arrow"

lambdaName :: Grammar g => g Function
lambdaName =
  choice
    [ Function . T.pack <$> function
    , exclude Meta (try (either FnAny FnMeta <$> metaVar 'F' "𝑓"))
    , exclude Meta sigma
    ]

colon :: Parser String
colon = symbol ":"

alone :: Parser Binding -> Parser Expression
alone bd = ExFormation . pure <$> bd

deltaHead :: Parser Expression
deltaHead =
  lookAhead (satisfy (\ch -> isDigit ch || ('A' <= ch && ch <= 'F') || ch `elem` ("-!𝛿" :: String)))
    >> alone (try (BiDelta <$> bytes <* colon <* twofold (symbol "D") (symbol "Δ")))

lambdaHead :: Parser Expression
lambdaHead =
  lookAhead (satisfy (\ch -> isAsciiUpper ch || ch `elem` ("!𝑓𝜎" :: String)))
    >> alone (try (BiLambda <$> lambdaName <* colon <* twofold (symbol "L") (symbol "λ")))

voidHead :: Parser Expression
voidHead = alone (vacant >> colon >> BiVoid <$> attribute)

vacant :: Grammar g => g String
vacant = twofold (symbol "?") (symbol "∅")

metaBinding :: Parser Binding
metaBinding = either BiAny BiMeta <$> metaVar 'B' "𝐵"

binding :: Grammar g => g Binding
binding = expect "binding" (exclude Meta (try metaBinding) <|> BiPair <$> pair)

pair :: Grammar g => g Pair
pair =
  rule "Pair" $
    choice
      [ rule "VoidPair" (attempt (PaVoid <$> attribute <* arrow <* vacant <* action (notFollowedBy colon)))
      , PaTau <$> tauPair
      , rule "DeltaPair" (PaDelta <$ attempt delta <*> bytes)
      , rule "LambdaPair" (PaLambda <$ attempt lambda <*> lambdaName)
      ]

tauPair :: Grammar g => g Argument
tauPair = rule "TauPair" (ArTau <$> attribute <*> tauValue)

void' :: Grammar g => g Attribute
void' =
  choice
    [ AtLabel <$> label'
    , AtRho <$ twofold (symbol "^") (symbol "ρ")
    , AtPhi <$ twofold (symbol "@") (symbol "φ")
    ]

attribute :: Grammar g => g Attribute
attribute =
  rule "Attribute" $
    expect "attribute" (void' <|> exclude Meta (either AtAny AtMeta <$> metaVar 't' "𝜏"))

argument :: Grammar g => g Argument
argument = action named *> tauPair
  where
    named :: Parser ()
    named = do
      valid <- option False (True <$ lookAhead (try (attribute >> arrow)))
      unless
        valid
        ( fail
            "An argument is given by the name of the attribute it goes to, as in 'f( x ↦ … )', since a positional one, 'α0 ↦ …' or 'f( … )', is not supported"
        )

validatedBindings :: [Binding] -> Parser [Binding]
validatedBindings bds = case uniqueBindings bds of
  Left msg -> fail msg
  Right bds' -> return bds'

reportDuplicates :: [(Int, Binding)] -> Parser [Binding]
reportDuplicates bs = do
  either
    (parseError . FancyError (repeating [] bs) . Set.singleton . ErrorFail)
    (const (pure ()))
    (uniqueBindings (map snd bs))
  return (map snd bs)
  where
    repeating :: [Attribute] -> [(Int, Binding)] -> Int
    repeating _ [] = 0
    repeating seen ((offset, bd) : rest)
      | any (`elem` seen) (attributesFromBindings [bd]) = offset
      | otherwise = repeating (seen ++ attributesFromBindings [bd]) rest

formationBindingsOffsets :: Grammar g => g [(Int, Binding)]
formationBindingsOffsets =
  rule "Formation" $
    twofold (symbol "[[") (symbol "⟦")
      *> rule "Binding" (option [] ((:) <$> item <*> A.many (symbol "," *> item)))
      <* twofold (symbol "]]") (symbol "⟧")
  where
    item = (,) <$> action getOffset <*> binding

expression :: Grammar g => g Expression
expression =
  expect "expression head" $
    recursive "Expression" $
      [Base (ExFormation <$> check formationBindingsOffsets reportDuplicates)]
        ++ operations
        ++ [ Base (check locator located)
           , Base (ExTermination <$ twofold (ascii 'T') (symbol "⊥"))
           , Base (exclude Sugar (lexeme (DataString . strToBts <$> quotedStr)))
           , Base (exclude Sugar deltaHead)
           , Base (exclude Sugar number)
           , Base (exclude Meta (try (either ExAny ExMeta <$> metaVar 'e' "𝑒")))
           , Base (exclude Meta (try (either ExAny ExMeta <$> metaVar 'n' "𝑛")))
           , Base (exclude Meta (try (either ExAny ExMeta <$> metaVar 'k' "𝑘")))
           , Base (exclude Sugar lambdaHead)
           , Base (exclude Sugar (ExDispatch ExXi <$> attribute))
           , Base (exclude Sugar voidHead)
           ]

operations :: Grammar g => [Branch g Expression]
operations =
  [ Postfix
      (rule "Application")
      (apply <$ symbol "(" <*> argument <*> A.many (exclude Sugar (symbol "," *> argument)) <* symbol ")")
  , Postfix (rule "Dispatch") (flip ExDispatch <$ dot <*> attribute)
  , Postfix id (exclude Sugar (wrap <$ colon <*> attribute))
  ]
  where
    apply first rest expr = foldl ExApplication expr (first : rest)
    wrap attr expr = ExFormation [BiTau attr expr]

parse' :: String -> Parser a -> String -> Either String a
parse' name parser input = do
  let parsed =
        runParser
          ( evalStateT
              ( do
                  _ <- whiteSpace
                  p <- parser
                  _ <- eof
                  return p
              )
              Free
          )
          name
          (T.pack input)
  case parsed of
    Right parsed' -> Right parsed'
    Left err -> Left (errorBundlePretty err)

parseBytes :: String -> Either String Bytes
parseBytes = parse' "bytes" bytes

parseBinding :: String -> Either String Binding
parseBinding = parse' "binding" binding

parseNumber :: String -> Either String Expression
parseNumber = parse' "number" number

parseNumberThrows :: String -> IO Expression
parseNumberThrows num = orThrow CouldNotParseNumber (parseNumber num)

parseAttribute :: String -> Either String Attribute
parseAttribute = parse' "attribute" attribute

parseAttributeThrows :: String -> IO Attribute
parseAttributeThrows attr = orThrow CouldNotParseAttribute (parseAttribute attr)

parseExpression :: String -> Either String Expression
parseExpression = parseExpression' POLYFORM

parseExpression' :: Form -> String -> Either String Expression
parseExpression' MONOFORM = parse' "expression" (put Open >> expression)
parseExpression' POLYFORM = parse' "expression" expression

parseExpressionThrows :: String -> IO Expression
parseExpressionThrows = parseExpressionThrows' POLYFORM

parseExpressionThrows' :: Form -> String -> IO Expression
parseExpressionThrows' form ex = orThrow CouldNotParseExpression (parseExpression' form ex)
