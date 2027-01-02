{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module Lambdas
  ( Ending (..)
  , Exhausted (..)
  , Lambda (..)
  , LambdaException (..)
  , Lambdas
  , Line (..)
  , Meta (..)
  , Supply
  , SymbolId
  , Trace
  , cast
  , cursor
  , emptyLambdas
  , freshSlots
  , ignored
  , matched
  , minted
  , readLambdas
  , readings
  , rebuilt
  , retraced
  , sited
  , rewritten
  , sized
  , stayed
  , supply
  , symbolIndex
  , symbolized
  , taken
  , templates
  , terminators
  , thrown
  , unread
  )
where

import AST
import Builder (buildExpressionThrows)
import Control.Exception (Exception, throwIO)
import Control.Monad (unless, (<$!>), (>=>))
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict
  ( State
  , StateT
  , evalState
  , evalStateT
  , execState
  , gets
  , modify'
  , runState
  , runStateT
  , state
  )
import Data.Aeson
  ( FromJSON (parseJSON)
  , Key
  , Object
  , Value (Object, String)
  , withObject
  , (.!=)
  , (.:?)
  )
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (JSONPathElement (Key), (<?>))
import qualified Data.Bifunctor as Bifunctor
import Data.Char (isDigit)
import Data.Either (partitionEithers)
import qualified Data.IntMap.Strict as IntMap
import Data.List (find, nub, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isNothing, listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import qualified Data.Yaml as Yaml
import Forks (Fabric (Fabric), fabric)
import Language (Language, language, shared)
import Logger (logDebug)
import Matcher (MetaValue (..), Subst (..), crowded, substEmpty, subterms)
import qualified Matcher
import Metas (Metas (metas))
import Parser (parseBinding, parseBytes, parseExpression)
import Rule (RuleContext, matchFirst)
import Slots (Slots (slots))
import Text.Printf (printf)
import Text.Regex.PCRE (matchTest)
import Text.Regex.PCRE.ByteString (Regex, compUTF8, compile, execBlank)
import Voids (remade)
import Yaml (referenceless)
import qualified Yaml as Y

data Meta = Meta
  { _spelling :: Text
  , _name :: Text
  }

data Line
  = Dataized Meta Meta
  | Morphed Meta Meta
  | Undressed Meta Meta
  | Evaluated Meta Meta
  | Deferred Meta Meta
  | Stayed Meta Meta
  | Rewritten Meta Meta [Y.Rule]
  | Symbolized Meta Meta
  | Cast Meta Meta Meta Meta

data Ending
  = Answering Expression
  | Joining (Either Meta Expression) Expression Expression (Maybe Fabric)

data Lambda = Lambda
  { _key :: Text
  , _alias :: Maybe Text
  , _dataized :: [(Meta, Expression)]
  , _morphed :: [(Meta, Expression)]
  , _undressed :: [(Meta, Expression)]
  , _lines :: [Line]
  , _terminators :: [Text]
  , _located :: Maybe Attribute
  , _ending :: Ending
  }

newtype Lambdas = Lambdas [(Regex, Lambda)]

data LambdaException
  = BrokenLambdas FilePath String
  deriving anyclass (Exception)

instance Show LambdaException where
  show (BrokenLambdas file failure) =
    printf "The λ functions of '%s' cannot be read: %s" file failure

instance FromJSON Lambda where
  parseJSON = withObject "Lambda" $ \entry -> do
    key <- entry .:? "λ" >>= maybe (fail "The entry has no 'λ' key") pure
    unknown (T.unpack key) entry
    alias <- entry .:? "alias"
    (dataized, weighing) <- partitionEithers <$> reductions key bytesMeta Dataized entry "dataize"
    ending <- concluded (T.unpack key) dataized entry
    (morphed, reading) <- partitionEithers <$> reductions key expressionMeta Morphed entry "morph"
    (undressed, peeling) <- partitionEithers <$> reductions key expressionMeta Undressed entry "undress"
    lambda <-
      Lambda key alias dataized morphed undressed
        <$> ( written (T.unpack key) entry
                >>= ordered (T.unpack key) (map (_name . fst) (morphed ++ undressed))
                  . ((weighing ++ reading ++ peeling) ++)
            )
        <*> entry .:? "terminators" .!= []
        <*> (entry .:? "site" >>= traverse (located (T.unpack key)))
        <*> pure ending
    once (T.unpack key) lambda
    mapM_ (metaless (T.unpack key) "dataize" "a path from '$' or a meta alone") lambda._dataized
    mapM_ (metaless (T.unpack key) "morph" "a path from '$' or a meta alone") lambda._morphed
    mapM_ (metaless (T.unpack key) "undress" "a path from '$' or a meta alone") lambda._undressed
    answered (T.unpack key) lambda
    pure lambda
    where
      unknown :: String -> Object -> Yaml.Parser ()
      unknown key entry = case filter (`notElem` known) (map Key.toText (KeyMap.keys entry)) of
        [] -> pure ()
        name : _ ->
          fail
            ( printf
                "The key '%s' of λ function '%s' is none of the keys an entry reads: %s"
                (T.unpack name)
                key
                (T.unpack (T.intercalate ", " known))
            )
        where
          known :: [Text]
          known =
            [ "λ"
            , "alias"
            , "dataize"
            , "morph"
            , "undress"
            , "evaluate"
            , "defer"
            , "stay"
            , "rewrite"
            , "symbolize"
            , "cast"
            , "join"
            , "terminators"
            , "site"
            , "𝑛"
            ]
      located :: String -> Text -> Yaml.Parser Attribute
      located key spelling = case parseExpression (T.unpack spelling) of
        Right (ExDispatch ExXi attr@(AtLabel _)) -> pure attr
        _ ->
          fail
            ( printf
                "The 'site' of λ function '%s' is '%s', while it must be a path of one attribute from '$', such as '$.site🌵'"
                key
                (T.unpack spelling)
            )
      concluded :: String -> [(Meta, Expression)] -> Object -> Yaml.Parser Ending
      concluded key dataized entry = do
        answer <- entry .:? "𝑛"
        block <- entry .:? "join"
        case (answer, block) of
          (Nothing, Nothing) -> fail (printf "The entry of λ function '%s' has neither an '𝑛' key nor a 'join' block" key)
          (Just _, Just _) ->
            fail
              ( printf
                  "The entry of λ function '%s' has both an '𝑛' key and a 'join' block, while a join answers the term it joins"
                  key
              )
          (Just term, Nothing) -> Answering term <$ sigmas key term <* dataless key term
          (Nothing, Just joint) -> joining key dataized joint
      joining :: String -> [(Meta, Expression)] -> Object -> Yaml.Parser Ending
      joining key dataized block = do
        case filter (`notElem` ["on", "left", "right", "otherwise"]) (map Key.toText (KeyMap.keys block)) of
          [] -> pure ()
          name : _ ->
            fail
              ( printf
                  "The key '%s' of the 'join' block of λ function '%s' is none of its keys: on, left, right, otherwise"
                  (T.unpack name)
                  key
              )
        on <- required "on" >>= condition
        Joining on
          <$> (required "left" >>= side "left")
          <*> (required "right" >>= side "right")
          <*> (block .:? "otherwise" >>= traverse fallback)
        where
          required :: FromJSON value => Key -> Yaml.Parser value
          required name =
            block .:? name
              >>= maybe
                (fail (printf "The 'join' block of λ function '%s' has no '%s' key" key (Key.toString name)))
                pure
          condition :: Text -> Yaml.Parser (Either Meta Expression)
          condition spelling = case (parseBytes (T.unpack spelling), parseExpression (T.unpack spelling)) of
            (Right (BtMeta name), _) | name `elem` map (_name . fst) dataized -> pure (Left (Meta spelling name))
            (_, Right path) | pathed path -> pure (Right path)
            _ ->
              fail
                ( printf
                    "The 'on' of the 'join' block of λ function '%s' is '%s', while it must name a bytes meta of 'dataize' reading a path from '$', such as '𝛿1', or be a path from '$', such as '$.on'"
                    key
                    (T.unpack spelling)
                )
          pathed :: Expression -> Bool
          pathed ExXi = True
          pathed (ExDispatch inner _) = pathed inner
          pathed _ = False
          side :: String -> Expression -> Yaml.Parser Expression
          side _ term@(ExMeta _) = pure term
          side name term = case metas term of
            [] -> pure term
            meta : _ ->
              fail
                ( printf
                    "The side '%s' of the 'join' block of λ function '%s' reads the meta '%s' inside a term, while a side is a path from '$' or a meta alone"
                    name
                    key
                    (T.unpack meta)
                )
          fallback :: Value -> Yaml.Parser Fabric
          fallback (String spelling) = fabric <$> function spelling
          fallback (Object names) = do
            case filter (`notElem` ["λ", "on", "left", "right"]) (map Key.toText (KeyMap.keys names)) of
              [] -> pure ()
              name : _ ->
                fail
                  ( printf
                      "The key '%s' of the 'otherwise' of the 'join' block of λ function '%s' is none of its keys: λ, on, left, right"
                      (T.unpack name)
                      key
                  )
            func <-
              names .:? "λ"
                >>= maybe
                  (fail (printf "The 'otherwise' of the 'join' block of λ function '%s' has no 'λ' key" key))
                  function
            onward <- label "on" "on🌵"
            lefty <- label "left" "left🌵"
            righty <- label "right" "right🌵"
            if length (nub [onward, lefty, righty]) < 3
              then
                fail
                  ( printf
                      "The 'otherwise' of the 'join' block of λ function '%s' gives one name to two of 'on', 'left' and 'right', while each of them names an attribute of its own"
                      key
                  )
              else pure (Fabric func onward lefty righty)
            where
              label :: Key -> Text -> Yaml.Parser Attribute
              label name spelling = names .:? name >>= maybe (pure (AtLabel spelling)) (attribute name)
              attribute :: Key -> Text -> Yaml.Parser Attribute
              attribute name spelling = case parseExpression (printf "ξ.%s" (T.unpack spelling)) of
                Right (ExDispatch ExXi attr@(AtLabel text)) | "🌵" `T.isSuffixOf` text -> pure attr
                _ ->
                  fail
                    ( printf
                        "The '%s' of the 'otherwise' of the 'join' block of λ function '%s' is '%s', while it must name an attribute ending with '🌵', such as 'on🌵'"
                        (Key.toString name)
                        key
                        (T.unpack spelling)
                    )
          fallback _ =
            fail
              ( printf
                  "The 'otherwise' of the 'join' block of λ function '%s' is neither a λ name nor a mapping with the keys λ, on, left, right"
                  key
              )
          function :: Text -> Yaml.Parser Function
          function spelling = case parseBinding (printf "λ ⤍ %s" (T.unpack spelling)) of
            Right (BiLambda func@(Function _)) -> pure func
            _ ->
              fail
                ( printf
                    "The 'otherwise' of the 'join' block of λ function '%s' is '%s', while it must name a λ function, such as 'L_join'"
                    key
                    (T.unpack spelling)
                )
      reductions ::
        Text ->
        (Text -> Yaml.Parser Meta) ->
        (Meta -> Meta -> Line) ->
        Object ->
        Key ->
        Yaml.Parser [Either (Meta, Expression) Line]
      reductions key spelled kind entry block = do
        mapping <- entry .:? block .!= (Map.empty :: Map Text Text)
        mapM reduction (numbered mapping)
        where
          reduction :: (Text, Text) -> Yaml.Parser (Either (Meta, Expression) Line)
          reduction (meta, source) = do
            named <- spelled meta
            case parseExpression (T.unpack source) of
              Right (ExMeta name) -> pure (Right (kind named (Meta source name)))
              Right term -> Left (named, term) <$ referenceless (T.unpack key) (T.unpack meta) term
              Left failure -> fail failure <?> Key (Key.fromText meta) <?> Key block
      expressionMeta :: Text -> Yaml.Parser Meta
      expressionMeta meta = case parseExpression (T.unpack meta) of
        Right (ExMeta name) -> pure (Meta meta name)
        _ -> fail (printf "The operand '%s' is not an expression meta, such as '𝑛1'" (T.unpack meta))
      bytesMeta :: Text -> Yaml.Parser Meta
      bytesMeta meta = case parseBytes (T.unpack meta) of
        Right (BtMeta name) -> pure (Meta meta name)
        _ -> fail (printf "The operand '%s' is not a bytes meta, such as '𝛿1'" (T.unpack meta))
      written :: String -> Object -> Yaml.Parser [Line]
      written key entry =
        concat
          <$> sequence
            [ links Evaluated entry "evaluate"
            , links Deferred entry "defer"
            , links Stayed entry "stay"
            , rewrites key entry
            , links Symbolized entry "symbolize"
            , casts key entry
            ]
      links :: (Meta -> Meta -> Line) -> Object -> Key -> Yaml.Parser [Line]
      links kind entry name = do
        mapping <- entry .:? name .!= (Map.empty :: Map Text Text)
        mapM (\(meta, source) -> kind <$> expressionMeta meta <*> expressionMeta source) (numbered mapping)
      casts :: String -> Object -> Yaml.Parser [Line]
      casts key entry = do
        mapping <- entry .:? "cast" .!= (Map.empty :: Map Text Text)
        case numbered mapping of
          [] -> pure []
          [(one, first), (two, second)] ->
            (: [])
              <$> ( Cast
                      <$> expressionMeta one
                      <*> expressionMeta first
                      <*> expressionMeta two
                      <*> expressionMeta second
                  )
          pairs ->
            fail
              ( printf
                  "The 'cast' block of λ function '%s' holds %d %s, while it casts one pair and takes exactly two"
                  key
                  (length pairs)
                  (if length pairs == 1 then "line" else "lines" :: String)
              )
      rewrites :: String -> Object -> Yaml.Parser [Line]
      rewrites key entry = do
        mapping <- entry .:? "rewrite" .!= (Map.empty :: Map Text Object)
        mapM line (numbered mapping)
        where
          line :: (Text, Object) -> Yaml.Parser Line
          line (meta, body) = do
            case filter (`notElem` ["of", "rules"]) (map Key.toText (KeyMap.keys body)) of
              [] -> pure ()
              name : _ ->
                fail
                  ( printf
                      "The key '%s' of the line '%s' of the 'rewrite' block of λ function '%s' is none of its keys: of, rules"
                      (T.unpack name)
                      (T.unpack meta)
                      key
                  )
            Rewritten
              <$> expressionMeta meta
              <*> (required "of" >>= expressionMeta)
              <*> (required "rules" >>= mapM (symbolless >=> uncrowded))
            where
              required :: FromJSON value => Key -> Yaml.Parser value
              required name =
                body .:? name
                  >>= maybe
                    ( fail
                        ( printf
                            "The line '%s' of the 'rewrite' block of λ function '%s' has no '%s' key"
                            (T.unpack meta)
                            key
                            (Key.toString name)
                        )
                    )
                    pure
          symbolless :: Y.Rule -> Yaml.Parser Y.Rule
          symbolless rule = case symbols rule.result of
            [] -> pure rule
            idx : _ ->
              fail
                ( printf
                    "The rule '%s' of the 'rewrite' block of λ function '%s' writes the symbol '𝜎%d' into its result, while only a firing mints a symbol"
                    rule.name
                    key
                    idx
                )
          uncrowded :: Y.Rule -> Yaml.Parser Y.Rule
          uncrowded rule
            | crowded rule.pattern =
                fail
                  ( printf
                      "The rule '%s' of the 'rewrite' block of λ function '%s' holds two binding metas in one formation of its pattern, while the bindings of a formation have no order"
                      rule.name
                      key
                  )
            | otherwise = pure rule
      ordered :: String -> [Text] -> [Line] -> Yaml.Parser [Line]
      ordered key reduced waiting = mapM_ bound (concatMap sources waiting) >> go reduced waiting
        where
          bound :: Meta -> Yaml.Parser ()
          bound meta
            | meta._name `elem` reduced ++ map _name (concatMap bindings waiting) = pure ()
            | otherwise =
                fail
                  ( printf
                      "The operand '%s' of λ function '%s' names no meta bound by 'morph' or by any line"
                      (T.unpack meta._spelling)
                      key
                  )
          go :: [Text] -> [Line] -> Yaml.Parser [Line]
          go _ [] = pure []
          go known pending@(first : _) = case break (all ((`elem` known) . _name) . sources) pending of
            (before, line : after) -> (line :) <$> go (map _name (bindings line) ++ known) (before ++ after)
            (_, []) ->
              fail
                ( printf
                    "The line binding '%s' of λ function '%s' reads the meta it binds, directly or through other lines"
                    (T.unpack (goCircle [] (binding first))._spelling)
                    key
                )
            where
              goCircle :: [Text] -> Meta -> Meta
              goCircle seen meta
                | meta._name `elem` seen = meta
                | otherwise = goCircle (meta._name : seen) (fromMaybe meta (listToMaybe (feeding meta)))
              feeding :: Meta -> [Meta]
              feeding meta =
                [ source
                | line <- pending
                , meta._name `elem` map _name (bindings line)
                , source <- sources line
                , source._name `notElem` known
                ]
          sources :: Line -> [Meta]
          sources (Dataized _ meta) = [meta]
          sources (Morphed _ meta) = [meta]
          sources (Undressed _ meta) = [meta]
          sources (Evaluated _ meta) = [meta]
          sources (Deferred _ meta) = [meta]
          sources (Stayed _ meta) = [meta]
          sources (Rewritten _ meta _) = [meta]
          sources (Symbolized _ meta) = [meta]
          sources (Cast _ first _ second) = [first, second]
      binding :: Line -> Meta
      binding (Dataized meta _) = meta
      binding (Morphed meta _) = meta
      binding (Undressed meta _) = meta
      binding (Evaluated meta _) = meta
      binding (Deferred meta _) = meta
      binding (Stayed meta _) = meta
      binding (Rewritten meta _ _) = meta
      binding (Symbolized meta _) = meta
      binding (Cast meta _ _ _) = meta
      bindings :: Line -> [Meta]
      bindings (Cast one _ two _) = [one, two]
      bindings line = [binding line]
      sigmas :: String -> Expression -> Yaml.Parser ()
      sigmas key answer = case ([kind | Slot kind _ <- slots answer, kind /= "S"], symbols answer) of
        ([], []) -> pure ()
        (kind : _, _) ->
          fail
            ( printf
                "The anonymous meta '!%s' cannot be referenced in the '𝑛' of λ function '%s'"
                (T.unpack kind)
                key
            )
        (_, idx : _) ->
          fail
            ( printf
                "The '𝑛' of λ function '%s' writes the numbered symbol '𝜎%d', while only a bare 𝜎 mints a fresh one"
                key
                idx
            )
      once :: String -> Lambda -> Yaml.Parser ()
      once key lambda = case twice [] bound of
        Nothing -> pure ()
        Just meta ->
          fail
            ( printf
                "The meta '%s' of λ function '%s' is bound by more than one line, while each meta may be bound once"
                (T.unpack meta._spelling)
                key
            )
        where
          bound :: [Meta]
          bound = map fst (lambda._morphed ++ lambda._undressed) ++ concatMap bindings lambda._lines
          twice :: [Text] -> [Meta] -> Maybe Meta
          twice _ [] = Nothing
          twice seen (meta : rest)
            | meta._name `elem` seen = Just meta
            | otherwise = twice (meta._name : seen) rest
      metaless :: String -> String -> String -> (Meta, Expression) -> Yaml.Parser ()
      metaless key block reducible (meta, term) = case metas term of
        [] -> pure ()
        name : _ ->
          fail
            ( printf
                "The operand '%s' of '%s' of λ function '%s' reads the meta '%s', while only %s can be reduced there"
                (T.unpack meta._spelling)
                block
                key
                (T.unpack name)
                reducible
            )
      answered :: String -> Lambda -> Yaml.Parser ()
      answered key lambda = case lambda._ending of
        Joining _ left right _ -> sided "left" left >> sided "right" right
        Answering term -> case filter (`notElem` ("S" : known)) (metas term) of
          [] -> pure ()
          name : _ ->
            fail
              (printf "The '𝑛' of λ function '%s' reads the meta '%s' that no block binds" key (T.unpack name))
        where
          known :: [Text]
          known = map (_name . fst) lambda._dataized ++ reduced
          reduced :: [Text]
          reduced =
            map (_name . fst) (lambda._morphed ++ lambda._undressed)
              ++ map _name (concatMap bindings lambda._lines)
          sided :: String -> Expression -> Yaml.Parser ()
          sided name side = case filter (`notElem` reduced) (metas side) of
            [] -> pure ()
            meta : _ ->
              fail
                ( printf
                    "The side '%s' of the 'join' block of λ function '%s' reads the meta '%s' that none of 'morph', 'undress', 'evaluate', 'stay', 'rewrite', 'symbolize', 'cast' and 'defer' binds"
                    name
                    key
                    (T.unpack meta)
                )
      dataless :: String -> Expression -> Yaml.Parser ()
      dataless key answer
        | computes answer =
            fail
              ( printf
                  "The '𝑛' of λ function '%s' reads data, while a symbolic answer may mention nothing but 𝜎"
                  key
              )
        | otherwise = pure ()

numbered :: Map Text a -> [(Text, a)]
numbered = sortOn (order . fst) . Map.toList
  where
    order :: Text -> (Text, Integer)
    order meta = case T.takeWhileEnd isDigit meta of
      digits | T.null digits -> (meta, 0)
      digits -> (T.dropWhileEnd isDigit meta, read (T.unpack digits))

computes :: Expression -> Bool
computes = goExpr
  where
    goExpr :: Expression -> Bool
    goExpr (ExFormation bds) = any goBinding bds
    goExpr (ExApplication expr arg) = goExpr expr || goArgument arg
    goExpr (ExDispatch expr _) = goExpr expr
    goExpr (ExPhiMeet _ _ expr) = goExpr expr
    goExpr (ExPhiAgain _ _ expr) = goExpr expr
    goExpr (ExBytes bts) = goBytes bts
    goExpr _ = False
    goBinding :: Binding -> Bool
    goBinding (BiTau _ expr) = goExpr expr
    goBinding (BiDelta bts) = goBytes bts
    goBinding _ = False
    goArgument :: Argument -> Bool
    goArgument (ArTau _ expr) = goExpr expr
    goBytes :: Bytes -> Bool
    goBytes (BtMeta _) = True
    goBytes (BtAny _) = True
    goBytes _ = False

emptyLambdas :: Lambdas
emptyLambdas = Lambdas []

sized :: Lambdas -> Int
sized (Lambdas registered) = length registered

readLambdas :: FilePath -> IO Lambdas
readLambdas path = do
  entries <- Yaml.decodeFileEither path >>= either broken pure
  mapM_ (unique entries) entries
  registered <- mapM keyed entries
  overlaps path registered
  mapM_ (answering registered) entries
  logDebug (printf "Loaded %d λ function(s) from '%s'" (length entries) path)
  pure (Lambdas registered)
  where
    broken :: Yaml.ParseException -> IO [Lambda]
    broken failure = throwIO (BrokenLambdas path (Y.shiftYamlError (Yaml.prettyPrintParseException failure)))
    unique :: [Lambda] -> Lambda -> IO ()
    unique entries entry
      | length (filter ((== entry._key) . (._key)) entries) == 1 = pure ()
      | otherwise =
          throwIO
            (BrokenLambdas path (printf "the key '%s' is used by more than one entry" (T.unpack entry._key)))
    keyed :: Lambda -> IO (Regex, Lambda)
    keyed entry = do
      compiled <- compile compUTF8 execBlank (encodeUtf8 ("^(?:" <> entry._key <> ")$"))
      either (unreadable entry._key) (\key -> pure (key, entry)) compiled
    unreadable :: Text -> (a, String) -> IO b
    unreadable key (_, failure) =
      throwIO
        (BrokenLambdas path (printf "the key '%s' is not a regular expression: %s" (T.unpack key) failure))
    answering :: [(Regex, Lambda)] -> Lambda -> IO ()
    answering registered entry = case [(name, other) | name <- entry._terminators, Just other <- [matched (Lambdas registered) name]] of
      [] -> pure ()
      (name, other) : _ ->
        throwIO
          ( BrokenLambdas
              path
              ( printf
                  "the terminator '%s' of the key '%s' is answered by the key '%s'"
                  (T.unpack name)
                  (T.unpack entry._key)
                  (T.unpack other._key)
              )
          )
    overlaps :: FilePath -> [(Regex, Lambda)] -> IO ()
    overlaps _ [_] = pure ()
    overlaps file registered = mapM (spoken . snd) registered >>= check
      where
        spoken :: Lambda -> IO (Lambda, Language)
        spoken entry =
          either
            ( throwIO
                . BrokenLambdas file
                . printf "the key '%s' cannot be compared with the other keys: %s" (T.unpack entry._key)
            )
            (pure . (,) entry)
            (language entry._key)
        check :: [(Lambda, Language)] -> IO ()
        check [] = pure ()
        check (first : rest) = mapM_ (pair first) rest >> check rest
        pair :: (Lambda, Language) -> (Lambda, Language) -> IO ()
        pair (left, one) (right, other) =
          maybe
            (pure ())
            ( throwIO
                . BrokenLambdas file
                . printf
                  "the keys '%s' and '%s' match some of the same lambda names, such as '%s'"
                  (T.unpack left._key)
                  (T.unpack right._key)
                . T.unpack
            )
            (shared one other)

matched :: Lambdas -> Text -> Maybe Lambda
matched (Lambdas entries) func = snd <$> find (\(key, _) -> matchTest key (encodeUtf8 func)) entries

sited :: Lambdas -> [Binding] -> Maybe (Text, Binding)
sited known bds = case [name | BiLambda (Function name) <- bds] of
  [name] -> do
    attr <- matched known name >>= _located
    listToMaybe [(name, bd) | bd@(BiTau attr' _) <- bds, attr' == attr]
  _ -> Nothing

sites :: Lambdas -> [Attribute]
sites (Lambdas entries) = mapMaybe (_located . snd) entries

templates :: Lambdas -> Text -> [Expression]
templates known name = maybe [] spelled (matched known name)
  where
    spelled :: Lambda -> [Expression]
    spelled entry =
      map snd (entry._dataized ++ entry._morphed ++ entry._undressed)
        ++ concatMap ruled entry._lines
        ++ ended entry._ending
    ruled :: Line -> [Expression]
    ruled (Rewritten _ _ rules) =
      concat
        [ rule.result : [expr | extra <- fromMaybe [] rule.where_, Y.ArgExpression expr <- extra.args]
        | rule <- rules
        ]
    ruled _ = []
    ended :: Ending -> [Expression]
    ended (Answering expr) = [expr]
    ended (Joining on left right _) = either (const id) (:) on [left, right]

unread :: Lambdas -> [Binding] -> [Expression]
unread known bds = case [name | BiLambda (Function name) <- bds] of
  [name] | Just entry <- matched known name -> [body | BiTau _ body <- ignored entry bds]
  _ -> []

readings :: [Either Int Bytes] -> Lambda -> [(Expression, Maybe Int)]
readings operands entry =
  zip (map snd entry._dataized) (map (either Just (const Nothing)) operands ++ repeat Nothing)
    ++ map (,Nothing) (map snd (entry._morphed ++ entry._undressed) ++ sided entry._ending)
  where
    sided :: Ending -> [Expression]
    sided (Answering _) = []
    sided (Joining on left right _) = [side | side <- either (const id) (:) on [left, right], not (metal side)]
    metal :: Expression -> Bool
    metal (ExMeta _) = True
    metal _ = False

ignored :: Lambda -> [Binding] -> [Binding]
ignored entry bds = [bd | bd@(BiTau attr _) <- bds, attr /= AtRho, Just attr /= entry._located, attr `notElem` used]
  where
    used :: [Attribute]
    used =
      aliased
        entry._located
        ( concatMap (leading . snd) (entry._dataized ++ entry._morphed ++ entry._undressed)
            ++ ending entry._ending
        )
    ending :: Ending -> [Attribute]
    ending (Joining on left right _) = concatMap leading (either (const []) pure on ++ [left, right])
    ending (Answering _) = []
    leading :: Expression -> [Attribute]
    leading (ExDispatch ExXi attr) = [attr]
    leading (ExDispatch inner _) = leading inner
    leading _ = []
    aliased :: Maybe Attribute -> [Attribute] -> [Attribute]
    aliased site attrs = case nub
      [ target
      | BiTau attr body <- bds
      , attr `elem` attrs
      , target <- named body ++ handed site body
      , target `notElem` attrs
      ] of
      [] -> attrs
      more -> aliased site (attrs ++ more)
    named :: Expression -> [Attribute]
    named (ExDispatch ExXi target) = [target]
    named _ = []
    handed :: Maybe Attribute -> Expression -> [Attribute]
    handed site body
      | any ((== site) . Just . fst) (passed body) = concatMap (named . snd) (passed body)
      | otherwise = []
    passed :: Expression -> [(Attribute, Expression)]
    passed (ExApplication inner (ArTau attr arg)) = (attr, arg) : passed inner
    passed (ExDispatch inner _) = passed inner
    passed _ = []

newtype SymbolId = SymbolId Int
  deriving stock (Eq, Show)

symbolIndex :: SymbolId -> Int
symbolIndex (SymbolId idx) = idx

data Supply = Initial | After SymbolId
  deriving stock (Eq, Show)

data Exhausted = Exhausted
  deriving stock (Eq)
  deriving anyclass (Exception)

instance Show Exhausted where
  show Exhausted = "Symbol supply exhausted"

supply :: Int -> Either Exhausted Supply
supply spent
  | spent < 0 = Left Exhausted
  | spent == 0 = Right Initial
  | otherwise = Right (After (SymbolId spent))

cursor :: Supply -> Int
cursor Initial = 0
cursor (After idx) = symbolIndex idx

freshSlots :: Expression -> [Slot]
freshSlots answer = [slot | slot@(Slot "S" _) <- slots answer]

minted :: Expression -> Supply -> Either Exhausted ([(Slot, SymbolId)], Supply)
minted answer current
  | count > maxBound - spent = Left Exhausted
  | count == 0 = Right ([], current)
  | otherwise = Right (zip fresh (map identifier [1 .. count]), After (identifier count))
  where
    fresh = freshSlots answer
    count = length fresh
    spent = cursor current
    identifier offset = SymbolId (spent + offset)

terminators :: Lambdas -> [Text]
terminators (Lambdas registered) = nub (concatMap ((._terminators) . snd) registered)

thrown :: [Text] -> Expression -> Bool
thrown names (ExApplication expr _) = thrown names expr
thrown names (ExFormation bds) = or [name `elem` names | BiLambda (Function name) <- bds]
thrown _ _ = False

taken :: Expression -> Int
taken program = maximum (0 : symbols program)

type Staying = State (IntMap.IntMap [(Expression, Expression)])

stayed :: Expression -> Expression
stayed whole = evalState (goExpr whole) IntMap.empty
  where
    goExpr :: Expression -> Staying Expression
    goExpr term@(ExFormation _) = kept term
    goExpr term@(ExApplication _ _) = kept term
    goExpr term@(ExDispatch _ _) = kept term
    goExpr term@(ExPhiMeet{}) = kept term
    goExpr term@(ExPhiAgain{}) = kept term
    goExpr expr = pure expr
    kept :: Expression -> Staying Expression
    kept term =
      gets (lookup term . IntMap.findWithDefault [] (hashExpression term))
        >>= maybe
          ( walked term >>= \made -> made <$ modify' (IntMap.insertWith (++) (hashExpression term) [(term, made)])
          )
          pure
    walked :: Expression -> Staying Expression
    walked term@(ExFormation bds) = intact bds term ExFormation <$> mapM goBinding bds
    walked term@(ExApplication expr arg) = do
      target <- goExpr expr
      case arg of
        ArTau AtRho _ | dispatched target -> pure target
        _ -> intact (expr, arg) term (uncurry ExApplication) . (,) target <$> goArgument arg
    walked term@(ExDispatch expr attr) = intact expr term (`ExDispatch` attr) <$> goExpr expr
    walked (ExPhiMeet prefix idx expr) = ExPhiMeet prefix idx <$> goExpr expr
    walked (ExPhiAgain prefix idx expr) = ExPhiAgain prefix idx <$> goExpr expr
    walked expr = pure expr
    goBinding :: Binding -> Staying Binding
    goBinding bd@(BiTau attr expr) = intact expr bd (BiTau attr) <$> goExpr expr
    goBinding bd = pure bd
    goArgument :: Argument -> Staying Argument
    goArgument arg@(ArTau attr expr) = intact expr arg (ArTau attr) <$> goExpr expr
    dispatched :: Expression -> Bool
    dispatched (ExDispatch _ _) = True
    dispatched (ExApplication expr _) = dispatched expr
    dispatched _ = False

cast :: Expression -> Expression -> Maybe Expression
cast bare@(ExFormation [BiLambda (FnSymbol _)]) shape
  | decorating shape = Just (goExpr shape)
  where
    goExpr :: Expression -> Expression
    goExpr body@(ExFormation bds) | decorating body = ExFormation (map placed bds)
    goExpr _ = bare
    placed :: Binding -> Binding
    placed (BiTau AtPhi body) = BiTau AtPhi (goExpr body)
    placed bd = bd
    decorating :: Expression -> Bool
    decorating (ExFormation bds) = AtPhi `elem` [attr | BiTau attr _ <- bds]
    decorating _ = False
cast _ _ = Nothing

data Spot = Untouched | Below | Fired Y.Rule Subst

newtype Trace = Trace (IntMap.IntMap [(Expression, (Expression, Spot))])

type Rewriting = StateT (IntMap.IntMap [(Expression, (Expression, Spot))]) IO

type Retracing = StateT (IntMap.IntMap [((Expression, Expression), Expression)]) IO

rewritten :: RuleContext -> [Y.Rule] -> Expression -> IO (Expression, Maybe Trace)
rewritten ctx rules whole = do
  ((made, spot), table) <- runStateT (goExpr whole) IntMap.empty
  pure (made, if touched spot then Just (Trace table) else Nothing)
  where
    goExpr :: Expression -> Rewriting (Expression, Spot)
    goExpr term =
      gets (lookup term . IntMap.findWithDefault [] (hashExpression term))
        >>= maybe
          ( lift (goRules term rules) >>= goMade term >>= \found -> found <$ modify' (IntMap.insertWith (++) (hashExpression term) [(term, found)])
          )
          pure
    goMade :: Expression -> Maybe (Y.Rule, Subst, Expression) -> Rewriting (Expression, Spot)
    goMade term Nothing = goInside term
    goMade term (Just (rule, subst, made))
      | made == term = pure (term, Fired rule subst)
      | otherwise = pure (made, Fired rule subst)
    goRules :: Expression -> [Y.Rule] -> IO (Maybe (Y.Rule, Subst, Expression))
    goRules _ [] = pure Nothing
    goRules expr (rule : rest) =
      matchFirst [substEmpty] expr rule ctx >>= \case
        Just subst -> Just . (,,) rule subst <$!> buildExpressionThrows rule.result subst
        Nothing -> goRules expr rest
    goInside :: Expression -> Rewriting (Expression, Spot)
    goInside term@(ExFormation bds) =
      (\found -> (intact bds term ExFormation (map fst found), below (map snd found)))
        <$> mapM goBinding bds
    goInside term@(ExApplication expr arg) =
      ( \(inner, spot) (arg', spot') -> (intact (expr, arg) term (uncurry ExApplication) (inner, arg'), below [spot, spot'])
      )
        <$> goExpr expr
        <*> goArgument arg
    goInside term@(ExDispatch expr attr) = Bifunctor.first (intact expr term (`ExDispatch` attr)) <$> goExpr expr
    goInside term@(ExPhiMeet prefix idx expr) = Bifunctor.first (intact expr term (ExPhiMeet prefix idx)) <$> goExpr expr
    goInside term@(ExPhiAgain prefix idx expr) = Bifunctor.first (intact expr term (ExPhiAgain prefix idx)) <$> goExpr expr
    goInside expr = pure (expr, Untouched)
    goBinding :: Binding -> Rewriting (Binding, Spot)
    goBinding bd@(BiTau attr expr) = Bifunctor.first (intact expr bd (BiTau attr)) <$> goExpr expr
    goBinding bd = pure (bd, Untouched)
    goArgument :: Argument -> Rewriting (Argument, Spot)
    goArgument arg@(ArTau attr expr) = Bifunctor.first (intact expr arg (ArTau attr)) <$> goExpr expr
    below :: [Spot] -> Spot
    below spots
      | any touched spots = Below
      | otherwise = Untouched
    touched :: Spot -> Bool
    touched Untouched = False
    touched _ = True

rebuilt :: Trace -> IO [Expression]
rebuilt (Trace table) =
  concat
    <$> sequence
      [ remade <$> spelled [rule.pattern] subst <*> spelled (rule.result : extras rule) subst
      | (_, (_, Fired rule subst)) <- concat (IntMap.elems table)
      ]
  where
    spelled :: [Expression] -> Subst -> IO [Expression]
    spelled shapes subst = mapM (`buildExpressionThrows` subst) [shape | shape@(ExFormation _) <- concatMap within shapes]
    extras :: Y.Rule -> [Expression]
    extras rule = [arg | extra <- fromMaybe [] rule.where_, Y.ArgExpression arg <- extra.args]
    within :: Expression -> [Expression]
    within shape = shape : concatMap within (subterms shape)

retraced ::
  RuleContext -> (Expression -> Expression) -> Trace -> Expression -> Expression -> IO Expression
retraced ctx plain (Trace table) whole shadow = evalStateT (goExpr whole shadow) IntMap.empty
  where
    goExpr :: Expression -> Expression -> Retracing Expression
    goExpr term shade = case lookup term (IntMap.findWithDefault [] (hashExpression term) table) of
      Just (made, Fired rule subst) -> once term shade (lift (goFired rule subst made term shade))
      Just (made, Below) -> once term shade (goInside made term shade)
      _ -> pure shade
    once :: Expression -> Expression -> Retracing Expression -> Retracing Expression
    once term shade walk =
      gets (lookup (term, shade) . IntMap.findWithDefault [] (hashExpression shade))
        >>= maybe
          ( walk >>= \made -> made <$ modify' (IntMap.insertWith (++) (hashExpression shade) [((term, shade), made)])
          )
          pure
    goFired :: Y.Rule -> Subst -> Expression -> Expression -> Expression -> IO Expression
    goFired rule subst made redex shade
      | blind rule =
          matchFirst [substEmpty] (evalState (goOrdered redex shade) IntMap.empty) rule ctx >>= \case
            Just subst'
              | agreeing subst subst' ->
                  buildExpressionThrows rule.result subst' >>= \built -> if plain built == made then pure built else goCarried rule subst made redex shade
            _ -> goCarried rule subst made redex shade
      | otherwise = goCarried rule subst made redex shade
    goOrdered ::
      Expression ->
      Expression ->
      State (IntMap.IntMap [((Expression, Expression), Expression)]) Expression
    goOrdered term shade
      | bottomless term = pure term
      | otherwise =
          gets (lookup (term, shade) . IntMap.findWithDefault [] (hashExpression shade))
            >>= maybe
              ( goAligned term shade >>= \made -> made <$ modify' (IntMap.insertWith (++) (hashExpression shade) [((term, shade), made)])
              )
              pure
    goAligned ::
      Expression ->
      Expression ->
      State (IntMap.IntMap [((Expression, Expression), Expression)]) Expression
    goAligned term shade = case (term, shade) of
      (ExFormation bds, ExFormation shades)
        | partners <- partnered bds shades
        , length partners == length bds
        , length bds == length shades ->
            ExFormation <$> mapM (uncurry goOrderedBinding) partners
      (ExApplication expr (ArTau attr arg), ExApplication expr' (ArTau attr' arg'))
        | attr == attr' ->
            (\inner body -> ExApplication inner (ArTau attr' body))
              <$> goOrdered expr expr'
              <*> goOrdered arg arg'
      (ExDispatch expr attr, ExDispatch expr' attr')
        | attr == attr' -> (`ExDispatch` attr') <$> goOrdered expr expr'
      (ExPhiMeet _ _ expr, ExPhiMeet prefix idx expr') -> ExPhiMeet prefix idx <$> goOrdered expr expr'
      (ExPhiAgain _ _ expr, ExPhiAgain prefix idx expr') -> ExPhiAgain prefix idx <$> goOrdered expr expr'
      _ -> pure shade
    goOrderedBinding ::
      Binding -> Binding -> State (IntMap.IntMap [((Expression, Expression), Expression)]) Binding
    goOrderedBinding (BiTau _ body) (BiTau attr body') = BiTau attr <$> goOrdered body body'
    goOrderedBinding _ bd = pure bd
    goCarried :: Y.Rule -> Subst -> Expression -> Expression -> Expression -> IO Expression
    goCarried rule (Subst found) made redex shade =
      (\built -> if plain built == made then built else made)
        <$!> buildExpressionThrows rule.result (Subst (Map.mapWithKey carried found))
      where
        carried :: Matcher.Meta -> MetaValue -> MetaValue
        carried (Matcher.Named name) value | name `notElem` metas rule.pattern = value
        carried _ value = shadowed value
        shadowed :: MetaValue -> MetaValue
        shadowed (MvExpression value) = MvExpression (shaded value)
        shadowed (MvBindings bds) = MvBindings (map shadowedBinding bds)
        shadowed value = value
        shadowedBinding :: Binding -> Binding
        shadowedBinding (BiTau attr body) = BiTau attr (shaded body)
        shadowedBinding bd = bd
        shaded :: Expression -> Expression
        shaded value
          | bottomless value = value
          | otherwise = case maybe [] nub (lookup value (IntMap.findWithDefault [] (hashExpression value) shades)) of
              [one] -> one
              _ -> value
        shades :: IntMap.IntMap [(Expression, [Expression])]
        shades = fst (execState (goShades redex shade) (IntMap.empty, IntMap.empty))
        goShades ::
          Expression ->
          Expression ->
          State (IntMap.IntMap [(Expression, [Expression])], IntMap.IntMap [(Expression, Expression)]) ()
        goShades term image
          | bottomless term = pure ()
          | otherwise = do
              seen <- gets (elem (term, image) . IntMap.findWithDefault [] (hashExpression image) . snd)
              unless seen $ do
                modify'
                  ( \(known, visited) ->
                      ( IntMap.alter (Just . placed term image . fromMaybe []) (hashExpression term) known
                      , IntMap.insertWith (++) (hashExpression image) [(term, image)] visited
                      )
                  )
                mapM_ (uncurry goShades) (pairs term image)
        placed :: Expression -> Expression -> [(Expression, [Expression])] -> [(Expression, [Expression])]
        placed term image known = case lookup term known of
          Just shadows -> (term, image : shadows) : filter ((/= term) . fst) known
          Nothing -> (term, [image]) : known
        pairs :: Expression -> Expression -> [(Expression, Expression)]
        pairs (ExFormation bds) (ExFormation bds') = [(body, body') | (BiTau _ body, BiTau _ body') <- partnered bds bds']
        pairs (ExApplication expr (ArTau attr arg)) (ExApplication expr' (ArTau attr' arg')) = (expr, expr') : [(arg, arg') | attr == attr']
        pairs (ExDispatch expr _) (ExDispatch expr' _) = [(expr, expr')]
        pairs (ExPhiMeet _ _ expr) (ExPhiMeet _ _ expr') = [(expr, expr')]
        pairs (ExPhiAgain _ _ expr) (ExPhiAgain _ _ expr') = [(expr, expr')]
        pairs _ _ = []
    goInside :: Expression -> Expression -> Expression -> Retracing Expression
    goInside made term shade = case (term, shade) of
      (ExFormation bds, ExFormation shades)
        | partners <- partnered bds shades
        , length partners == length bds
        , length bds == length shades ->
            intact shades shade ExFormation <$> mapM (uncurry goBinding) partners
      (ExApplication expr (ArTau attr arg), ExApplication expr' (ArTau attr' arg'))
        | attr == attr' ->
            ( \inner body ->
                intact
                  (expr', arg')
                  shade
                  (\(inner', body') -> ExApplication inner' (ArTau attr' body'))
                  (inner, body)
            )
              <$> goExpr expr expr'
              <*> goExpr arg arg'
      (ExDispatch expr attr, ExDispatch expr' attr')
        | attr == attr' -> intact expr' shade (`ExDispatch` attr') <$> goExpr expr expr'
      (ExPhiMeet _ _ expr, ExPhiMeet prefix idx expr') -> intact expr' shade (ExPhiMeet prefix idx) <$> goExpr expr expr'
      (ExPhiAgain _ _ expr, ExPhiAgain prefix idx expr') -> intact expr' shade (ExPhiAgain prefix idx) <$> goExpr expr expr'
      _ -> pure made
    goBinding :: Binding -> Binding -> Retracing Binding
    goBinding (BiTau _ body) bd@(BiTau attr body') = intact body' bd (BiTau attr) <$> goExpr body body'
    goBinding _ bd = pure bd
    partnered :: [Binding] -> [Binding] -> [(Binding, Binding)]
    partnered bds shades = mapMaybe (\bd -> attributeFromBinding bd >>= fmap ((,) bd) . (`Map.lookup` index)) bds
      where
        index :: Map Attribute Binding
        index = Map.fromList (mapMaybe (\bd -> (\attr -> (attr, bd)) <$> attributeFromBinding bd) shades)
    agreeing :: Subst -> Subst -> Bool
    agreeing (Subst found) (Subst found') = and (Map.intersectionWith same found found')
      where
        same :: MetaValue -> MetaValue -> Bool
        same (MvAttribute attr) (MvAttribute attr') = attr == attr'
        same _ _ = True
    blind :: Y.Rule -> Bool
    blind rule =
      isNothing rule.when
        && isNothing rule.having
        && isNothing rule.where_
        && maybe False (\names -> nub names == names) (spots rule.pattern)
    spots :: Expression -> Maybe [Text]
    spots ExTermination = Nothing
    spots (ExMeta name) = Just [name]
    spots (ExFormation bds) = concat <$> mapM spotted bds
    spots (ExApplication expr (ArTau _ arg)) = (++) <$> spots expr <*> spots arg
    spots (ExDispatch expr _) = spots expr
    spots (ExPhiMeet _ _ expr) = spots expr
    spots (ExPhiAgain _ _ expr) = spots expr
    spots _ = Just []
    spotted :: Binding -> Maybe [Text]
    spotted (BiTau _ expr) = spots expr
    spotted (BiMeta name) = Just [name]
    spotted _ = Just []

type Minting = (Int, [(Int, Bytes)])

symbolized ::
  Lambdas -> (Expression -> Bool) -> Expression -> Int -> (Expression, [(Int, Bytes)], Int)
symbolized registered declares term spent = case runState (goExpr term) (spent, []) of
  (masked, (spent', known)) -> (masked, reverse known, spent')
  where
    goExpr :: Expression -> State Minting Expression
    goExpr whole@(ExFormation bds) =
      intact bds whole ExFormation
        <$> mapM
          ( spared
              (snd <$> sited registered bds)
              (goBinding (Just AtLambda `elem` map attributeFromBinding bds) (declares whole))
          )
          bds
    goExpr whole@(ExApplication expr arg) = intact (expr, arg) whole (uncurry ExApplication) <$> ((,) <$> goExpr expr <*> goArgument arg)
    goExpr whole@(ExDispatch expr attr) = intact expr whole (`ExDispatch` attr) <$> goExpr expr
    goExpr (ExPhiMeet prefix idx expr) = ExPhiMeet prefix idx <$> goExpr expr
    goExpr (ExPhiAgain prefix idx expr) = ExPhiAgain prefix idx <$> goExpr expr
    goExpr expr = pure expr
    spared :: Maybe Binding -> (Binding -> State Minting Binding) -> Binding -> State Minting Binding
    spared (Just site) _ bd | bd == site = pure bd
    spared _ walk bd = walk bd
    goBinding :: Bool -> Bool -> Binding -> State Minting Binding
    goBinding _ _ (BiDelta bts) =
      state
        (\(count, known) -> (BiLambda (FnSymbol (succ count)), (succ count, (succ count, bts) : known)))
    goBinding atom own bd@(BiTau attr expr) | atom || (attr == AtPhi && not own) = intact expr bd (BiTau attr) <$> goExpr expr
    goBinding _ _ bd = pure bd
    goArgument :: Argument -> State Minting Argument
    goArgument arg@(ArTau attr expr)
      | attr `elem` sites registered = pure arg
      | otherwise = intact expr arg (ArTau attr) <$> goExpr expr
