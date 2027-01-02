{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module Emit (emitted) where

import AST
import Control.Monad (zipWithM)
import Data.Char (isAlphaNum, isDigit, toLower, toUpper)
import Data.List (intercalate, mapAccumL, nub, partition)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import qualified Data.Set as Set
import qualified Data.Text as T
import Deps (Judgment)
import qualified Inference as In
import Matcher (Meta (..), loose)
import Rule (redex)
import Text.Printf (printf)
import qualified Yaml as Y

data Scope = Scope (Map.Map Meta String) (Map.Map Expression String) Int

newtype Emitting a = Emitting (Scope -> Either String (a, Scope))

instance Functor Emitting where
  fmap func (Emitting walk) = Emitting (fmap (\(value, scope) -> (func value, scope)) . walk)

instance Applicative Emitting where
  pure value = Emitting (\scope -> Right (value, scope))
  Emitting left <*> Emitting right = Emitting $ \scope -> do
    (func, scope') <- left scope
    (value, scope'') <- right scope'
    Right (func value, scope'')

instance Monad Emitting where
  Emitting walk >>= next = Emitting $ \scope -> do
    (value, scope') <- walk scope
    let Emitting walk' = next value
    walk' scope'

data Qual
  = Gen Pat String
  | Guard String
  | Let String String

data Pat
  = PVar String
  | PCon String [Pat]
  | PPair Pat Pat
  | PNil

emitted ::
  [Y.Rule] ->
  [Y.Rule] ->
  [Y.ContextualizeRule] ->
  [Y.MorphRule] ->
  [Y.DataizeRule] ->
  [String] ->
  Either String String
emitted builtin custom contextual morphs dataizes sources = do
  let rules = zip (named (map (.name) (builtin ++ custom))) (builtin ++ custom)
  functions <- mapM rewriting rules
  equations <- zipWithM contextualizing (named (map (.name) contextual)) contextual
  morphings <- zipWithM morphing (named (map (.name) morphs)) morphs
  dataizations <- zipWithM dataizing (named (map (.name) dataizes)) dataizes
  let body =
        unlines
          ( [ "compiled :: Maybe En.Engine"
            , "compiled ="
            , "  Just"
            , "    En.Engine"
            , "      { En._normalization = normalization"
            , "      , En._matching = \\universe -> Set.fromList . matching universe"
            , "      , En._rules = steps"
            , "      , En._normal = nf"
            , "      , En._contextualize = \\term context -> either E.throwIO pure (contextualize term context)"
            , "      , En._morphing = morphings"
            , "      , En._dataization = dataizations"
            , "      , En._sources = sources"
            , "      , En._cheats = False"
            , "      }"
            , ""
            , "-- The steps of the built-in rules of normalization, in the order of the rules."
            , "normalization :: [Ru.Step]"
            , "normalization = " ++ listed (map (("step" ++) . fst) (take (length builtin) rules))
            , ""
            , "-- The steps of every rule compiled, by the text of the rule."
            , "steps :: Map.Map String Ru.Step"
            , "steps ="
            , "  Map.fromList " ++ listed [printf "(%s, step%s)" (show (show rule)) name | (name, rule) <- rules]
            , ""
            , "-- The rules of 𝕄, in the order of their files."
            , "morphings :: [(String, In.Inference Expression)]"
            , "morphings = "
                ++ listed
                  [ printf "(%s, In.direct morphing%s)" (show rule.name) name
                  | (rule, name) <- zip morphs (named (map (.name) morphs))
                  ]
            , ""
            , "-- The rules of 𝔻, in the order of their files."
            , "dataizations :: [In.Inference Bytes]"
            , "dataizations = " ++ listed (map ("In.direct dataization" ++) (named (map (.name) dataizes)))
            , ""
            , "-- The texts of the built-in rules of all four judgments this module is made of."
            , "sources :: [String]"
            , "sources = " ++ listed (map show sources)
            , ""
            , "-- Whether the term is a normal form: no built-in rule of normalization"
            , "-- matches anywhere inside it."
            , "-- A rule asking a meta for a normal form asks it of a part of the term,"
            , "-- and a part that is no normal form holds a match the walk meets anyway,"
            , "-- so the walk takes every such part for a normal form (#2409)."
            , "nf :: Expression -> Bool"
            , "nf = Ru.normalWith (not . null . matchingBy (const True) Nothing)"
            , ""
            , "-- The numbers of the built-in rules of normalization matching somewhere in"
            , "-- the term, in the order one walk over it meets them, told the world the"
            , "-- term stands in."
            , "matching :: Maybe Expression -> Expression -> [Int]"
            , "matching = matchingBy nf"
            , ""
            , "-- The numbers of the built-in rules of normalization matching somewhere in"
            , "-- the term, a rule asking a meta for a normal form told it by the test."
            , "matchingBy :: (Expression -> Bool) -> Maybe Expression -> Expression -> [Int]"
            , "matchingBy normal ="
            , "  M.hits"
            , "    "
                ++ listed'
                  4
                  [ printf "(%d, %s, rewrite%s normal)" idx (show (redex rule)) name
                  | (idx, (name, rule)) <- zip [0 :: Int ..] (take (length builtin) rules)
                  ]
            , ""
            , "-- The Contextualization function 𝒞, the conclusion of the one rule matching"
            , "-- the term and the context."
            , "contextualize :: Expression -> Expression -> Either C.ContextualizeException Expression"
            , "contextualize ="
            , "  C.tabled"
            , "    ( \\recursion term context ->"
            , "        concat"
            , "          "
                ++ listed'
                  10
                  [printf "contextualize%s recursion term context" name | name <- named (map (.name) contextual)]
            , "    )"
            , ""
            ]
              ++ functions
              ++ equations
              ++ morphings
              ++ dataizations
          )
  Right (header ++ imports body ++ "\n" ++ body)
  where
    header :: String
    header =
      unlines
        [ "-- The built-in rules of phino, and the rules of '--rule' it was given, as"
        , "-- Haskell: this module is written by 'phino compile' and a build with the"
        , "-- flag 'compiled' links it in (#1617). The next 'phino compile' writes it"
        , "-- anew, so a change belongs to the rules of YAML and not to it."
        , "module Compiled (compiled) where"
        , ""
        ]
    imports :: String -> String
    imports body =
      unlines
        ( "import AST"
            : [ line
              | (qualifier, line) <-
                  [ ("B.", "import qualified Builder as B")
                  , ("C.", "import qualified Contextualize as C")
                  , ("D.", "import qualified Deps as D")
                  , ("E.", "import qualified Control.Exception as E")
                  , ("En.", "import qualified Engine as En")
                  , ("Ex.", "import qualified Control.Monad.Trans.Except as Ex")
                  , ("In.", "import qualified Inference as In")
                  , ("M.", "import qualified Matcher as M")
                  , ("Map.", "import qualified Data.Map.Strict as Map")
                  , ("R.", "import qualified Rewriter as R")
                  , ("Ru.", "import qualified Rule as Ru")
                  , ("Set.", "import qualified Data.Set as Set")
                  , ("T.", "import qualified Data.Text as T")
                  ]
              , qualifier `elem` qualifiers body
              ]
        )
    qualifiers :: String -> [String]
    qualifiers body =
      [ takeWhile (/= '.') word ++ "." | word <- words (map spaced body), '.' `elem` word, isUpperStart word
      ]
    spaced :: Char -> Char
    spaced char
      | isAlphaNum char || char == '.' || char == '_' = char
      | otherwise = ' '
    isUpperStart :: String -> Bool
    isUpperStart (first : _) = first `elem` ['A' .. 'Z']
    isUpperStart [] = False

named :: [String] -> [String]
named names = snd (mapAccumL unique (Set.fromList stems) (zip [0 :: Int ..] stems))
  where
    stems :: [String]
    stems = map camel names
    unique :: Set.Set String -> (Int, String) -> (Set.Set String, String)
    unique taken (idx, name)
      | length (filter (== name) stems) > 1 =
          let chosen = available (name ++ show idx)
           in (Set.insert chosen taken, chosen)
      | otherwise = (taken, name)
      where
        available :: String -> String
        available candidate
          | candidate `Set.member` taken = available (candidate ++ "_")
          | otherwise = candidate
    camel :: String -> String
    camel name = case filter
      isAlphaNum
      (concatMap upper (words (map (\char -> if isAlphaNum char then char else ' ') name))) of
      [] -> "Rule"
      word@(first : _)
        | isDigit first -> "Rule" ++ word
        | otherwise -> word
    upper :: String -> String
    upper (first : rest) = toUpper first : rest
    upper [] = []

rewriting :: (String, Y.Rule) -> Either String String
rewriting (name, rule) = do
  refused
  (quals, result) <- walked $ do
    pattern' <- matching rule.pattern "term"
    when' <- maybe (pure []) (fmap (pure . Guard) . condition "normal") rule.when
    absolute <- mapM (fmap (\var -> Guard ("Ru.xiFree " ++ var)) . held) (prefixed "k" rule.pattern)
    normal <-
      mapM
        (fmap (\var -> Guard ("Ru.normalHeld normal " ++ var)) . held)
        (prefixed "n" rule.pattern ++ prefixed "k" rule.pattern)
    extras <- concat <$> mapM extended (fromMaybe [] rule.where_)
    result <-
      built True rule.result >>= maybe (refuse "its result names a meta its pattern does not bind") pure
    pure (pattern' ++ when' ++ absolute ++ normal ++ extras, result)
  let body = comprehension quals result
      universe = if "universe" `elem` tokens body then "universe" else "_"
  Right
    ( unlines
        [ printf "-- The rule '%s'." (unwords (lines rule.name))
        , printf "step%s :: Ru.Step" name
        , printf "step%s = R.directed %s %s rewrite%s" name (show rule.name) (show (redex rule)) name
        , ""
        , printf "rewrite%s :: (Expression -> Bool) -> Maybe Expression -> Expression -> [Expression]" name
        , printf
            "rewrite%s %s %s %s ="
            name
            (if "normal" `elem` tokens body then "normal" else "_")
            universe
            (if "term" `elem` tokens body then "term" else "_")
        , body
        ]
    )
  where
    refused :: Either String ()
    refused
      | isJust rule.having =
          Left (printf "The rule '%s' cannot be compiled, since it has a 'having' condition" rule.name)
      | otherwise = Right ()
    walked :: Emitting a -> Either String a
    walked (Emitting walk) =
      either
        (Left . printf "The rule '%s' cannot be compiled, since %s" rule.name)
        (Right . fst)
        (walk (Scope Map.empty Map.empty 1))
    extended :: Y.Extra -> Emitting [Qual]
    extended extra = case (extra.meta, extra.function, extra.args) of
      (Y.ArgExpression (ExMeta meta), "contextualize", [Y.ArgExpression expr, Y.ArgExpression context]) -> do
        expr' <- argument expr
        context' <- argument context
        into meta (printf "either E.throw id (contextualize %s %s)" expr' context')
      (Y.ArgExpression (ExMeta meta), "named", [Y.ArgExpression expr]) -> do
        expr' <- argument expr
        into meta (printf "B.nameIn universe %s" expr')
      (_, func, _) ->
        refuse
          (printf "its 'where' calls the function '%s', which only 'contextualize' and 'named' can be" func)
    argument :: Expression -> Emitting String
    argument expr =
      built True expr
        >>= maybe (refuse "its 'where' names a meta its pattern does not bind") (pure . parens)
    into :: T.Text -> String -> Emitting [Qual]
    into meta value =
      known (Named meta) >>= \case
        Just var -> pure [Guard (printf "%s == %s" var (parens value))]
        Nothing -> do
          let var = variable (Named meta)
          bind (Named meta) var
          pure [Let var value]

contextualizing :: String -> Y.ContextualizeRule -> Either String String
contextualizing name rule = do
  (quals, result) <- walked $ do
    term <- matching rule.match "term"
    context <- matching rule.cmatch "context"
    premises <- mapM premised rule.premises
    result <-
      resulted rule.match rule.cresult >>= maybe (refuse "its conclusion names a meta nothing binds") pure
    pure (term ++ context, conclusion premises result)
  let body = comprehension quals result
      arg var = if var `elem` tokens body then var else "_"
  Right
    ( unlines
        [ printf "-- The contextualization rule '%s'." (unwords (lines rule.name))
        , printf "contextualize%s :: C.Rules" name
        , printf "contextualize%s %s %s %s =" name (arg "recursion") (arg "term") (arg "context")
        , body
        ]
    )
  where
    walked :: Emitting a -> Either String a
    walked (Emitting walk) =
      either
        (Left . printf "The contextualization rule '%s' cannot be compiled, since %s" rule.name)
        (Right . fst)
        (walk (Scope Map.empty Map.empty 1))
    resulted :: Expression -> Expression -> Emitting (Maybe String)
    resulted (ExFormation [BiMeta matched]) (ExFormation [BiMeta result])
      | matched == result = pure (Just "B.validated term")
    resulted _ expr = built True expr
    premised :: Y.Premise -> Emitting (String, String)
    premised (Y.Premise result (Y.OpContextualize inner outer)) = do
      inner' <- built True inner >>= maybe (refuse "a premise names a meta nothing binds") (pure . parens)
      outer' <- built True outer >>= maybe (refuse "a premise names a meta nothing binds") (pure . parens)
      var <- introduced result
      pure (var, printf "C.premise recursion %s %s" inner' outer')
    premised premise = refuse (printf "its premise '%s' is not a contextualization" (T.unpack premise.result))
    conclusion :: [(String, String)] -> String -> String
    conclusion [] result = printf "(%s, pure (Right %s))" (show rule.name) (parens result)
    conclusion premises result =
      printf
        "(%s, Ex.runExceptT (do { %s; pure %s }))"
        (show rule.name)
        (intercalate "; " [printf "%s <- %s" var call | (var, call) <- premises])
        (parens result)

morphing :: String -> Y.MorphRule -> Either String String
morphing name rule =
  inferring
    "morphing"
    ("morphing" ++ name, "Expression")
    (Y.Rule rule.name Nothing Nothing rule.match ExRoot rule.when Nothing Nothing)
    rule.ematch
    (built True)
    (In.morphingSpine rule)

dataizing :: String -> Y.DataizeRule -> Either String String
dataizing name rule =
  inferring
    "dataization"
    ("dataization" ++ name, "Bytes")
    (Y.Rule rule.name Nothing Nothing rule.match ExRoot rule.when Nothing Nothing)
    rule.ematch
    builtBytes
    (In.dataizationSpine rule)

inferring ::
  forall value.
  String ->
  (String, String) ->
  Y.Rule ->
  Expression ->
  (value -> Emitting (Maybe String)) ->
  Either String ([Y.Premise], In.Conclusion value) ->
  Either String String
inferring kind (name, answer) rule ematch builder spine = do
  (sides, conclusion) <- either (Left . refusal) Right spine
  (quals, result) <- walked $ do
    universe <- matching ematch "universe"
    term <- matching rule.pattern "term"
    when' <- maybe (pure []) (fmap (pure . Guard) . condition "nf") rule.when
    absolute <- mapM (fmap (\var -> Guard ("Ru.xiFree " ++ var)) . held) (prefixed "k" rule.pattern)
    normal <-
      mapM
        (fmap (\var -> Guard ("Ru.normalHeld nf " ++ var)) . held)
        (prefixed "n" rule.pattern ++ prefixed "k" rule.pattern)
    result <- premised sides conclusion
    pure (universe ++ term ++ when' ++ absolute ++ normal, result)
  let body = comprehension quals result
      arg var = if var `elem` tokens body then var else "_"
  Right
    ( unlines
        [ printf "-- The %s rule '%s'." kind (unwords (lines rule.name))
        , printf "%s :: Expression -> Expression -> [In.Premises %s]" name answer
        , printf "%s %s %s =" name (arg "term") (arg "universe")
        , body
        ]
    )
  where
    refusal :: String -> String
    refusal = printf "The %s rule '%s' cannot be compiled, since %s" kind rule.name
    walked :: Emitting a -> Either String a
    walked (Emitting walk) = either (Left . refusal) (Right . fst) (walk (Scope Map.empty Map.empty 1))
    premised :: [Y.Premise] -> In.Conclusion value -> Emitting String
    premised [] conclusion = ("In.Concludes " ++) . parens <$> concluded conclusion
    premised (premise : rest) conclusion = do
      (constructor, first, second) <- case premise.operation of
        Y.OpMorph expr world -> (,,) "In.Morphs" <$> argued "a premise" expr <*> argued "a premise" world
        Y.OpEvaluate expr world -> (,,) "In.Evaluates" <$> argued "a premise" expr <*> argued "a premise" world
        Y.OpContextualize expr context -> (,,) "In.Contextualizes" <$> argued "a premise" expr <*> argued "a premise" context
        _ ->
          refuse
            ( printf
                "its premise '%s' runs beside the spine, which only a 'morph', an 'evaluate' or a 'contextualize' can"
                (T.unpack premise.result)
            )
      var <- introduced premise.result
      next <- premised rest conclusion
      pure
        ( printf
            "%s %s %s (\\%s -> pure %s)"
            constructor
            first
            second
            (if var `elem` tokens next then var else "_")
            (parens next)
        )
    concluded :: In.Conclusion value -> Emitting String
    concluded (In.Answered step value) =
      printf "In.Answered %s %s" (stepped step) . parens
        <$> (builder value >>= maybe (refuse "its conclusion names a meta nothing binds") pure)
    concluded (In.Onward way expr world) =
      printf "In.Onward %s %s %s"
        <$> (parens <$> wayOf way)
        <*> argued "its conclusion" expr
        <*> argued "its conclusion" world
    wayOf :: In.Way -> Emitting String
    wayOf (In.Taken step) = pure ("In.Taken " ++ stepped step)
    wayOf (In.Normalized step) = pure ("In.Normalized " ++ stepped step)
    wayOf (In.Named step) = pure ("In.Named " ++ stepped step)
    wayOf (In.Staged stage) = ("In.Staged " ++) <$> argued "its conclusion" stage
    argued :: String -> Expression -> Emitting String
    argued place expr = built True expr >>= maybe (refuse (printf "%s names a meta nothing binds" place)) (pure . parens)
    stepped :: (Judgment, String) -> String
    stepped (judgment, verb) = printf "(D.%s, %s)" (show judgment) (show verb)

comprehension :: [Qual] -> String -> String
comprehension quals result = case fst (foldr written ([], Set.fromList (tokens result)) quals) of
  [] -> "  [" ++ result ++ "]"
  first : rest -> "  [ " ++ result ++ "\n  | " ++ first ++ concatMap ("\n  , " ++) rest ++ "\n  ]"
  where
    written :: Qual -> ([String], Set.Set String) -> ([String], Set.Set String)
    written (Gen pat source) (lines', used) = ((pattern' used pat ++ " <- " ++ source) : lines', grown source used)
    written (Guard guard) (lines', used) = (guard : lines', grown guard used)
    written (Let var value) (lines', used)
      | var `Set.member` used = (("let " ++ var ++ " = " ++ value) : lines', grown value used)
      | otherwise = (lines', used)
    grown :: String -> Set.Set String -> Set.Set String
    grown text used = foldr Set.insert used (tokens text)
    pattern' :: Set.Set String -> Pat -> String
    pattern' used (PVar var)
      | var `Set.member` used = var
      | otherwise = "_"
    pattern' _ (PCon con []) = con
    pattern' used (PCon con pats) = con ++ " " ++ unwords (map (atomic used) pats)
    pattern' used (PPair left right) = "(" ++ pattern' used left ++ ", " ++ pattern' used right ++ ")"
    pattern' _ PNil = "[]"
    atomic :: Set.Set String -> Pat -> String
    atomic used pat@(PCon _ (_ : _)) = "(" ++ pattern' used pat ++ ")"
    atomic used pat = pattern' used pat

tokens :: String -> [String]
tokens = words . map (\char -> if isAlphaNum char || char == '_' || char == '\'' then char else ' ')

matching :: Expression -> String -> Emitting [Qual]
matching (ExMeta meta) var = meta' (Named meta) var
matching (ExAny slot) var = meta' (Anon slot) var
matching ExXi var = pure [Gen (PCon "ExXi" []) (single var)]
matching ExRoot var = pure [Gen (PCon "ExRoot" []) (single var)]
matching ExTermination var = pure [Gen (PCon "ExTermination" []) (single var)]
matching form@(ExFormation bds) var = do
  inner <- fresh
  novel <- case partition loose bds of
    ([BiMeta group], [BiTau _ (ExMeta value)]) -> all isNothing <$> mapM (known . Named) [group, value]
    _ -> pure False
  rest <- bindings bds inner
  case rest of
    Gen (PPair (PVar chosen) _) _ : _ | novel -> retain form (printf "B.validated (relocated %s %s)" var chosen)
    _ -> pure ()
  pure (Gen (PCon "ExFormation" [PVar inner]) (single var) : rest)
matching (ExDispatch expr attr) var = do
  head' <- fresh
  attr' <- fresh
  attribute' <- attribute attr attr'
  expression <- matching expr head'
  pure (Gen (PCon "ExDispatch" [PVar head', PVar attr']) (single var) : attribute' ++ expression)
matching (ExApplication expr (ArTau attr arg)) var = do
  head' <- fresh
  attr' <- fresh
  arg' <- fresh
  attribute' <- attribute attr attr'
  expression <- matching expr head'
  argument <- matching arg arg'
  pure
    ( Gen (PCon "ExApplication" [PVar head', PCon "ArTau" [PVar attr', PVar arg']]) (single var)
        : attribute'
        ++ expression
        ++ argument
    )
matching expr _ =
  refuse (printf "its pattern holds the term '%s', which only a rule of YAML can match" (show expr))

bindings :: [Binding] -> String -> Emitting [Qual]
bindings bds = picked [bd | bd <- bds, not (loose bd)]
  where
    picked :: [Binding] -> String -> Emitting [Qual]
    picked [] var = case filter loose bds of
      [] -> pure [Gen PNil (single var)]
      [BiMeta meta] -> grouped (Named meta) var
      [BiAny _] -> pure []
      _ ->
        refuse "its pattern holds a formation with two binding metas, which match bindings in no single way"
    picked (bd : rest) var = do
      first <- fresh
      after <- fresh
      binding' <- binding bd first
      others <- picked rest after
      pure (Gen (PPair (PVar first) (PVar after)) ("M.picks " ++ var) : binding' ++ others)
    grouped :: Meta -> String -> Emitting [Qual]
    grouped key var =
      known key >>= \case
        Just bound -> pure [Guard (printf "ExFormation %s == ExFormation %s" bound var)]
        Nothing -> bind key var >> pure []

binding :: Binding -> String -> Emitting [Qual]
binding (BiVoid attr) var = do
  attr' <- fresh
  attribute' <- attribute attr attr'
  pure (Gen (PCon "BiVoid" [PVar attr']) (single var) : attribute')
binding (BiTau attr expr) var = do
  attr' <- fresh
  expr' <- fresh
  attribute' <- attribute attr attr'
  expression <- matching expr expr'
  pure (Gen (PCon "BiTau" [PVar attr', PVar expr']) (single var) : attribute' ++ expression)
binding (BiDelta (BtMeta meta)) var = do
  data' <- fresh
  bound <- meta' (Named meta) data'
  pure (Gen (PCon "BiDelta" [PVar data']) (single var) : bound)
binding (BiDelta (BtAny _)) var = pure [Gen (PCon "BiDelta" [PVar "_"]) (single var)]
binding (BiDelta bts) var = do
  data' <- fresh
  pure
    [ Gen (PCon "BiDelta" [PVar data']) (single var)
    , Guard (printf "%s == %s" data' (parens (show bts)))
    ]
binding (BiLambda (FnMeta meta)) var = do
  func <- fresh
  bound <- meta' (Named meta) func
  pure (Gen (PCon "BiLambda" [PVar func]) (single var) : Guard ("M.named " ++ func) : bound)
binding (BiLambda (FnAny _)) var = do
  func <- fresh
  pure [Gen (PCon "BiLambda" [PVar func]) (single var), Guard ("M.named " ++ func)]
binding (BiLambda (FnFresh _)) _ = refuse "its pattern asks for a fresh symbol"
binding (BiLambda func) var = do
  func' <- fresh
  literal <- function func
  pure [Gen (PCon "BiLambda" [PVar func']) (single var), Guard (printf "%s == %s" func' literal)]
binding bd _ = refuse (printf "its pattern holds the binding '%s' where a single binding stands" (show bd))

attribute :: Attribute -> String -> Emitting [Qual]
attribute (AtMeta meta) var = meta' (Named meta) var
attribute (AtAny _) _ = pure []
attribute attr var = (\literal -> [Guard (printf "%s == %s" var literal)]) <$> attributed attr

meta' :: Meta -> String -> Emitting [Qual]
meta' key var =
  known key >>= \case
    Just bound -> pure [Guard (printf "%s == %s" bound var)]
    Nothing -> bind key var >> pure []

prefixed :: String -> Expression -> [Meta]
prefixed prefix = nub . go
  where
    go :: Expression -> [Meta]
    go (ExMeta meta)
      | T.pack prefix `T.isPrefixOf` meta = [Named meta]
    go (ExAny slot@(Slot kind _))
      | T.pack prefix `T.isPrefixOf` kind = [Anon slot]
    go (ExFormation bds) = concat [go expr | BiTau _ expr <- bds]
    go (ExApplication expr (ArTau _ arg)) = go expr ++ go arg
    go (ExDispatch expr _) = go expr
    go _ = []

condition :: String -> Y.Condition -> Emitting String
condition test (Y.And conds) = parens . intercalate " && " <$> mapM (condition test) conds
condition test (Y.Or conds) = parens . intercalate " || " <$> mapM (condition test) conds
condition test (Y.Not cond) = ("not " ++) . parens <$> condition test cond
condition _ (Y.In attrs bds) = present True attrs bds
condition _ (Y.Disjoint attrs bds) = present False attrs bds
condition _ (Y.Eq (Y.CmpNum left) (Y.CmpNum right)) = compared "==" <$> number left <*> number right
condition _ (Y.Gt (Y.CmpNum left) (Y.CmpNum right)) = compared ">" <$> number left <*> number right
condition _ (Y.Eq (Y.CmpAttr left) (Y.CmpAttr right)) = compared "==" <$> attr' left <*> attr' right
  where
    attr' :: Attribute -> Emitting (Maybe String)
    attr' (AtMeta meta) = known (Named meta)
    attr' (AtAny _) = pure Nothing
    attr' attr = Just <$> attributed attr
condition _ (Y.Eq (Y.CmpExpr left) (Y.CmpExpr right)) = compared "==" <$> built False left <*> built False right
condition _ (Y.Eq _ _) = pure "False"
condition _ (Y.Gt _ _) = pure "False"
condition test (Y.NF expr) = asked ("Ru.normalHeld " ++ test) expr
condition _ (Y.Absolute expr) = asked "Ru.xiFree" expr
condition _ (Y.IsFormation (ExMeta meta)) = maybe "False" ("Ru.isFormation " ++) <$> known (Named meta)
condition _ (Y.IsFormation (ExFormation _)) = pure "True"
condition _ (Y.IsFormation _) = pure "False"
condition _ (Y.Matches _ _) = refuse "its condition 'matches' needs a run of dataization"
condition _ (Y.PartOf _ _) = refuse "its condition 'part-of' is not compiled yet"

present :: Bool -> [Attribute] -> [Binding] -> Emitting String
present every attrs bds = do
  attrs' <- mapM attr' attrs
  bds' <- mapM bindingsOf bds
  pure $
    if all isJust attrs' && all isJust bds'
      then
        (if every then id else ("not " ++) . parens)
          ( printf
              "%s (`Ru.presentIn` concat %s) %s"
              (if every then "all" else "any")
              (listed (map (fromMaybe "") bds'))
              (listed (map (fromMaybe "") attrs'))
          )
      else "False"
  where
    attr' :: Attribute -> Emitting (Maybe String)
    attr' (AtMeta meta) = known (Named meta)
    attr' (AtAny _) = pure Nothing
    attr' attr = Just <$> attributed attr
    bindingsOf :: Binding -> Emitting (Maybe String)
    bindingsOf (BiMeta meta) = known (Named meta)
    bindingsOf (BiAny _) = pure Nothing
    bindingsOf bd = fmap listed . sequence <$> mapM (builtBinding False) [bd]

asked :: String -> Expression -> Emitting String
asked question (ExMeta meta) = maybe "False" ((question ++ " ") ++) <$> known (Named meta)
asked question (ExAny slot) = maybe "False" ((question ++ " ") ++) <$> known (Anon slot)
asked _ _ = refuse "its condition asks about a term that is no meta"

compared :: String -> Maybe String -> Maybe String -> String
compared operator (Just left) (Just right) = printf "%s %s %s" (parens left) operator (parens right)
compared _ _ _ = "False"

number :: Y.Number -> Emitting (Maybe String)
number (Y.Length (BiMeta meta)) = fmap ("length " ++) <$> known (Named meta)
number (Y.Literal num) = pure (Just (show num))
number _ = pure Nothing

built :: Bool -> Expression -> Emitting (Maybe String)
built _ (ExMeta meta) = known (Named meta)
built _ ExXi = pure (Just "ExXi")
built _ ExRoot = pure (Just "ExRoot")
built _ ExTermination = pure (Just "ExTermination")
built checked (ExFormation bds) = do
  parts <- mapM part bds
  whole <- kept bds
  pure (maybe formation const whole <$> sequence parts)
  where
    kept :: [Binding] -> Emitting (Maybe String)
    kept [BiMeta _, BiTau _ _] | checked = retained (ExFormation bds)
    kept _ = pure Nothing
    part :: Binding -> Emitting (Maybe (Either String String))
    part (BiMeta meta) = fmap Left <$> known (Named meta)
    part bd = fmap Right <$> builtBinding checked bd
    formation :: [Either String String] -> String
    formation [Left var] = constructor ++ " " ++ var
    formation parts = constructor ++ " " ++ parens (joined parts)
    joined :: [Either String String] -> String
    joined parts
      | all isRight parts = listed [bd | Right bd <- parts]
      | otherwise = "concat " ++ listed (map (either id (\bd -> "[" ++ bd ++ "]")) parts)
    isRight :: Either String String -> Bool
    isRight (Right _) = True
    isRight (Left _) = False
    constructor :: String
    constructor = if checked then "B.formed" else "ExFormation"
built checked (ExDispatch expr attr) = do
  expr' <- built checked expr
  attr' <- builtAttribute attr
  pure (printf "ExDispatch %s %s" <$> fmap parens expr' <*> fmap parens attr')
built checked (ExApplication expr (ArTau attr arg)) = do
  expr' <- built checked expr
  attr' <- builtAttribute attr
  arg' <- built checked arg
  pure
    ( printf "ExApplication %s (ArTau %s %s)"
        <$> fmap parens expr'
        <*> fmap parens attr'
        <*> fmap parens arg'
    )
built _ expr = refuse (printf "it builds the term '%s', which only a rule of YAML can build" (show expr))

builtBinding :: Bool -> Binding -> Emitting (Maybe String)
builtBinding checked (BiTau attr expr) = do
  attr' <- builtAttribute attr
  expr' <- built checked expr
  pure (printf "BiTau %s %s" <$> fmap parens attr' <*> fmap parens expr')
builtBinding _ (BiVoid attr) = fmap (("BiVoid " ++) . parens) <$> builtAttribute attr
builtBinding _ (BiDelta (BtMeta meta)) = fmap ("BiDelta " ++) <$> known (Named meta)
builtBinding _ (BiDelta (BtAny _)) = pure Nothing
builtBinding _ (BiDelta bts) = pure (Just ("BiDelta " ++ parens (show bts)))
builtBinding _ (BiLambda (FnMeta meta)) = fmap ("BiLambda " ++) <$> known (Named meta)
builtBinding _ (BiLambda (FnAny _)) = pure Nothing
builtBinding _ (BiLambda (FnFresh _)) = refuse "it builds a fresh symbol"
builtBinding _ (BiLambda func) = Just . ("BiLambda " ++) . parens <$> function func
builtBinding _ bd = refuse (printf "it builds the binding '%s'" (show bd))

builtBytes :: Bytes -> Emitting (Maybe String)
builtBytes (BtMeta meta) = known (Named meta)
builtBytes (BtAny slot) = known (Anon slot)
builtBytes bts = pure (Just (parens (show bts)))

builtAttribute :: Attribute -> Emitting (Maybe String)
builtAttribute (AtMeta meta) = known (Named meta)
builtAttribute (AtAny _) = pure Nothing
builtAttribute attr = Just <$> attributed attr

attributed :: Attribute -> Emitting String
attributed (AtLabel label) = pure (printf "AtLabel (%s)" (texted label))
attributed AtPhi = pure "AtPhi"
attributed AtRho = pure "AtRho"
attributed AtLambda = pure "AtLambda"
attributed AtDelta = pure "AtDelta"
attributed attr = refuse (printf "it holds the attribute '%s' where a literal one stands" (show attr))

function :: Function -> Emitting String
function (Function name) = pure (printf "Function (%s)" (texted name))
function (FnSymbol idx) = pure (printf "FnSymbol %d" idx)
function func = refuse (printf "it holds the λ function '%s' where a literal one stands" (show func))

texted :: T.Text -> String
texted text = "T.pack " ++ show (T.unpack text)

known :: Meta -> Emitting (Maybe String)
known key = Emitting (\scope@(Scope bound _ _) -> Right (Map.lookup key bound, scope))

held :: Meta -> Emitting String
held key = known key >>= maybe (refuse "it asks a normal form of a meta its pattern does not bind") pure

bind :: Meta -> String -> Emitting ()
bind key var = Emitting (\(Scope bound forms next) -> Right ((), Scope (Map.insert key var bound) forms next))

retained :: Expression -> Emitting (Maybe String)
retained form = Emitting (\scope@(Scope _ forms _) -> Right (Map.lookup form forms, scope))

retain :: Expression -> String -> Emitting ()
retain form text = Emitting (\(Scope bound forms next) -> Right ((), Scope bound (Map.insert form text forms) next))

fresh :: Emitting String
fresh = Emitting (\(Scope bound forms next) -> Right ("x" ++ show next, Scope bound forms (next + 1)))

introduced :: T.Text -> Emitting String
introduced result =
  known (Named result) >>= \case
    Just _ -> refuse (printf "its premise '%s' binds a meta bound already" (T.unpack result))
    Nothing -> do
      let var = variable (Named result)
      bind (Named result) var
      pure var

refuse :: String -> Emitting a
refuse reason = Emitting (const (Left reason))

variable :: Meta -> String
variable (Named meta) = case T.unpack meta of
  first : rest | all isDigit rest -> toLower first : rest
  name ->
    "m_" ++ concatMap (\char -> if isAlphaNum char then [char] else printf "_%d_" (fromEnum char)) name
variable (Anon (Slot kind offset)) = printf "a_%s%d" (T.unpack kind) offset

single :: String -> String
single var = "[" ++ var ++ "]"

listed :: [String] -> String
listed items = "[" ++ intercalate ", " items ++ "]"

listed' :: Int -> [String] -> String
listed' _ [] = "[]"
listed' indent items =
  "[ "
    ++ intercalate ("\n" ++ replicate indent ' ' ++ ", ") items
    ++ "\n"
    ++ replicate indent ' '
    ++ "]"

parens :: String -> String
parens text
  | all (\char -> isAlphaNum char || char == '_' || char == '\'') text = text
  | otherwise = "(" ++ text ++ ")"
