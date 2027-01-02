{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE NamedFieldPuns #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module YamlSpec where

import AST (Attribute (AtLabel), Binding (BiMeta), Bytes, Expression (ExMeta, ExRoot))
import Control.Exception (Exception (displayException), SomeException, bracket)
import Control.Monad
import Data.ByteString qualified as BS
import Data.Either (isLeft, isRight)
import Data.List (intercalate, isInfixOf, nub, sort, (\\))
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Data.Yaml qualified as Yaml
import Files (allPathsIn)
import System.Directory (getTemporaryDirectory, removeFile)
import System.FilePath
import System.IO (hClose, openTempFile)
import Test.Hspec
  ( Spec
  , describe
  , expectationFailure
  , it
  , runIO
  , shouldBe
  , shouldSatisfy
  , shouldThrow
  )
import Yaml
  ( Condition (..)
  , ContextualizeRule (..)
  , DataizeRule (..)
  , MorphRule (..)
  , Number
  , Operation (..)
  , Premise (..)
  , Rule
  , contextualizationRules
  , dataizationRules
  , morphingRules
  , yamlRule
  )

decodeYaml' :: (Yaml.FromJSON a) => String -> Either Yaml.ParseException a
decodeYaml' = Yaml.decodeEither' . encodeUtf8 . T.pack

failsWith :: String -> Either Yaml.ParseException a -> Bool
failsWith fragment decoded = case decoded of
  Left err -> fragment `isInfixOf` Yaml.prettyPrintParseException err
  Right _ -> False

failsAsRedundant :: Either Yaml.ParseException a -> Bool
failsAsRedundant = failsWith "redundant"

loadedFrom :: String -> String -> IO Rule
loadedFrom file content = do
  tmp <- getTemporaryDirectory
  bracket
    (openTempFile tmp file)
    (\(path, handle) -> hClose handle >> removeFile path)
    ( \(path, handle) -> do
        BS.hPut handle (encodeUtf8 (T.pack content))
        hClose handle
        yamlRule path
    )

quoted :: String -> String
quoted word = "'" ++ word ++ "'"

spec :: Spec
spec = do
  ruleKeys
  literalMetas
  invalidContent
  metaBindings
  normalFormConditions
  invalidArguments
  numericConditions

ruleKeys :: Spec
ruleKeys = do
  describe "rejects unknown keys of inference rules" $ do
    it "rejects a misspelled condition key in a morphing rule" $
      failsWith
        "Unknown key"
        ( decodeYaml' "name: ma\nmatch: 𝑛\nuniverse: 𝑈\nconclusion: 𝑛\nwhenn:\n  formation: 𝑛" ::
            Either Yaml.ParseException MorphRule
        )
        `shouldBe` True
    it "fails when a dataization rule carries an unexpected field" $
      failsWith
        "Unknown key"
        ( decodeYaml' "name: box\nmatch: 𝑛\nuniverse: 𝑈\nconclusion: 01-\nextra: true" ::
            Either Yaml.ParseException DataizeRule
        )
        `shouldBe` True
    it "rejects an unexpected key in a contextualization rule" $
      failsWith
        "Unknown key"
        ( decodeYaml' "name: ca\nmatch: 𝑛\nc-match: 𝑛\nc-result: 𝑛\nextra: true" ::
            Either Yaml.ParseException ContextualizeRule
        )
        `shouldBe` True

  describe "validates rewriting rule keys" $ do
    it "accepts rule labels and descriptions" $
      ( decodeYaml' "name: foo\nlabel: foo-label\ndescription: A rule\npattern: '⟦ 𝜏1 ↦ 𝑒1 ⟧'\nresult: '𝑒1'" ::
          Either Yaml.ParseException Rule
      )
        `shouldSatisfy` (not . isLeft)
    it "rejects unknown top-level keys" $
      failsWith
        "Unknown key"
        ( decodeYaml' "name: foo\npattern: '⟦ 𝜏1 ↦ 𝑒1 ⟧'\nresult: '𝑒1'\nunexpected: true" ::
            Either Yaml.ParseException Rule
        )
        `shouldBe` True

    it "rejects unknown keys of a where step" $
      failsWith
        "Unknown key"
        ( decodeYaml'
            "name: foo\npattern: '⟦ 𝜏1 ↦ 𝑒1, 𝐵1 ⟧'\nresult: '⟦ 𝜏1 ↦ 𝑒2, 𝐵1 ⟧'\nwhere:\n  - meta: 𝑒2\n    function: contextualize\n    arg: ['𝑒1', '⟦ 𝐵1 ⟧']" ::
            Either Yaml.ParseException Rule
        )
        `shouldBe` True

  describe "parses yaml rule" $ do
    let resources = "test-resources/yaml-packs"
    packs <- runIO (allPathsIn resources)
    forM_
      packs
      (\pth -> it (makeRelative resources pth) (void (yamlRule pth)))

  it "reads a bare y, n, yes, no, on and off in a rule file as the attributes they spell" $ do
    let written :: (String -> String) -> String
        written spelled =
          "name: bare-words\npattern: ⟦ 𝜏1 ↦ 𝑒1, 𝐵1 ⟧\nresult: ⟦ 𝐵1 ⟧\nwhen:\n  and:\n    - eq: [𝜏1, "
            ++ spelled "n"
            ++ "]\n    - in: ["
            ++ spelled "y"
            ++ ", 𝐵1]\n    - disjoint: [["
            ++ intercalate ", " (map spelled ["yes", "no", "on", "off"])
            ++ "], [𝐵1]]"
    bare <- loadedFrom "bare-words.yaml" (written id)
    show bare
      `shouldBe` either
        Yaml.prettyPrintParseException
        (show :: Rule -> String)
        (decodeYaml' (written quoted))

literalMetas :: Spec
literalMetas = do
  it "reads a bare ASCII meta in a rule file as the meta it spells" $ do
    let written :: (String -> String) -> String
        written spelled =
          "name: bare-metas\npattern: ⟦ φ ↦ !e1, !t1 ↦ !e2, !B1 ⟧.!t2\nresult: "
            ++ spelled "!e1"
            ++ "\nwhen:\n  and:\n    - nf: "
            ++ spelled "!e2"
            ++ "\n    - not:\n        eq:\n          - "
            ++ spelled "!t1"
            ++ "\n          - "
            ++ spelled "!t2"
            ++ "\n    - not:\n        in:\n          - "
            ++ spelled "!t2"
            ++ "\n          - "
            ++ spelled "!B1"
    bare <- loadedFrom "bare-metas.yaml" (written id)
    show bare
      `shouldBe` either
        Yaml.prettyPrintParseException
        (show :: Rule -> String)
        (decodeYaml' (written quoted))

  describe "fails on yaml typos" $ do
    let resources = "test-resources/yaml-typos"
    packs <- runIO (allPathsIn resources)
    forM_
      packs
      ( \pth ->
          it (makeRelative resources pth) $
            shouldThrow
              (yamlRule pth)
              ( \e ->
                  let msg = displayException (e :: SomeException)
                   in "Unknown" `isInfixOf` msg || "Exactly one" `isInfixOf` msg || "repeated" `isInfixOf` msg
              )
      )

invalidContent :: Spec
invalidContent = do
  describe "rejects malformed rule content" $ do
    let primYaml = "name: prim\nlabel: prim\nmatch: ⟦𝐵⟧\nuniverse: 𝑒\nconclusion: ⟦𝐵⟧"
        endYaml = "name: end\nlabel: end\nmatch: ⊥\nuniverse: 𝑒\nconclusion: '--'"
        cxiYaml = "name: cxi\nlabel: cxi\nmatch: ξ\nc-match: 𝑘\nc-result: 𝑘"
    forM_
      [
        ( "a label that equals the name in a morphing rule"
        , primYaml
        , failsAsRedundant (decodeYaml' primYaml :: Either Yaml.ParseException MorphRule)
        )
      ,
        ( "a label that equals the name in a dataization rule"
        , endYaml
        , failsAsRedundant (decodeYaml' endYaml :: Either Yaml.ParseException DataizeRule)
        )
      ,
        ( "a label that equals the name in a contextualization rule"
        , cxiYaml
        , failsAsRedundant (decodeYaml' cxiYaml :: Either Yaml.ParseException ContextualizeRule)
        )
      ,
        ( "a number spelt as a text, since no meta stands for one"
        , "'bogus'"
        , isLeft (decodeYaml' "'bogus'" :: Either Yaml.ParseException Number)
        )
      ,
        ( "a number spelt as the index meta, which is not supported"
        , "'𝑖'"
        , isLeft (decodeYaml' "'𝑖'" :: Either Yaml.ParseException Number)
        )
      ,
        ( "a malformed embedded 𝜑-syntax: an attribute that does not parse"
        , "'123'"
        , isLeft (decodeYaml' "'123'" :: Either Yaml.ParseException Attribute)
        )
      ,
        ( "a malformed embedded 𝜑-syntax: bytes that do not parse"
        , "'0a-'"
        , isLeft (decodeYaml' "'0a-'" :: Either Yaml.ParseException Bytes)
        )
      ,
        ( "a malformed embedded 𝜑-syntax: an expression that does not parse"
        , "'L>'"
        , isLeft (decodeYaml' "'L>'" :: Either Yaml.ParseException Expression)
        )
      ,
        ( "a malformed embedded 𝜑-syntax: a binding that does not parse"
        , "'L>'"
        , isLeft (decodeYaml' "'L>'" :: Either Yaml.ParseException Binding)
        )
      ]
      ( \(desc, yaml, valid) ->
          it ("rejects " ++ desc) (unless valid (expectationFailure ("expected rejection for: " ++ yaml)))
      )

  it "rejects a condition literal that does not fit into Int" $
    ( decodeYaml'
        "name: big\npattern: '⟦ 𝐵1 ⟧'\nresult: '⟦ 𝐵1 ⟧'\nwhen:\n  eq: [{length: '𝐵1'}, 18446744073709551617]" ::
        Either Yaml.ParseException Rule
    )
      `shouldSatisfy` failsWith "does not fit into Int"

  it "rejects a 'where' step that binds a meta the pattern already binds" $
    ( decodeYaml'
        "name: again\npattern: '⟦ x ↦ 𝑒1 ⟧'\nresult: '⟦ x ↦ 𝑒1 ⟧'\nwhere:\n  - meta: '𝑒1'\n    function: concat\n    args: ['\"a\"']" ::
        Either Yaml.ParseException Rule
    )
      `shouldSatisfy` failsWith "binds the meta 'e1' again"

  it "rejects a 'where' step whose meta is not a meta" $
    ( decodeYaml'
        "name: nometa\npattern: '⟦ x ↦ 𝑒1 ⟧'\nresult: '⟦ x ↦ 𝑒1 ⟧'\nwhere:\n  - meta: 'z'\n    function: concat\n    args: ['\"a\"']" ::
        Either Yaml.ParseException Rule
    )
      `shouldSatisfy` failsWith "whose 'meta' is not a meta"

metaBindings :: Spec
metaBindings = do
  describe "rejects a meta that nothing binds" $
    forM_
      [
        ( "in 'when'"
        , "name: w\npattern: '⟦ x ↦ 𝑒1 ⟧'\nresult: '⟦ y ↦ 𝑒1 ⟧'\nwhen:\n  not:\n    eq: ['𝑒9', '𝑒1']"
        , "'e9'"
        )
      ,
        ( "in 'when', which runs before the 'where' step that binds it"
        , "name: l\npattern: '⟦ x ↦ 𝑒1 ⟧'\nresult: '⟦ y ↦ 𝑒1 ⟧'\nwhen:\n  not:\n    eq: ['𝑒2', '𝑒1']\nwhere:\n  - meta: '𝑒2'\n    function: concat\n    args: ['𝑒1']"
        , "'e2'"
        )
      , ("in 'result'", "name: r\npattern: '⟦ x ↦ 𝑒1, 𝐵1 ⟧'\nresult: '⟦ y ↦ 𝑒9, 𝐵1 ⟧'", "'e9'")
      ,
        ( "in a 'where' argument"
        , "name: a\npattern: '⟦ x ↦ 𝑒1 ⟧'\nresult: '⟦ x ↦ 𝑒2 ⟧'\nwhere:\n  - meta: '𝑒2'\n    function: concat\n    args: ['𝑒7']"
        , "'e7'"
        )
      ]
      ( \(desc, yaml, meta) ->
          it
            desc
            ( (decodeYaml' yaml :: Either Yaml.ParseException Rule)
                `shouldSatisfy` failsWith ("reads the meta " ++ meta)
            )
      )

  it "accepts a meta in 'having' that a 'where' step binds" $
    ( decodeYaml'
        "name: l\npattern: '⟦ x ↦ 𝑒1 ⟧'\nresult: '⟦ y ↦ 𝑒1 ⟧'\nhaving:\n  not:\n    eq: ['𝑒2', '𝑒1']\nwhere:\n  - meta: '𝑒2'\n    function: concat\n    args: ['𝑒1']" ::
        Either Yaml.ParseException Rule
    )
      `shouldSatisfy` isRight

  it "accepts a meta that an earlier 'where' step binds" $
    ( decodeYaml'
        "name: ok\npattern: '⟦ x ↦ 𝑒1 ⟧'\nresult: '⟦ x ↦ 𝑒3 ⟧'\nwhere:\n  - meta: '𝑒2'\n    function: concat\n    args: ['𝑒1']\n  - meta: '𝑒3'\n    function: concat\n    args: ['𝑒2']" ::
        Either Yaml.ParseException Rule
    )
      `shouldSatisfy` isRight

  it "rejects an 'e-match' in a rewriting rule" $
    ( decodeYaml' "name: kvz\npattern: '⟦ 𝜏1 ↦ 𝑒1 ⟧'\ne-match: '𝑒2'\nresult: '𝑒2'" ::
        Either Yaml.ParseException Rule
    )
      `shouldSatisfy` failsWith "The rule 'kvz' carries an 'e-match'"
  describe "rejects an anonymous meta outside a pattern" $ do
    let rewriting :: String -> String
        rewriting field = "name: foo\npattern: '⟦ 𝜏1 ↦ 𝑒1 ⟧'\n" ++ field
        inferring :: String -> String
        inferring field = "name: foo\nmatch: '⟦ 𝜏1 ↦ 𝑒1 ⟧'\n" ++ field
    forM_
      (rewritingSlots rewriting ++ inferenceSlots inferring)
      (\(desc, rejected) -> it ("rejects an anonymous meta " ++ desc) (rejected `shouldBe` True))

  describe "keeps effective labels unique across rule sets" $
    it "across morphing, dataization and contextualization rules" $ do
      let labels :: [String]
          labels =
            map (\MorphRule{name, label} -> fromMaybe name label) morphingRules
              ++ map (\DataizeRule{name, label} -> fromMaybe name label) dataizationRules
              ++ map (\ContextualizeRule{name, label} -> fromMaybe name label) contextualizationRules
      (labels \\ nub labels) `shouldBe` []

  describe "keeps one rule per file in every rule directory" $ do
    let named :: FilePath -> IO [String]
        named dir = map takeBaseName . sort . filter ((== ".yaml") . takeExtension) <$> allPathsIn dir
    morphed <- runIO (named "resources/morphing")
    dataized <- runIO (named "resources/dataization")
    contextualized <- runIO (named "resources/contextualization")
    it "names one morphing file after every morphing rule" $
      morphed `shouldBe` map (\MorphRule{name} -> name) morphingRules
    it "names one dataization file after every dataization rule" $
      dataized `shouldBe` map (\DataizeRule{name} -> name) dataizationRules
    it "names one contextualization file after every contextualization rule" $
      contextualized `shouldBe` map (\ContextualizeRule{name} -> name) contextualizationRules
  where
    rewritingSlots rewriting =
      [
        ( "in 'result' of a rewriting rule"
        , failsWith
            "anonymous meta '!e' cannot be referenced in 'result' of rule 'foo'"
            (decodeYaml' (rewriting "result: '𝑒'") :: Either Yaml.ParseException Rule)
        )
      ,
        ( "in 'when' of a rewriting rule"
        , failsWith
            "anonymous meta '!t' cannot be referenced in 'when' of rule 'foo'"
            ( decodeYaml' (rewriting "result: '⟦ ⟧'\nwhen:\n  in: ['𝜏', '!B1']") ::
                Either Yaml.ParseException Rule
            )
        )
      ,
        ( "in 'where' of a rewriting rule"
        , failsWith
            "anonymous meta '!e' cannot be referenced in 'where' of rule 'foo'"
            ( decodeYaml'
                (rewriting "result: '⟦ ⟧'\nwhere:\n  - meta: '!t1'\n    function: concat\n    args: ['𝑒']") ::
                Either Yaml.ParseException Rule
            )
        )
      ,
        ( "in 'having' of a rewriting rule"
        , failsWith
            "anonymous meta '!e' cannot be referenced in 'having' of rule 'foo'"
            ( decodeYaml' (rewriting "result: '⟦ ⟧'\nhaving:\n  formation: '𝑒'") ::
                Either Yaml.ParseException Rule
            )
        )
      ,
        ( "inside an 'nf' condition of a rewriting rule"
        , failsWith
            "anonymous meta '!e' cannot be referenced in 'when' of rule 'foo'"
            (decodeYaml' (rewriting "result: '⟦ ⟧'\nwhen:\n  nf: '𝑒'") :: Either Yaml.ParseException Rule)
        )
      ]
    inferenceSlots inferring =
      [
        ( "in 'conclusion' of a morphing rule"
        , failsWith
            "anonymous meta '!n' cannot be referenced in 'conclusion' of rule 'foo'"
            (decodeYaml' (inferring "universe: 𝑒2\nconclusion: '𝑛'") :: Either Yaml.ParseException MorphRule)
        )
      ,
        ( "in a premise of a morphing rule"
        , failsWith
            "anonymous meta '!e' cannot be referenced in 'premises' of rule 'foo'"
            ( decodeYaml'
                (inferring "universe: 𝑒2\nconclusion: 𝑛1\npremises:\n  - n-result: 𝑛1\n    normalize: '𝑒'") ::
                Either Yaml.ParseException MorphRule
            )
        )
      ,
        ( "in 'when' of a morphing rule"
        , failsWith
            "anonymous meta '!e' cannot be referenced in 'when' of rule 'foo'"
            ( decodeYaml' (inferring "universe: 𝑒2\nconclusion: 𝑛1\nwhen:\n  formation: '𝑒'") ::
                Either Yaml.ParseException MorphRule
            )
        )
      ,
        ( "in 'conclusion' of a dataization rule"
        , failsWith
            "anonymous meta '!d' cannot be referenced in 'conclusion' of rule 'foo'"
            (decodeYaml' (inferring "universe: 𝑒2\nconclusion: '𝛿'") :: Either Yaml.ParseException DataizeRule)
        )
      ,
        ( "in 'when' of a dataization rule"
        , failsWith
            "anonymous meta '!e' cannot be referenced in 'when' of rule 'foo'"
            ( decodeYaml' (inferring "universe: 𝑒2\nconclusion: 𝛿1\nwhen:\n  formation: '𝑒'") ::
                Either Yaml.ParseException DataizeRule
            )
        )
      ,
        ( "in a premise of a dataization rule"
        , failsWith
            "anonymous meta '!e' cannot be referenced in 'premises' of rule 'foo'"
            ( decodeYaml'
                (inferring "universe: 𝑒2\nconclusion: 𝛿1\npremises:\n  - d-result: 𝛿1\n    dataize: ['𝑒', 𝑒2]") ::
                Either Yaml.ParseException DataizeRule
            )
        )
      ,
        ( "in a premise of a contextualization rule"
        , failsWith
            "anonymous meta '!e' cannot be referenced in 'premises' of rule 'foo'"
            ( decodeYaml' (inferring "c-match: 𝑘1\nc-result: 𝑛1\npremises:\n  - n-result: 𝑛1\n    normalize: '𝑒'") ::
                Either Yaml.ParseException ContextualizeRule
            )
        )
      ,
        ( "in 'c-result' of a contextualization rule"
        , failsWith
            "anonymous meta '!k' cannot be referenced in 'c-result' of rule 'foo'"
            (decodeYaml' (inferring "c-match: 𝑘1\nc-result: '𝑘'") :: Either Yaml.ParseException ContextualizeRule)
        )
      ]

normalFormConditions :: Spec
normalFormConditions = do
  describe "reserves 𝑛-family metas for normal forms" $
    it "no contextualize premise in a morphing or dataization rule binds an 𝑛-reserved meta" $ do
      let expressionValued :: Operation -> Bool
          expressionValued OpContextualize{} = True
          expressionValued _ = False
          verbOf :: Operation -> String
          verbOf OpContextualize{} = "contextualize"
          verbOf _ = "?"
          premisesOf :: [(String, [Premise])]
          premisesOf =
            map (\MorphRule{name, premises} -> (name, premises)) morphingRules
              ++ map (\DataizeRule{name, premises} -> (name, premises)) dataizationRules
          offenders :: [String]
          offenders =
            [ ruleName ++ ": " ++ verbOf operation ++ " result '" ++ T.unpack result ++ "'"
            | (ruleName, premises) <- premisesOf
            , Premise{result, operation} <- premises
            , expressionValued operation
            , T.isPrefixOf (T.pack "n") result
            ]
      offenders `shouldBe` []

  describe "parses a 'formation' condition" $
    it "decodes 'formation: <expr>' into IsFormation" $
      case (decodeYaml' "formation: 'Q'" :: Either Yaml.ParseException Condition) of
        Right cond -> cond `shouldBe` IsFormation ExRoot
        Left err -> expectationFailure (Yaml.prettyPrintParseException err)

  describe "disjoint in YAML" $
    forM_
      [ ("accepts a single binding", "disjoint: [[zzz], '!B1']")
      , ("accepts a single attribute", "disjoint: [zzz, ['!B1']]")
      , ("accepts both arguments as single items", "disjoint: [zzz, '!B1']")
      , ("keeps both arguments as lists", "disjoint: [[zzz], ['!B1']]")
      ]
      ( \(description, source) -> it description $
          case decodeYaml' source of
            Right cond | cond == Disjoint [AtLabel (T.pack "zzz")] [BiMeta (T.pack "B1")] -> pure ()
            actual ->
              expectationFailure
                ("The YAML did not decode to the expected disjoint condition, got " ++ show actual)
      )

  describe "rejects a condition object naming no known key" $
    it "fails with 'Unknown condition type'" $
      case (decodeYaml' "{}" :: Either Yaml.ParseException Condition) of
        Left err -> "Unknown condition type" `isInfixOf` Yaml.prettyPrintParseException err `shouldBe` True
        Right _ -> expectationFailure "expected decoding to fail"

  describe "rejects a condition whose arguments count is wrong" $
    forM_
      [ ("'eq' with a single argument", "eq: [1]", "'eq' expects exactly two arguments")
      , ("'gt' with a single argument", "gt: [1]", "'gt' expects exactly two arguments")
      , ("'in' with a single argument", "in: ['!t']", "'in' expects exactly two arguments")
      , ("'matches' with a single argument", "matches: ['hi']", "'matches' expects exactly two arguments")
      , ("'part-of' with a single argument", "part-of: ['!e']", "'part-of' expects exactly two arguments")
      , ("'disjoint' with a single argument", "disjoint: [[]]", "'disjoint' expects exactly two arguments")
      ]
      ( \(desc, yaml, message) ->
          it
            desc
            ((decodeYaml' yaml :: Either Yaml.ParseException Condition) `shouldSatisfy` failsWith message)
      )

invalidArguments :: Spec
invalidArguments = do
  describe "tells why an argument of a condition does not parse" $
    forM_
      [ ("bytes missing a dash in 'eq'", "eq: ['𝑒1', '⟦ Δ ⤍ 01 ⟧']", "expecting '-'")
      , ("bytes missing a dash in 'gt'", "gt: ['⟦ Δ ⤍ 7F ⟧', 3]", "expecting '-'")
      ,
        ( "a list in 'gt'"
        , "gt: [[1], 2]"
        , "is a number, an attribute, an expression, or an object of 'length'"
        )
      ,
        ( "a boolean in 'eq'"
        , "eq: [true, 'x']"
        , "is a number, an attribute, an expression, or an object of 'length'"
        )
      , ("a 'domain' in 'eq'", "eq: [{domain: '𝐵1'}, 1]", "expected one of: [\"length\"]")
      ]
      ( \(desc, yaml, message) ->
          it
            desc
            ((decodeYaml' yaml :: Either Yaml.ParseException Condition) `shouldSatisfy` failsWith message)
      )

  describe "tells why an argument of a 'where' function does not parse" $
    forM_
      [ ("bytes missing a dash", "args: ['⟦ Δ ⤍ 0C ⟧']", "expecting '-'")
      , ("a number", "args: [42]", "is a string holding an attribute, a binding, bytes or an expression")
      ]
      ( \(desc, args, message) ->
          it
            desc
            ( ( decodeYaml'
                  ( "name: w\npattern: '⟦ x ↦ 𝑒1 ⟧'\nresult: '⟦ x ↦ 𝑒2 ⟧'\nwhere:\n  - meta: '𝑒2'\n    function: concat\n    "
                      ++ args
                  ) ::
                  Either Yaml.ParseException Rule
              )
                `shouldSatisfy` failsWith message
            )
      )

  describe "rejects a malformed premise" $
    forM_
      [ ("fails when neither 'n-result' nor 'd-result' is present", "morph: [𝑛, 𝑒]")
      , ("fails when 'n-result' is not an expression meta", "n-result: Q\nmorph: [𝑛, 𝑒]")
      , ("fails when 'd-result' is not a bytes meta", "d-result: '--'\ndataize: [𝑛, 𝑒]")
      , ("fails when 'morph' does not take exactly two arguments", "n-result: 𝑛1\nmorph: [𝑛2]")
      , ("fails when 'evaluate' does not take exactly two arguments", "n-result: 𝑛1\nevaluate: [𝑛2]")
      ,
        ( "fails when 'contextualize' does not take exactly two arguments"
        , "n-result: 𝑛1\ncontextualize: [𝑛2]"
        )
      , ("fails when 'dataize' does not take exactly two arguments", "d-result: 𝛿1\ndataize: [𝑛1]")
      ]
      ( \(desc, yaml) -> it desc ((decodeYaml' yaml :: Either Yaml.ParseException Premise) `shouldSatisfy` isLeft)
      )

  describe "reads the universe a premise names" $
    forM_
      [
        ( "beside the term of 'morph'"
        , "n-result: 𝑛1\nmorph: [𝑛2, 𝑒1]"
        , Premise{result = T.pack "n1", operation = OpMorph (ExMeta (T.pack "n2")) (ExMeta (T.pack "e1"))}
        )
      ,
        ( "beside the term of 'dataize'"
        , "d-result: 𝛿1\ndataize: [𝑛1, 𝑒1]"
        , Premise{result = T.pack "d1", operation = OpDataize (ExMeta (T.pack "n1")) (ExMeta (T.pack "e1"))}
        )
      ]
      ( \(desc, yaml, premise) -> it desc (either (const Nothing) Just (decodeYaml' yaml) `shouldBe` Just premise)
      )

  describe "rejects a numerable expression that is neither an object, a number nor an index meta" $
    it "fails on a bare boolean" $
      (decodeYaml' "true" :: Either Yaml.ParseException Number) `shouldSatisfy` isLeft

numericConditions :: Spec
numericConditions = do
  describe "parses a literal number" $
    it "accepts a whole number" $
      (decodeYaml' "5" :: Either Yaml.ParseException Number) `shouldSatisfy` (not . isLeft)

  describe "rejects a fractional literal number" $
    it "fails on a fraction instead of silently rounding it" $
      (decodeYaml' "2.5" :: Either Yaml.ParseException Number) `shouldSatisfy` isLeft

  describe "refuses a condition that compares different kinds" $ do
    forM_
      [
        ( "an expression with a number in 'eq'"
        , "eq: [𝑒1, 5]"
        , "The 'eq' condition compares an expression with a number, while it can compare only two numbers, two attributes or two expressions"
        )
      ,
        ( "an expression with an integral number in 'eq'"
        , "eq: [𝑒1, 5.0]"
        , "The 'eq' condition compares an expression with a number"
        )
      ,
        ( "an expression with a number in 'gt'"
        , "gt: [𝑒1, 3]"
        , "The 'gt' condition compares an expression with a number, while it can compare only two numbers"
        )
      ,
        ( "an expression with an attribute in 'eq'"
        , "eq: [𝑒1, 𝜏1]"
        , "The 'eq' condition compares an expression with an attribute"
        )
      ,
        ( "an attribute with an attribute in 'gt'"
        , "gt: ['!t1', '!t2']"
        , "The 'gt' condition compares an attribute with an attribute, while it can compare only two numbers"
        )
      ,
        ( "a nested 'not' that compares an expression with a number"
        , "not: {eq: ['!e1', 5]}"
        , "compares an expression with a number"
        )
      ]
      ( \(desc, yaml, message) ->
          it
            ("rejects " ++ desc)
            ((decodeYaml' yaml :: Either Yaml.ParseException Condition) `shouldSatisfy` failsWith message)
      )
    it "rejects a rule whose 'having' compares an expression with a number" $
      ( decodeYaml' "name: hv\npattern: '⟦ x ↦ 𝑒1 ⟧'\nresult: '⟦ ⟧'\nhaving:\n  eq: ['!e1', 5]" ::
          Either Yaml.ParseException Rule
      )
        `shouldSatisfy` failsWith "compares an expression with a number"
    it "rejects a morphing rule whose 'when' compares an expression with a number" $
      ( decodeYaml'
          "name: mv\nmatch: '⟦ 𝜏1 ↦ 𝑒1 ⟧'\nuniverse: '⟦ ⟧'\nconclusion: '⟦ ⟧'\nwhen:\n  eq: ['𝑒1', 5]" ::
          Either Yaml.ParseException MorphRule
      )
        `shouldSatisfy` failsWith "compares an expression with a number"
    it "accepts a quoted number as an expression" $
      (decodeYaml' "eq: ['𝑒1', '5']" :: Either Yaml.ParseException Condition) `shouldSatisfy` isRight

  describe "rejects an empty 'and' condition" $
    it "fails on 'and: []'" $
      (decodeYaml' "and: []" :: Either Yaml.ParseException Condition) `shouldSatisfy` isLeft

  describe "rejects an empty 'or' condition" $
    it "fails on 'or: []'" $
      (decodeYaml' "or: []" :: Either Yaml.ParseException Condition) `shouldSatisfy` isLeft
