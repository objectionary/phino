{-# LANGUAGE OverloadedStrings #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module FunctionsSpec where

import AST
import Bytes (numToBts, strToBts)
import Control.Exception (SomeException)
import Control.Monad (forM_)
import Data.List (isInfixOf)
import Data.Map.Strict qualified as Map
import Deps (Term (TeAttribute, TeBindings, TeBytes, TeExpression))
import Functions qualified
import Logger (logDebug)
import Matcher (Meta (Named), MetaValue (MvBindings), Subst (Subst), substEmpty)
import Misc (uniqueBindings')
import Printer (printExpression)
import Tau (seedTaus)
import Test.Hspec (Expectation, Spec, describe, it, shouldBe, shouldNotBe, shouldThrow)
import Text.Printf (printf)
import Yaml (ExtraArgument (ArgAttribute, ArgBinding, ArgBytes, ArgExpression))

throwsWith :: IO a -> String -> IO ()
throwsWith action needle =
  action `shouldThrow` (\exc -> needle `isInfixOf` show (exc :: SomeException))

expectExpression :: Term -> Expression -> Expectation
expectExpression (TeExpression got) want = got `shouldBe` want
expectExpression _ _ = fail "expected a TeExpression term"

expectBytes :: Term -> Bytes -> Expectation
expectBytes (TeBytes got) want = got `shouldBe` want
expectBytes _ _ = fail "expected a TeBytes term"

expectAttribute :: Term -> Attribute -> Expectation
expectAttribute (TeAttribute got) want = got `shouldBe` want
expectAttribute _ _ = fail "expected a TeAttribute term"

spec :: Spec
spec = describe "Functions" $ do
  bindingOperations
  functionCalls
  where
    buildTerm name args subst = do
      fresh <- seedTaus ExRoot
      Functions.buildTerm fresh name args subst
    successCases :: [(String, String, [ExtraArgument], Term -> Expectation)]
    successCases =
      concatenationCases ++ substitutionCases ++ conversionCases ++ additionCases

    failureCases :: [(String, String, [ExtraArgument], String)]
    failureCases =
      argumentErrors ++ substitutionErrors ++ attributeErrors ++ conversionErrors ++ numericErrors
    bindingOperations = do
      describe "join" $ do
        it "contains only unique bindings after 'join'" $ do
          let first =
                ( Named "B1"
                , MvBindings [BiVoid AtRho, BiDelta BtEmpty, BiTau (AtLabel "x") ExRoot, BiVoid (AtLabel "a0")]
                )
              second =
                ( Named "B2"
                , MvBindings
                    [BiTau AtRho ExXi, BiLambda (Function "Func"), BiDelta (BtOne "00"), BiVoid (AtLabel "a1")]
                )
              third =
                ( Named "B3"
                , MvBindings
                    [ BiLambda (Function "Some")
                    , BiTau (AtLabel "y") ExXi
                    , BiTau (AtLabel "x") ExXi
                    , BiVoid (AtLabel "a0")
                    ]
                )
              subst = Subst (Map.fromList [first, second, third])
          TeBindings bds <-
            buildTerm
              "join"
              [ArgBinding (BiMeta "B1"), ArgBinding (BiMeta "B2"), ArgBinding (BiMeta "B3")]
              subst
          bds' <- uniqueBindings' bds
          logDebug (printf "Joined bindings:\n%s" (printExpression (ExFormation bds')))
          length bds' `shouldBe` 9

        it "renames a duplicate tau binding (not rho/delta/lambda) instead of dropping it" $ do
          let first = (Named "B1", MvBindings [BiTau (AtLabel "x") ExRoot])
              second = (Named "B2", MvBindings [BiTau (AtLabel "x") ExXi])
              subst = Subst (Map.fromList [first, second])
          TeBindings bds <- buildTerm "join" [ArgBinding (BiMeta "B1"), ArgBinding (BiMeta "B2")] subst
          length bds `shouldBe` 2

        it "renames a reference through rho from a nested formation" $ do
          let first = (Named "B1", MvBindings [BiTau (AtLabel "a") ExRoot])
              second =
                ( Named "B2"
                , MvBindings
                    [ BiTau (AtLabel "a") ExXi
                    , BiTau
                        (AtLabel "c")
                        (ExFormation [BiTau (AtLabel "d") (ExDispatch (ExDispatch ExXi AtRho) (AtLabel "a"))])
                    ]
                )
              subst = Subst (Map.fromList [first, second])
          TeBindings [_, BiTau renamed _, BiTau _ (ExFormation [BiTau _ (ExDispatch _ ref)])] <-
            buildTerm "join" [ArgBinding (BiMeta "B1"), ArgBinding (BiMeta "B2")] subst
          renamed `shouldNotBe` AtLabel "a"
          ref `shouldBe` renamed

        it "keeps a reference to an attribute of the nested formation itself" $ do
          let first = (Named "B1", MvBindings [BiTau (AtLabel "a") ExRoot])
              inner = ExFormation [BiVoid (AtLabel "a"), BiTau (AtLabel "d") (ExDispatch ExXi (AtLabel "a"))]
              second = (Named "B2", MvBindings [BiTau (AtLabel "a") ExXi, BiTau (AtLabel "c") inner])
              subst = Subst (Map.fromList [first, second])
          TeBindings [_, _, BiTau _ result] <-
            buildTerm "join" [ArgBinding (BiMeta "B1"), ArgBinding (BiMeta "B2")] subst
          result `shouldBe` inner

        it "joins no bindings when given no arguments" $ do
          TeBindings bds <- buildTerm "join" [] substEmpty
          bds `shouldBe` []

      describe "contextualize" $
        it "replaces xi with the given context" $ do
          term <-
            buildTerm
              "contextualize"
              [ArgExpression ExXi, ArgExpression (ExFormation [BiVoid AtRho])]
              substEmpty
          expectExpression term (ExFormation [BiVoid AtRho])
    functionCalls = do
      describe "random-tau" $
        it "returns a fresh label attribute" $ do
          term <- buildTerm "random-tau" [] substEmpty
          case term of
            TeAttribute (AtLabel _) -> pure ()
            _ -> fail "expected a label attribute"

      describe "dataize" $ do
        it "extracts bytes from a bytes argument" $ do
          term <- buildTerm "dataize" [ArgBytes (BtOne "00")] substEmpty
          expectBytes term (BtOne "00")
        it "extracts bytes from a data-object expression" $ do
          term <- buildTerm "dataize" [ArgExpression (DataNumber (numToBts 5))] substEmpty
          expectBytes term (numToBts 5)
        it "extracts bytes from a bare formation of data" $ do
          term <- buildTerm "dataize" [ArgExpression (ExFormation [BiDelta (numToBts 1)])] substEmpty
          expectBytes term (numToBts 1)
        it "extracts bytes from an application of Φ.bytes" $ do
          term <-
            buildTerm
              "dataize"
              [ ArgExpression
                  ( ExApplication
                      (ExDispatch ExRoot (AtLabel "bytes"))
                      (ArTau AtPhi (ExFormation [BiDelta (numToBts 1)]))
                  )
              ]
              substEmpty
          expectBytes term (numToBts 1)

      describe "size" $
        it "counts the bindings bound to a meta" $ do
          let subst = Subst (Map.singleton (Named "B") (MvBindings [BiVoid AtRho, BiVoid (AtLabel "x")]))
          term <- buildTerm "size" [ArgBinding (BiMeta "B")] subst
          expectExpression term (DataNumber (numToBts 2))

      describe "successful calls" $
        forM_
          successCases
          (\(desc, name, args, check) -> it desc (buildTerm name args substEmpty >>= check))

      describe "calls that fail with a descriptive error" $
        forM_
          failureCases
          (\(desc, name, args, message) -> it desc (buildTerm name args substEmpty `throwsWith` message))
    concatenationCases =
      [
        ( "concat concatenates several string arguments"
        , "concat"
        , [ArgExpression (DataString (strToBts "foo")), ArgExpression (DataString (strToBts "bar"))]
        , \term -> expectExpression term (DataString (strToBts "foobar"))
        )
      ,
        ( "concat joins the bytes of a number that is not UTF-8"
        , "concat"
        , [ArgExpression (DataString (strToBts "a")), ArgExpression (DataNumber (numToBts 0.5))]
        , \term ->
            expectExpression term (DataString (BtMany ["61", "3F", "E0", "00", "00", "00", "00", "00", "00"]))
        )
      ]
    substitutionCases =
      [
        ( "sed replaces every occurrence with the 'g' flag"
        , "sed"
        , [ArgExpression (DataString (strToBts "hello")), ArgExpression (DataString (strToBts "s/l/L/g"))]
        , \term -> expectExpression term (DataString (strToBts "heLLo"))
        )
      ,
        ( "sed keeps every character above U+00FF"
        , "sed"
        , [ArgExpression (DataString (strToBts "a ф 𝜑")), ArgExpression (DataString (strToBts "s/a/b/g"))]
        , \term -> expectExpression term (DataString (strToBts "b ф 𝜑"))
        )
      ,
        ( "sed replaces only the first occurrence without the 'g' flag"
        , "sed"
        , [ArgExpression (DataString (strToBts "hello")), ArgExpression (DataString (strToBts "s/l/L/"))]
        , \term -> expectExpression term (DataString (strToBts "heLlo"))
        )
      ,
        ( "sed applies several patterns in sequence"
        , "sed"
        ,
          [ ArgExpression (DataString (strToBts "hello"))
          , ArgExpression (DataString (strToBts "s/h/H/"))
          , ArgExpression (DataString (strToBts "s/o/O/"))
          ]
        , \term -> expectExpression term (DataString (strToBts "HellO"))
        )
      ,
        ( "sed puts the group a back reference names into the replacement"
        , "sed"
        ,
          [ ArgExpression (DataString (strToBts "Hello, 2025"))
          , ArgExpression (DataString (strToBts "s/([0-9]+)/\\1!/g"))
          ]
        , \term -> expectExpression term (DataString (strToBts "Hello, 2025!"))
        )
      ,
        ( "sed keeps a digit after an escaped backslash in the replacement"
        , "sed"
        , [ArgExpression (DataString (strToBts "a")), ArgExpression (DataString (strToBts "s/a/\\\\1/"))]
        , \term -> expectExpression term (DataString (strToBts "\\1"))
        )
      ,
        ( "sed puts the whole match where the replacement holds an ampersand"
        , "sed"
        ,
          [ ArgExpression (DataString (strToBts "order 42"))
          , ArgExpression (DataString (strToBts "s/([0-9]+)/<&>/g"))
          ]
        , \term -> expectExpression term (DataString (strToBts "order <42>"))
        )
      ,
        ( "sed keeps an escaped ampersand in the replacement literal"
        , "sed"
        ,
          [ ArgExpression (DataString (strToBts "order 42"))
          , ArgExpression (DataString (strToBts "s/([0-9]+)/<\\&>/g"))
          ]
        , \term -> expectExpression term (DataString (strToBts "order <&>"))
        )
      ]
    conversionCases =
      [
        ( "random-string returns a literal pattern with no specials unchanged"
        , "random-string"
        , [ArgExpression (DataString (strToBts "static-name"))]
        , \term -> expectExpression term (DataString (strToBts "static-name"))
        )
      ,
        ( "tau parses an attribute out of a string expression"
        , "tau"
        , [ArgExpression (DataString (strToBts "x"))]
        , \term -> expectAttribute term (AtLabel "x")
        )
      ,
        ( "string converts a number expression to a string"
        , "string"
        , [ArgExpression (DataNumber (numToBts 5))]
        , \term -> expectExpression term (DataString (strToBts "5"))
        )
      ,
        ( "string keeps the fraction of a number"
        , "string"
        , [ArgExpression (DataNumber (numToBts (-0.375)))]
        , \term -> expectExpression term (DataString (strToBts "-0.375"))
        )
      ,
        ( "string keeps a string expression as is"
        , "string"
        , [ArgExpression (DataString (strToBts "already"))]
        , \term -> expectExpression term (DataString (strToBts "already"))
        )
      ,
        ( "string renders an attribute"
        , "string"
        , [ArgAttribute AtRho]
        , \term -> expectExpression term (DataString (strToBts "ρ"))
        )
      ,
        ( "number parses a number out of a string expression"
        , "number"
        , [ArgExpression (DataString (strToBts "42"))]
        , \term -> expectExpression term (DataNumber (numToBts 42))
        )
      ]
    additionCases =
      [
        ( "sum adds several numeric arguments"
        , "sum"
        , [ArgExpression (DataNumber (numToBts 2)), ArgExpression (DataNumber (numToBts 3))]
        , \term -> expectExpression term (DataNumber (numToBts 5))
        )
      ,
        ( "sum keeps a single numeric argument as is"
        , "sum"
        , [ArgExpression (DataNumber (numToBts 7))]
        , \term -> expectExpression term (DataNumber (numToBts 7))
        )
      ,
        ( "sum of operands that cancel out is still zero"
        , "sum"
        , [ArgExpression (DataNumber (numToBts 4)), ArgExpression (DataNumber (numToBts (-4)))]
        , \term -> expectExpression term (DataNumber (numToBts 0))
        )
      ]
    argumentErrors =
      [
        ( "contextualize fails on the wrong number of arguments"
        , "contextualize"
        , [ArgExpression ExXi]
        , "contextualize() requires exactly 2 arguments"
        )
      ,
        ( "random-tau fails when given arguments"
        , "random-tau"
        , [ArgExpression ExRoot]
        , "random-tau() requires exactly 0 arguments"
        )
      ,
        ( "dataize fails on a non-data-object expression"
        , "dataize"
        , [ArgExpression ExRoot]
        , "Only data objects and bytes are supported"
        )
      ,
        ( "dataize fails on the wrong number of arguments"
        , "dataize"
        , [ArgExpression ExRoot, ArgExpression ExXi]
        , "dataize() requires exactly 1 argument"
        )
      ]
    substitutionErrors =
      [
        ( "sed fails on fewer than two arguments"
        , "sed"
        , [ArgExpression (DataString (strToBts "hello"))]
        , "sed() requires at least two arguments"
        )
      ,
        ( "sed fails when the pattern does not start with 's/'"
        , "sed"
        , [ArgExpression (DataString (strToBts "hello")), ArgExpression (DataString (strToBts "l/L/"))]
        , "sed pattern must start with s/"
        )
      ,
        ( "sed fails when the pattern has no replacement separator"
        , "sed"
        , [ArgExpression (DataString (strToBts "hello")), ArgExpression (DataString (strToBts "s/a"))]
        , "sed pattern must be in format s/pat/rep/[g]"
        )
      ,
        ( "sed fails when the replacement has no closing separator"
        , "sed"
        , [ArgExpression (DataString (strToBts "hello")), ArgExpression (DataString (strToBts "s/a/b"))]
        , "sed pattern must be in format s/pat/rep/[g]"
        )
      ,
        ( "sed fails when the pattern is only a delimiter"
        , "sed"
        , [ArgExpression (DataString (strToBts "hello")), ArgExpression (DataString (strToBts "s/"))]
        , "sed pattern must be in format s/pat/rep/[g]"
        )
      ,
        ( "sed fails when an escaped slash is mistaken for the replacement separator"
        , "sed"
        , [ArgExpression (DataString (strToBts "hello")), ArgExpression (DataString (strToBts "s/a\\/"))]
        , "sed pattern must be in format s/pat/rep/[g]"
        )
      ,
        ( "sed fails when the pattern has an unknown trailing flag"
        , "sed"
        , [ArgExpression (DataString (strToBts "hello")), ArgExpression (DataString (strToBts "s/l/L/x"))]
        , "sed pattern must be in format s/pat/rep/[g]"
        )
      ]
    attributeErrors =
      [
        ( "random-string fails on the wrong number of arguments"
        , "random-string"
        , []
        , "random-string() requires exactly 1"
        )
      ,
        ( "size fails on a non-meta binding argument"
        , "size"
        , [ArgBinding (BiVoid AtRho)]
        , "size() requires exactly 1 meta binding"
        )
      , ("tau fails on the wrong number of arguments", "tau", [], "tau() requires exactly 1 argument")
      ,
        ( "tau fails when the string is a meta attribute"
        , "tau"
        , [ArgExpression (DataString (strToBts "𝜏1"))]
        , "is a meta attribute, not a real one"
        )
      ,
        ( "tau fails when the string is an any-slot attribute"
        , "tau"
        , [ArgExpression (DataString (strToBts "!t1"))]
        , "is a meta attribute, not a real one"
        )
      ]
    conversionErrors =
      [
        ( "string fails on an expression that is neither a number nor a string"
        , "string"
        , [ArgExpression ExRoot]
        , "only 'Φ.number' or 'Φ.string' are allowed"
        )
      ,
        ( "string fails on the wrong number of arguments"
        , "string"
        , []
        , "string() requires exactly 1 argument"
        )
      ,
        ( "number fails on an expression that is not a string"
        , "number"
        , [ArgExpression (DataNumber (numToBts 1))]
        , "expects expression to be 'Φ.string'"
        )
      ,
        ( "number fails on the wrong number of arguments"
        , "number"
        , []
        , "number() requires exactly 1 argument"
        )
      ]
    numericErrors =
      [
        ( "sum fails on a byte array that is not 8 bytes long"
        , "sum"
        , [ArgExpression (DataNumber (BtMany ["68", "65", "6C", "6C", "6F"]))]
        , "Expected 8 bytes for a number, got 5"
        )
      ,
        ( "sum fails on a string even if it is 8 bytes long"
        , "sum"
        , [ArgExpression (DataString (strToBts "abcdefgh"))]
        , "Only numbers and bytes are supported by 'sum' function"
        )
      , ("sum fails on an empty argument list", "sum", [], "sum() requires at least 1 argument")
      ,
        ( "an unsupported function name fails with a descriptive message"
        , "no-such-function"
        , []
        , "Function no-such-function() is not supported or does not exist"
        )
      ]
