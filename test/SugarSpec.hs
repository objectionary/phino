{-# LANGUAGE OverloadedStrings #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module SugarSpec (spec) where

import AST
import Bytes (NonFinite (..))
import CST
import Control.Exception (evaluate)
import Control.Monad (forM_)
import Data.Text qualified as T
import Encoding (Encoding (UNICODE))
import Lining (LineFormat (SINGLELINE))
import Margin (defaultMargin)
import Printer (printExpression')
import Render (Render (render))
import Sugar
import System.Timeout (timeout)
import Test.Hspec

xiExpr :: EXPRESSION
xiExpr = EX_XI XI

rootExpr :: EXPRESSION
rootExpr = EX_GLOBAL Φ

rootDotX :: EXPRESSION
rootDotX = EX_DISPATCH rootExpr NO_SPACE (AT_LABEL "x")

dottedY :: EXPRESSION
dottedY = EX_DISPATCH (EX_XI XI) NO_SPACE (AT_LABEL "y")

exYAttr :: EXPRESSION
exYAttr = EX_ATTR (AT_LABEL "y")

spec :: Spec
spec = do
  sugarModes
  saltyExpressions
  saltyBindings
  saltyConditions
  sweetRho
  inlineVoids
  syntaxRoundTrips

sugarModes :: Spec
sugarModes =
  describe "withSugarType" $ do
    it "SWEET leaves a CST node untouched" (withSugarType SWEET xiExpr `shouldBe` xiExpr)
    it
      "SALTY dispatches to toSalty"
      (withSugarType SALTY (EX_ATTR (AT_LABEL "x")) `shouldBe` toSalty (EX_ATTR (AT_LABEL "x")))

saltyExpressions :: Spec
saltyExpressions =
  describe "toSalty EXPRESSION" $ do
    forM_
      (locatorAndFormationCases ++ leadingRhoCases ++ metaAndApplicationCases)
      (\(desc, sweet, salty) -> it desc (toSalty sweet `shouldBe` salty))

    forM_
      [
        ( "EX_APPLICATION with several tau bindings (AA_TAUS) unrolls into a chain of applications"
        , EX_APPLICATION
            xiExpr
            NO_SPACE
            EOL
            (TAB 1)
            ( AA_TAUS
                ( BI_PAIR
                    (PA_TAU (AT_LABEL "a") ARROW xiExpr)
                    (BDS_PAIR EOL (TAB 1) (PA_TAU (AT_LABEL "b") ARROW xiExpr) (BDS_EMPTY (TAB 1)))
                    (TAB 1)
                )
            )
            EOL
            (TAB 0)
            1
        , "ξ(\n  a ↦ ξ\n)(\n  b ↦ ξ\n)"
        )
      ,
        ( "EX_NUMBER with no extra rho expands into the Q.number(Q.bytes(...)) form"
        , EX_NUMBER 42 (TAB 1) []
        , "Φ.number(\n    φ ↦ Φ.bytes(\n      φ ↦ ⟦\n        Δ ⤍ 40-45-00-00-00-00-00-00\n      ⟧\n    )\n  )"
        )
      ,
        ( "EX_NUMBER preserves an extra rho argument carried alongside the primitive"
        , EX_NUMBER 42 (TAB 1) [ArTau AtRho (ExDispatch ExXi (AtLabel "y"))]
        , "Φ.number(\n    φ ↦ Φ.bytes(\n      φ ↦ ⟦\n        Δ ⤍ 40-45-00-00-00-00-00-00\n      ⟧\n    )\n  )(\n    ρ ↦ ξ.y\n  )"
        )
      ,
        ( "EX_NONFINITE nan expands into the Q.number(Q.bytes(...)) form"
        , EX_NONFINITE Φ NfNan (TAB 1) []
        , "Φ.number(\n    φ ↦ Φ.bytes(\n      φ ↦ ⟦\n        Δ ⤍ 7F-F8-00-00-00-00-00-00\n      ⟧\n    )\n  )"
        )
      ,
        ( "EX_NONFINITE pinf expands into the Q.number(Q.bytes(...)) form"
        , EX_NONFINITE Φ NfPinf (TAB 1) []
        , "Φ.number(\n    φ ↦ Φ.bytes(\n      φ ↦ ⟦\n        Δ ⤍ 7F-F0-00-00-00-00-00-00\n      ⟧\n    )\n  )"
        )
      ,
        ( "EX_NONFINITE ninf keeps an extra rho argument carried alongside the primitive"
        , EX_NONFINITE Φ NfNinf (TAB 1) [ArTau AtRho (ExDispatch ExXi (AtLabel "y"))]
        , "Φ.number(\n    φ ↦ Φ.bytes(\n      φ ↦ ⟦\n        Δ ⤍ FF-F0-00-00-00-00-00-00\n      ⟧\n    )\n  )(\n    ρ ↦ ξ.y\n  )"
        )
      ,
        ( "EX_STRING expands into the Q.string(Q.bytes(...)) form"
        , EX_STRING "hi" (TAB 1) []
        , "Φ.string(\n    φ ↦ Φ.bytes(\n      φ ↦ ⟦\n        Δ ⤍ 68-69\n      ⟧\n    )\n  )"
        )
      ,
        ( "EX_STRING unescapes a newline instead of taking its escape literally"
        , EX_STRING "e\\ne" (TAB 1) []
        , "Φ.string(\n    φ ↦ Φ.bytes(\n      φ ↦ ⟦\n        Δ ⤍ 65-0A-65\n      ⟧\n    )\n  )"
        )
      ,
        ( "EX_STRING unescapes a quote and a backslash into single bytes"
        , EX_STRING "\\\"\\\\" (TAB 1) []
        , "Φ.string(\n    φ ↦ Φ.bytes(\n      φ ↦ ⟦\n        Δ ⤍ 22-5C\n      ⟧\n    )\n  )"
        )
      ,
        ( "EX_STRING unescapes a hex escape back into its byte"
        , EX_STRING "\\x01" (TAB 1) []
        , "Φ.string(\n    φ ↦ Φ.bytes(\n      φ ↦ ⟦\n        Δ ⤍ 01-\n      ⟧\n    )\n  )"
        )
      ]
      (\(desc, sweetExpr, expected) -> it desc (render (toSalty sweetExpr) `shouldBe` expected))

    it
      "default clause leaves terminals untouched"
      $ forM_
        [ rootExpr
        , EX_TERMINATION DEAD
        , EX_META (META NO_EXCL E "x")
        , EX_BYTES (BT_ONE "1F")
        ]
        (\terminal -> toSalty terminal `shouldBe` terminal)
  where
    locatorAndFormationCases =
      [
        ( "EX_ATTR sugars $.x into an explicit xi dispatch"
        , EX_ATTR (AT_LABEL "x")
        , EX_DISPATCH (EX_XI XI) NO_SPACE (AT_LABEL "x")
        )
      ,
        ( "EX_DISPATCH recurses into its callee"
        , EX_DISPATCH (EX_ATTR (AT_LABEL "y")) NO_SPACE (AT_LABEL "x")
        , EX_DISPATCH (EX_DISPATCH (EX_XI XI) NO_SPACE (AT_LABEL "y")) NO_SPACE (AT_LABEL "x")
        )
      ,
        ( "EX_FORMATION with an empty binding stays empty, gaining no void rho"
        , EX_FORMATION LSB NO_EOL NO_TAB (BI_EMPTY NO_TAB) NO_EOL NO_TAB RSB
        , EX_FORMATION LSB NO_EOL NO_TAB (BI_EMPTY NO_TAB) NO_EOL NO_TAB RSB
        )
      ,
        ( "EX_FORMATION with a real binding keeps its layout and gains no void rho"
        , EX_FORMATION
            LSB
            EOL
            (TAB 1)
            (BI_PAIR (PA_TAU (AT_LABEL "x") ARROW xiExpr) (BDS_EMPTY (TAB 1)) (TAB 1))
            EOL
            (TAB 0)
            RSB
        , EX_FORMATION
            LSB
            EOL
            (TAB 1)
            (BI_PAIR (PA_TAU (AT_LABEL "x") ARROW xiExpr) (BDS_EMPTY (TAB 1)) (TAB 1))
            EOL
            (TAB 0)
            RSB
        )
      ]
    leadingRhoCases =
      [
        ( "EX_FORMATION already ending in a void rho is left with that one tail unchanged"
        , EX_FORMATION
            LSB
            EOL
            (TAB 1)
            ( BI_PAIR
                (PA_TAU (AT_LABEL "x") ARROW xiExpr)
                (BDS_PAIR EOL (TAB 1) (PA_VOID (AT_RHO RHO) ARROW EMPTY) (BDS_EMPTY (TAB 1)))
                (TAB 1)
            )
            EOL
            (TAB 0)
            RSB
        , EX_FORMATION
            LSB
            EOL
            (TAB 1)
            ( BI_PAIR
                (PA_TAU (AT_LABEL "x") ARROW xiExpr)
                (BDS_PAIR EOL (TAB 1) (PA_VOID (AT_RHO RHO) ARROW EMPTY) (BDS_EMPTY (TAB 1)))
                (TAB 1)
            )
            EOL
            (TAB 0)
            RSB
        )
      ,
        ( "EX_FORMATION whose head binding is itself the void rho is left unchanged"
        , EX_FORMATION
            LSB
            EOL
            (TAB 1)
            (BI_PAIR (PA_VOID (AT_RHO RHO) ARROW EMPTY) (BDS_EMPTY (TAB 1)) (TAB 1))
            EOL
            (TAB 0)
            RSB
        , EX_FORMATION
            LSB
            EOL
            (TAB 1)
            (BI_PAIR (PA_VOID (AT_RHO RHO) ARROW EMPTY) (BDS_EMPTY (TAB 1)) (TAB 1))
            EOL
            (TAB 0)
            RSB
        )
      ,
        ( "EX_FORMATION whose head binding is a tau bound to rho is left unchanged"
        , EX_FORMATION
            LSB
            EOL
            (TAB 1)
            (BI_PAIR (PA_TAU (AT_RHO RHO) ARROW xiExpr) (BDS_EMPTY (TAB 1)) (TAB 1))
            EOL
            (TAB 0)
            RSB
        , EX_FORMATION
            LSB
            EOL
            (TAB 1)
            (BI_PAIR (PA_TAU (AT_RHO RHO) ARROW xiExpr) (BDS_EMPTY (TAB 1)) (TAB 1))
            EOL
            (TAB 0)
            RSB
        )
      ,
        ( "EX_FORMATION whose head binding is an object-with-params rho is left unchanged"
        , EX_FORMATION
            LSB
            EOL
            (TAB 1)
            (BI_PAIR (PA_FORMATION (AT_RHO RHO) [] ARROW xiExpr) (BDS_EMPTY (TAB 1)) (TAB 1))
            EOL
            (TAB 0)
            RSB
        , EX_FORMATION
            LSB
            EOL
            (TAB 1)
            (BI_PAIR (PA_FORMATION (AT_RHO RHO) [] ARROW xiExpr) (BDS_EMPTY (TAB 1)) (TAB 1))
            EOL
            (TAB 0)
            RSB
        )
      ]
    metaAndApplicationCases =
      [
        ( "EX_FORMATION with a meta binding at the head is left unchanged"
        , EX_FORMATION
            LSB
            EOL
            (TAB 1)
            (BI_META (META NO_EXCL B "X") (BDS_EMPTY (TAB 1)) (TAB 1))
            EOL
            (TAB 0)
            RSB
        , EX_FORMATION
            LSB
            EOL
            (TAB 1)
            (BI_META (META NO_EXCL B "X") (BDS_EMPTY (TAB 1)) (TAB 1))
            EOL
            (TAB 0)
            RSB
        )
      ,
        ( "EX_APPLICATION with a single tau argument (AA_TAU) recurses into callee and argument"
        , EX_APPLICATION
            xiExpr
            NO_SPACE
            EOL
            (TAB 1)
            (AA_TAU (APP_BINDING (PA_TAU (AT_LABEL "y") ARROW xiExpr)))
            EOL
            (TAB 0)
            1
        , EX_APPLICATION
            xiExpr
            NO_SPACE
            EOL
            (TAB 1)
            (AA_TAU (APP_BINDING (PA_TAU (AT_LABEL "y") ARROW xiExpr)))
            EOL
            (TAB 0)
            1
        )
      ,
        ( "EX_FORMATION with a meta tail (no head rho) leaves the meta tail untouched"
        , EX_FORMATION
            LSB
            EOL
            (TAB 1)
            ( BI_PAIR
                (PA_TAU (AT_LABEL "x") ARROW xiExpr)
                (BDS_META EOL (TAB 1) (META NO_EXCL B "X") (BDS_EMPTY (TAB 1)))
                (TAB 1)
            )
            EOL
            (TAB 0)
            RSB
        , EX_FORMATION
            LSB
            EOL
            (TAB 1)
            ( BI_PAIR
                (PA_TAU (AT_LABEL "x") ARROW xiExpr)
                (BDS_META EOL (TAB 1) (META NO_EXCL B "X") (BDS_EMPTY (TAB 1)))
                (TAB 1)
            )
            EOL
            (TAB 0)
            RSB
        )
      ,
        ( "EX_APPLICATION with an empty AA_TAUS binding collapses to its bare callee"
        , EX_APPLICATION rootDotX NO_SPACE EOL (TAB 1) (AA_TAUS (BI_EMPTY (TAB 1))) EOL (TAB 0) 1
        , rootDotX
        )
      ,
        ( "EX_PHI_MEET recurses into its wrapped expression"
        , EX_PHI_MEET Nothing 3 (EX_ATTR (AT_LABEL "x"))
        , EX_PHI_MEET Nothing 3 (EX_DISPATCH (EX_XI XI) NO_SPACE (AT_LABEL "x"))
        )
      ,
        ( "EX_PHI_AGAIN recurses into its wrapped expression"
        , EX_PHI_AGAIN (Just "p") 2 (EX_ATTR (AT_LABEL "x"))
        , EX_PHI_AGAIN (Just "p") 2 (EX_DISPATCH (EX_XI XI) NO_SPACE (AT_LABEL "x"))
        )
      ]

saltyBindings :: Spec
saltyBindings = do
  describe "toSalty BINDING" $
    forM_
      [
        ( "BI_PAIR recurses into its pair and tail"
        , BI_PAIR (PA_TAU (AT_LABEL "x") ARROW (EX_ATTR (AT_LABEL "y"))) (BDS_EMPTY (TAB 1)) (TAB 1)
        , BI_PAIR (PA_TAU (AT_LABEL "x") ARROW dottedY) (BDS_EMPTY (TAB 1)) (TAB 1)
        )
      , ("BI_EMPTY is unchanged", BI_EMPTY (TAB 1), BI_EMPTY (TAB 1))
      ,
        ( "BI_META is unchanged"
        , BI_META (META NO_EXCL B "X") (BDS_EMPTY (TAB 1)) (TAB 1)
        , BI_META (META NO_EXCL B "X") (BDS_EMPTY (TAB 1)) (TAB 1)
        )
      ]
      (\(desc, sweet, salty) -> it desc (toSalty sweet `shouldBe` salty))

  describe "toSalty APP_BINDING" $
    it
      "delegates to the pair instance"
      ( toSalty (APP_BINDING (PA_TAU (AT_LABEL "x") ARROW (EX_ATTR (AT_LABEL "y"))))
          `shouldBe` APP_BINDING (PA_TAU (AT_LABEL "x") ARROW (EX_DISPATCH (EX_XI XI) NO_SPACE (AT_LABEL "y")))
      )

  describe "toSalty BINDINGS" $
    forM_
      [
        ( "BDS_PAIR recurses into its pair and tail"
        , BDS_PAIR EOL (TAB 1) (PA_TAU (AT_LABEL "x") ARROW (EX_ATTR (AT_LABEL "y"))) (BDS_EMPTY (TAB 1))
        , BDS_PAIR
            EOL
            (TAB 1)
            (PA_TAU (AT_LABEL "x") ARROW (EX_DISPATCH (EX_XI XI) NO_SPACE (AT_LABEL "y")))
            (BDS_EMPTY (TAB 1))
        )
      , ("BDS_EMPTY is unchanged", BDS_EMPTY (TAB 1), BDS_EMPTY (TAB 1))
      ]
      (\(desc, sweet, salty) -> it desc (toSalty sweet `shouldBe` salty))

  describe "toSalty PAIR" $
    forM_
      (emptyAndSugaredBodies ++ populatedBodies)
      (\(desc, sweet, salty) -> it desc (toSalty sweet `shouldBe` salty))

  describe "toSalty SET" $
    forM_
      [
        ( "ST_BINDING recurses into its binding"
        , ST_BINDING
            (BI_PAIR (PA_TAU (AT_LABEL "x") ARROW (EX_ATTR (AT_LABEL "y"))) (BDS_EMPTY (TAB 1)) (TAB 1))
        , ST_BINDING
            ( BI_PAIR
                (PA_TAU (AT_LABEL "x") ARROW (EX_DISPATCH (EX_XI XI) NO_SPACE (AT_LABEL "y")))
                (BDS_EMPTY (TAB 1))
                (TAB 1)
            )
        )
      , ("ST_ATTRIBUTES is unchanged", ST_ATTRIBUTES [AT_LABEL "a"], ST_ATTRIBUTES [AT_LABEL "a"])
      ]
      (\(desc, sweet, salty) -> it desc (toSalty sweet `shouldBe` salty))

  describe "toSalty NUMBER" $
    forM_
      [
        ( "LENGTH recurses into its binding"
        , LENGTH (BI_PAIR (PA_TAU (AT_LABEL "x") ARROW (EX_ATTR (AT_LABEL "y"))) (BDS_EMPTY (TAB 1)) (TAB 1))
        , LENGTH
            ( BI_PAIR
                (PA_TAU (AT_LABEL "x") ARROW (EX_DISPATCH (EX_XI XI) NO_SPACE (AT_LABEL "y")))
                (BDS_EMPTY (TAB 1))
                (TAB 1)
            )
        )
      , ("LITERAL is unchanged", LITERAL 3, LITERAL 3)
      ]
      (\(desc, sweet, salty) -> it desc (toSalty sweet `shouldBe` salty))
  where
    emptyAndSugaredBodies =
      [
        ( "PA_TAU recurses into its value"
        , PA_TAU (AT_LABEL "x") ARROW (EX_ATTR (AT_LABEL "y"))
        , PA_TAU (AT_LABEL "x") ARROW (EX_DISPATCH (EX_XI XI) NO_SPACE (AT_LABEL "y"))
        )
      ,
        ( "PA_FORMATION with an empty object body joins its void params ahead of the body"
        , PA_FORMATION
            (AT_LABEL "f")
            [AT_LABEL "p"]
            ARROW
            (EX_FORMATION LSB EOL (TAB 2) (BI_EMPTY (TAB 2)) EOL (TAB 1) RSB)
        , PA_TAU
            (AT_LABEL "f")
            ARROW
            ( EX_FORMATION
                LSB
                EOL
                (TAB 2)
                (BI_PAIR (PA_VOID (AT_LABEL "p") ARROW EMPTY) (BDS_EMPTY (TAB 2)) (TAB 2))
                EOL
                (TAB 1)
                RSB
            )
        )
      ,
        ( "PA_FORMATION carrying the one-binding sugar joins its void params ahead of that binding"
        , PA_FORMATION
            (AT_LABEL "f")
            [AT_LABEL "p"]
            ARROW
            ( EX_SINGLE
                (PA_TAU (AT_LABEL "a") ARROW xiExpr)
                NO_SPACE
                ( EX_FORMATION
                    LSB
                    EOL
                    (TAB 2)
                    (BI_PAIR (PA_TAU (AT_LABEL "a") ARROW xiExpr) (BDS_EMPTY (TAB 2)) (TAB 2))
                    EOL
                    (TAB 1)
                    RSB
                )
            )
        , PA_TAU
            (AT_LABEL "f")
            ARROW
            ( EX_FORMATION
                LSB
                EOL
                (TAB 2)
                ( BI_PAIR
                    (PA_VOID (AT_LABEL "p") ARROW EMPTY)
                    (BDS_PAIR EOL (TAB 2) (PA_TAU (AT_LABEL "a") ARROW xiExpr) (BDS_EMPTY (TAB 2)))
                    (TAB 2)
                )
                EOL
                (TAB 1)
                RSB
            )
        )
      ]
    populatedBodies =
      [
        ( "PA_FORMATION with a non-empty object body joins several void params ahead of the existing bindings"
        , PA_FORMATION
            (AT_LABEL "f")
            [AT_LABEL "p", AT_LABEL "q"]
            ARROW
            ( EX_FORMATION
                LSB
                EOL
                (TAB 2)
                (BI_PAIR (PA_TAU (AT_LABEL "z") ARROW xiExpr) (BDS_EMPTY (TAB 2)) (TAB 2))
                EOL
                (TAB 1)
                RSB
            )
        , PA_TAU
            (AT_LABEL "f")
            ARROW
            ( EX_FORMATION
                LSB
                EOL
                (TAB 2)
                ( BI_PAIR
                    (PA_VOID (AT_LABEL "p") ARROW EMPTY)
                    ( BDS_PAIR
                        EOL
                        (TAB 2)
                        (PA_VOID (AT_LABEL "q") ARROW EMPTY)
                        (BDS_PAIR EOL (TAB 2) (PA_TAU (AT_LABEL "z") ARROW xiExpr) (BDS_EMPTY (TAB 2)))
                    )
                    (TAB 2)
                )
                EOL
                (TAB 1)
                RSB
            )
        )
      ,
        ( "PA_FORMATION with void params and a meta tail carries the meta binding through"
        , PA_FORMATION
            (AT_LABEL "x")
            [AT_LABEL "a"]
            ARROW
            ( EX_FORMATION
                LSB
                EOL
                (TAB 2)
                (BI_META (META NO_EXCL B "B") (BDS_EMPTY (TAB 2)) (TAB 2))
                EOL
                (TAB 1)
                RSB
            )
        , PA_TAU
            (AT_LABEL "x")
            ARROW
            ( EX_FORMATION
                LSB
                EOL
                (TAB 2)
                ( BI_PAIR
                    (PA_VOID (AT_LABEL "a") ARROW EMPTY)
                    (BDS_META EOL (TAB 2) (META NO_EXCL B "B") (BDS_EMPTY (TAB 2)))
                    (TAB 2)
                )
                EOL
                (TAB 1)
                RSB
            )
        )
      ,
        ( "default clause leaves a PA_VOID pair untouched"
        , PA_VOID (AT_LABEL "x") ARROW QUESTION
        , PA_VOID (AT_LABEL "x") ARROW QUESTION
        )
      ]

saltyConditions :: Spec
saltyConditions = do
  describe "toSalty COMPARABLE" $
    forM_
      [ ("CMP_ATTR is unchanged", CMP_ATTR (AT_LABEL "x"), CMP_ATTR (AT_LABEL "x"))
      ,
        ( "CMP_EXPR recurses into its expression"
        , CMP_EXPR (EX_ATTR (AT_LABEL "y"))
        , CMP_EXPR (EX_DISPATCH (EX_XI XI) NO_SPACE (AT_LABEL "y"))
        )
      , ("CMP_NUM recurses into its number", CMP_NUM (LITERAL 4), CMP_NUM (LITERAL 4))
      ]
      (\(desc, sweet, salty) -> it desc (toSalty sweet `shouldBe` salty))

  describe "toSalty CONDITION" $
    forM_
      [
        ( "CO_BELONGS recurses into its set"
        , CO_BELONGS (AT_LABEL "x") IN (ST_BINDING (BI_EMPTY (TAB 1)))
        , CO_BELONGS (AT_LABEL "x") IN (ST_BINDING (BI_EMPTY (TAB 1)))
        )
      ,
        ( "CO_LOGIC recurses into every condition"
        , CO_LOGIC [CO_NF exYAttr] AND
        , CO_LOGIC [CO_NF dottedY] AND
        )
      , ("CO_NF recurses into its expression", CO_NF exYAttr, CO_NF dottedY)
      , ("CO_ABSOLUTE recurses into its expression", CO_ABSOLUTE exYAttr IN, CO_ABSOLUTE dottedY IN)
      , ("CO_NOT recurses into its condition", CO_NOT (CO_NF exYAttr), CO_NOT (CO_NF dottedY))
      ,
        ( "CO_COMPARE recurses into both sides"
        , CO_COMPARE (CMP_ATTR (AT_LABEL "x")) EQUAL (CMP_EXPR exYAttr)
        , CO_COMPARE (CMP_ATTR (AT_LABEL "x")) EQUAL (CMP_EXPR dottedY)
        )
      , ("CO_MATCHES recurses into its expression", CO_MATCHES "abc" exYAttr, CO_MATCHES "abc" dottedY)
      ,
        ( "CO_PART_OF recurses into its expression"
        , CO_PART_OF exYAttr (BI_EMPTY (TAB 1))
        , CO_PART_OF dottedY (BI_EMPTY (TAB 1))
        )
      ,
        ( "CO_DISJOINT recurses into every group"
        , CO_DISJOINT [AT_LABEL "a"] [BI_EMPTY (TAB 1)]
        , CO_DISJOINT [AT_LABEL "a"] [BI_EMPTY (TAB 1)]
        )
      , ("CO_FORMATION recurses into its expression", CO_FORMATION exYAttr, CO_FORMATION dottedY)
      , ("CO_EMPTY is unchanged", CO_EMPTY, CO_EMPTY)
      ]
      (\(desc, sweet, salty) -> it desc (toSalty sweet `shouldBe` salty))

  describe "toSalty EXTRA_ARG" $
    forM_
      [ ("ARG_EXPR recurses", ARG_EXPR exYAttr, ARG_EXPR dottedY)
      , ("ARG_BINDING recurses", ARG_BINDING (BI_EMPTY (TAB 1)), ARG_BINDING (BI_EMPTY (TAB 1)))
      , ("ARG_ATTR is unchanged", ARG_ATTR (AT_LABEL "x"), ARG_ATTR (AT_LABEL "x"))
      , ("ARG_BYTES is unchanged", ARG_BYTES (BT_ONE "1F"), ARG_BYTES (BT_ONE "1F"))
      ]
      (\(desc, sweet, salty) -> it desc (toSalty sweet `shouldBe` salty))

  describe "toSalty EXTRA" $
    it
      "recurses into its meta and every argument"
      ( toSalty (EXTRA (ARG_EXPR (EX_ATTR (AT_LABEL "y"))) "f" [ARG_ATTR (AT_LABEL "n")])
          `shouldBe` EXTRA (ARG_EXPR (EX_DISPATCH (EX_XI XI) NO_SPACE (AT_LABEL "y"))) "f" [ARG_ATTR (AT_LABEL "n")]
      )

  describe "withoutRho" $
    forM_
      (leadingRhoFormations ++ rhoBindingsAndSingleArguments ++ rhoArgumentChains ++ rhoTailsAndWrappers)
      (\(desc, input, expected) -> it desc (withoutRho SALTY input `shouldBe` expected))
  where
    leadingRhoFormations =
      [
        ( "a formation whose only binding is rho collapses to the compact empty layout"
        , EX_FORMATION
            LSB
            EOL
            (TAB 1)
            (BI_PAIR (PA_VOID (AT_RHO RHO) ARROW EMPTY) (BDS_EMPTY (TAB 1)) (TAB 1))
            EOL
            (TAB 0)
            RSB
        , EX_FORMATION LSB NO_EOL NO_TAB (BI_EMPTY (TAB 1)) NO_EOL NO_TAB RSB
        )
      ,
        ( "a formation whose head binding is a meta is left with its own layout"
        , EX_FORMATION
            LSB
            EOL
            (TAB 1)
            (BI_META (META NO_EXCL B "X") (BDS_EMPTY (TAB 1)) (TAB 1))
            EOL
            (TAB 0)
            RSB
        , EX_FORMATION
            LSB
            EOL
            (TAB 1)
            (BI_META (META NO_EXCL B "X") (BDS_EMPTY (TAB 1)) (TAB 1))
            EOL
            (TAB 0)
            RSB
        )
      ,
        ( "dropping a leading rho promotes a following meta tail into the head binding"
        , EX_FORMATION
            LSB
            EOL
            (TAB 1)
            ( BI_PAIR
                (PA_VOID (AT_RHO RHO) ARROW EMPTY)
                (BDS_META EOL (TAB 1) (META NO_EXCL B "X") (BDS_EMPTY (TAB 1)))
                (TAB 1)
            )
            EOL
            (TAB 0)
            RSB
        , EX_FORMATION
            LSB
            EOL
            (TAB 1)
            (BI_META (META NO_EXCL B "X") (BDS_EMPTY (TAB 1)) (TAB 1))
            EOL
            (TAB 0)
            RSB
        )
      ,
        ( "dropping a leading rho promotes a following pair tail into the head binding"
        , EX_FORMATION
            LSB
            EOL
            (TAB 1)
            ( BI_PAIR
                (PA_VOID (AT_RHO RHO) ARROW EMPTY)
                (BDS_PAIR EOL (TAB 1) (PA_TAU (AT_LABEL "x") ARROW xiExpr) (BDS_EMPTY (TAB 1)))
                (TAB 1)
            )
            EOL
            (TAB 0)
            RSB
        , EX_FORMATION
            LSB
            EOL
            (TAB 1)
            (BI_PAIR (PA_TAU (AT_LABEL "x") ARROW xiExpr) (BDS_EMPTY (TAB 1)) (TAB 1))
            EOL
            (TAB 0)
            RSB
        )
      ]
    rhoBindingsAndSingleArguments =
      [
        ( "a rho binding in the middle of a chain is dropped, its neighbours kept"
        , EX_FORMATION
            LSB
            EOL
            (TAB 1)
            ( BI_PAIR
                (PA_TAU (AT_LABEL "x") ARROW xiExpr)
                ( BDS_PAIR
                    EOL
                    (TAB 1)
                    (PA_VOID (AT_RHO RHO) ARROW EMPTY)
                    (BDS_PAIR EOL (TAB 1) (PA_TAU (AT_LABEL "y") ARROW xiExpr) (BDS_EMPTY (TAB 1)))
                )
                (TAB 1)
            )
            EOL
            (TAB 0)
            RSB
        , EX_FORMATION
            LSB
            EOL
            (TAB 1)
            ( BI_PAIR
                (PA_TAU (AT_LABEL "x") ARROW xiExpr)
                (BDS_PAIR EOL (TAB 1) (PA_TAU (AT_LABEL "y") ARROW xiExpr) (BDS_EMPTY (TAB 1)))
                (TAB 1)
            )
            EOL
            (TAB 0)
            RSB
        )
      ,
        ( "an application whose only tau argument (AA_TAU) is rho collapses to its bare callee"
        , EX_APPLICATION
            rootDotX
            NO_SPACE
            EOL
            (TAB 1)
            (AA_TAU (APP_BINDING (PA_TAU (AT_RHO RHO) ARROW xiExpr)))
            EOL
            (TAB 0)
            1
        , rootDotX
        )
      ,
        ( "an application whose only tau argument (AA_TAU) is not rho is kept"
        , EX_APPLICATION
            rootDotX
            NO_SPACE
            EOL
            (TAB 1)
            (AA_TAU (APP_BINDING (PA_TAU (AT_LABEL "y") ARROW xiExpr)))
            EOL
            (TAB 0)
            1
        , EX_APPLICATION
            rootDotX
            NO_SPACE
            EOL
            (TAB 1)
            (AA_TAU (APP_BINDING (PA_TAU (AT_LABEL "y") ARROW xiExpr)))
            EOL
            (TAB 0)
            1
        )
      ]
    rhoArgumentChains =
      [
        ( "an application argument chain (AA_TAUS) that strips down to nothing collapses to the bare callee"
        , EX_APPLICATION
            rootDotX
            NO_SPACE
            EOL
            (TAB 1)
            (AA_TAUS (BI_PAIR (PA_TAU (AT_RHO RHO) ARROW xiExpr) (BDS_EMPTY (TAB 1)) (TAB 1)))
            EOL
            (TAB 0)
            1
        , rootDotX
        )
      ,
        ( "an application argument chain (AA_TAUS) keeps whatever remains after dropping rho"
        , EX_APPLICATION
            rootDotX
            NO_SPACE
            EOL
            (TAB 1)
            ( AA_TAUS
                ( BI_PAIR
                    (PA_TAU (AT_RHO RHO) ARROW xiExpr)
                    (BDS_PAIR EOL (TAB 1) (PA_TAU (AT_LABEL "z") ARROW xiExpr) (BDS_EMPTY (TAB 1)))
                    (TAB 1)
                )
            )
            EOL
            (TAB 0)
            1
        , EX_APPLICATION
            rootDotX
            NO_SPACE
            EOL
            (TAB 1)
            (AA_TAUS (BI_PAIR (PA_TAU (AT_LABEL "z") ARROW xiExpr) (BDS_EMPTY (TAB 1)) (TAB 1)))
            EOL
            (TAB 0)
            1
        )
      ,
        ( "an application argument chain (AA_TAUS) headed by a meta is kept"
        , EX_APPLICATION
            rootDotX
            NO_SPACE
            EOL
            (TAB 1)
            (AA_TAUS (BI_META (META NO_EXCL B "X") (BDS_EMPTY (TAB 1)) (TAB 1)))
            EOL
            (TAB 0)
            1
        , EX_APPLICATION
            rootDotX
            NO_SPACE
            EOL
            (TAB 1)
            (AA_TAUS (BI_META (META NO_EXCL B "X") (BDS_EMPTY (TAB 1)) (TAB 1)))
            EOL
            (TAB 0)
            1
        )
      ,
        ( "an application argument chain (AA_TAUS) promotes a meta tail after dropping the leading rho"
        , EX_APPLICATION
            rootDotX
            NO_SPACE
            EOL
            (TAB 1)
            ( AA_TAUS
                ( BI_PAIR
                    (PA_TAU (AT_RHO RHO) ARROW xiExpr)
                    (BDS_META EOL (TAB 1) (META NO_EXCL B "X") (BDS_EMPTY (TAB 1)))
                    (TAB 1)
                )
            )
            EOL
            (TAB 0)
            1
        , EX_APPLICATION
            rootDotX
            NO_SPACE
            EOL
            (TAB 1)
            (AA_TAUS (BI_META (META NO_EXCL B "X") (BDS_EMPTY (TAB 1)) (TAB 1)))
            EOL
            (TAB 0)
            1
        )
      ]
    rhoTailsAndWrappers =
      [
        ( "an application argument chain (AA_TAUS) drops a rho pair in its tail, keeping the head"
        , EX_APPLICATION
            rootDotX
            NO_SPACE
            EOL
            (TAB 1)
            ( AA_TAUS
                ( BI_PAIR
                    (PA_TAU (AT_LABEL "a") ARROW xiExpr)
                    (BDS_PAIR EOL (TAB 1) (PA_TAU (AT_RHO RHO) ARROW xiExpr) (BDS_EMPTY (TAB 1)))
                    (TAB 1)
                )
            )
            EOL
            (TAB 0)
            1
        , EX_APPLICATION
            rootDotX
            NO_SPACE
            EOL
            (TAB 1)
            (AA_TAUS (BI_PAIR (PA_TAU (AT_LABEL "a") ARROW xiExpr) (BDS_EMPTY (TAB 1)) (TAB 1)))
            EOL
            (TAB 0)
            1
        )
      ,
        ( "a xi.rho dispatch value is left untouched (only bindings and app arguments are stripped)"
        , EX_DISPATCH xiExpr NO_SPACE (AT_RHO RHO)
        , EX_DISPATCH xiExpr NO_SPACE (AT_RHO RHO)
        )
      ,
        ( "a phi-meet wrapper recurses into its wrapped expression via goExpr"
        , EX_PHI_MEET
            Nothing
            2
            ( EX_FORMATION
                LSB
                EOL
                (TAB 1)
                (BI_PAIR (PA_VOID (AT_RHO RHO) ARROW EMPTY) (BDS_EMPTY (TAB 1)) (TAB 1))
                EOL
                (TAB 0)
                RSB
            )
        , EX_PHI_MEET Nothing 2 (EX_FORMATION LSB NO_EOL NO_TAB (BI_EMPTY (TAB 1)) NO_EOL NO_TAB RSB)
        )
      ,
        ( "a phi-again wrapper recurses into its wrapped expression via goExpr"
        , EX_PHI_AGAIN
            (Just "a")
            1
            ( EX_FORMATION
                LSB
                EOL
                (TAB 1)
                (BI_PAIR (PA_VOID (AT_RHO RHO) ARROW EMPTY) (BDS_EMPTY (TAB 1)) (TAB 1))
                EOL
                (TAB 0)
                RSB
            )
        , EX_PHI_AGAIN (Just "a") 1 (EX_FORMATION LSB NO_EOL NO_TAB (BI_EMPTY (TAB 1)) NO_EOL NO_TAB RSB)
        )
      ,
        ( "a lambda pair is not rho and is kept via the goPair catch-all"
        , EX_FORMATION
            LSB
            EOL
            (TAB 1)
            (BI_PAIR (PA_LAMBDA "some.func") (BDS_EMPTY (TAB 1)) (TAB 1))
            EOL
            (TAB 0)
            RSB
        , EX_FORMATION
            LSB
            EOL
            (TAB 1)
            (BI_PAIR (PA_LAMBDA "some.func") (BDS_EMPTY (TAB 1)) (TAB 1))
            EOL
            (TAB 0)
            RSB
        )
      ]

sweetRho :: Spec
sweetRho =
  describe "withoutRho in the sweet syntax" $
    forM_
      [
        ( "a formation left with one binding takes the one-binding sugar"
        , EX_FORMATION
            LSB
            EOL
            (TAB 1)
            ( BI_PAIR
                (PA_LAMBDA "Fn")
                (BDS_PAIR EOL (TAB 1) (PA_TAU (AT_RHO RHO) ARROW xiExpr) (BDS_EMPTY (TAB 1)))
                (TAB 1)
            )
            EOL
            (TAB 0)
            RSB
        , EX_SINGLE
            (PA_LAMBDA "Fn")
            NO_SPACE
            (EX_FORMATION LSB EOL (TAB 1) (BI_PAIR (PA_LAMBDA "Fn") (BDS_EMPTY (TAB 1)) (TAB 1)) EOL (TAB 0) RSB)
        )
      ,
        ( "a formation left with two bindings stays a formation"
        , EX_FORMATION
            LSB
            EOL
            (TAB 1)
            (BI_PAIR (PA_LAMBDA "Fn") (BDS_PAIR EOL (TAB 1) (PA_DELTA BT_EMPTY) (BDS_EMPTY (TAB 1))) (TAB 1))
            EOL
            (TAB 0)
            RSB
        , EX_FORMATION
            LSB
            EOL
            (TAB 1)
            (BI_PAIR (PA_LAMBDA "Fn") (BDS_PAIR EOL (TAB 1) (PA_DELTA BT_EMPTY) (BDS_EMPTY (TAB 1))) (TAB 1))
            EOL
            (TAB 0)
            RSB
        )
      ,
        ( "a one-binding sugar standing for a rho collapses to the empty formation"
        , EX_SINGLE
            (PA_TAU (AT_RHO RHO) ARROW xiExpr)
            NO_SPACE
            ( EX_FORMATION
                LSB
                EOL
                (TAB 1)
                (BI_PAIR (PA_TAU (AT_RHO RHO) ARROW xiExpr) (BDS_EMPTY (TAB 1)) (TAB 1))
                EOL
                (TAB 0)
                RSB
            )
        , EX_FORMATION LSB NO_EOL NO_TAB (BI_EMPTY (TAB 1)) NO_EOL NO_TAB RSB
        )
      ]
      (\(desc, input, expected) -> it desc (withoutRho SWEET input `shouldBe` expected))

inlineVoids :: Spec
inlineVoids =
  it "keeps the one-binding sugar a formation after inline voids is left with" $
    render
      ( withoutRho
          SWEET
          ( EX_FORMATION
              LSB
              EOL
              (TAB 1)
              ( BI_PAIR
                  ( PA_FORMATION
                      (AT_LABEL "x")
                      [AT_LABEL "y"]
                      ARROW
                      ( EX_FORMATION
                          LSB
                          EOL
                          (TAB 2)
                          ( BI_PAIR
                              (PA_TAU (AT_LABEL "a") ARROW xiExpr)
                              (BDS_PAIR EOL (TAB 2) (PA_TAU (AT_RHO RHO) ARROW xiExpr) (BDS_EMPTY (TAB 2)))
                              (TAB 2)
                          )
                          EOL
                          (TAB 1)
                          RSB
                      )
                  )
                  (BDS_EMPTY (TAB 1))
                  (TAB 1)
              )
              EOL
              (TAB 0)
              RSB
          )
      )
      `shouldBe` "⟦\n  x(y) ↦ ξ:a\n⟧"

syntaxRoundTrips :: Spec
syntaxRoundTrips =
  describe "full pipeline round trips, SWEET vs SALTY" $ do
    let config :: SugarType -> (SugarType, Encoding, LineFormat, Int)
        config sugar = (sugar, UNICODE, SINGLELINE, defaultMargin)
        applied :: Argument -> Argument -> Expression
        applied first =
          ExApplication
            (ExApplication (DataNumber (BtMany ["40", "45", "00", "00", "00", "00", "00", "00"])) first)
    it
      "a sweet numeric literal expands into Q.number(Q.bytes(...)) when salted"
      $ do
        let number = DataNumber (BtMany ["40", "45", "00", "00", "00", "00", "00", "00"])
        printExpression' number (config SWEET) `shouldBe` "42.0"
        printExpression' number (config SALTY)
          `shouldBe` "Φ.number( φ ↦ Φ.bytes( φ ↦ ⟦ Δ ⤍ 40-45-00-00-00-00-00-00 ⟧ ) )"
    it
      "a sweet string literal expands into Q.string(Q.bytes(...)) when salted"
      $ do
        let string = DataString (BtMany ["68", "69"])
        printExpression' string (config SWEET) `shouldBe` "\"hi\""
        printExpression' string (config SALTY) `shouldBe` "Φ.string( φ ↦ Φ.bytes( φ ↦ ⟦ Δ ⤍ 68-69 ⟧ ) )"
    it
      "an application with several arguments sugars/salts between e(u ↦ e0, v ↦ e1) and e(u ↦ e0)(v ↦ e1)"
      $ do
        let multiArgApp =
              ExApplication
                (ExApplication (ExDispatch ExRoot (AtLabel "e")) (ArTau (AtLabel "u") ExRoot))
                (ArTau (AtLabel "v") ExXi)
        printExpression' multiArgApp (config SWEET) `shouldBe` "Φ.e( u ↦ Φ, v ↦ ξ )"
        printExpression' multiArgApp (config SALTY) `shouldBe` "Φ.e( u ↦ Φ )( v ↦ ξ )"
    it
      "a nested object-with-params formation sugars/salts between obj(p, q) -> [[..]] and its expanded void bindings"
      $ do
        let nestedForm =
              ExFormation
                [ BiTau
                    (AtLabel "obj")
                    (ExFormation [BiVoid (AtLabel "p"), BiVoid (AtLabel "q"), BiTau (AtLabel "z") ExXi])
                ]
        printExpression' nestedForm (config SWEET) `shouldBe` "⟦ obj(p, q) ↦ ξ:z ⟧"
        printExpression' nestedForm (config SALTY) `shouldBe` "⟦ obj ↦ ⟦ p ↦ ∅, q ↦ ∅, z ↦ ξ ⟧ ⟧"
    it
      "a phi-meet/phi-again chain renders identically under both sugar types"
      $ do
        let meetChain =
              ExFormation
                [ BiTau (AtLabel "x") (ExPhiMeet Nothing 2 (ExPhiAgain (Just "a") 1 (ExDispatch ExXi (AtLabel "y"))))
                ]
        printExpression' meetChain (config SWEET) `shouldBe` "\\phinoMeet{2}{ \\phinoAgain{a:1} }:x"
        printExpression' meetChain (config SALTY) `shouldBe` "⟦ x ↦ \\phinoMeet{2}{ \\phinoAgain{a:1} } ⟧"
    it "a ρ applied to a number literal after another argument keeps its place when sweet" $
      printExpression' (applied (ArTau (AtLabel "x") ExXi) (ArTau AtRho ExTermination)) (config SWEET)
        `shouldBe` "42.0( x ↦ ξ, ρ ↦ ⊥ )"
    it "a ρ applied to a number literal after another argument keeps its place when salted" $
      printExpression' (applied (ArTau (AtLabel "x") ExXi) (ArTau AtRho ExTermination)) (config SALTY)
        `shouldBe` "Φ.number( φ ↦ Φ.bytes( φ ↦ ⟦ Δ ⤍ 40-45-00-00-00-00-00-00 ⟧ ) )( x ↦ ξ )( ρ ↦ ⊥ )"
    it "a ρ applied straight to a number literal is dropped when sweet" $
      printExpression' (applied (ArTau AtRho ExTermination) (ArTau (AtLabel "x") ExXi)) (config SWEET)
        `shouldBe` "42.0( x ↦ ξ )"
    it "a ρ applied straight to a number literal keeps its place when salted" $
      printExpression' (applied (ArTau AtRho ExTermination) (ArTau (AtLabel "x") ExXi)) (config SALTY)
        `shouldBe` "Φ.number( φ ↦ Φ.bytes( φ ↦ ⟦ Δ ⤍ 40-45-00-00-00-00-00-00 ⟧ ) )( ρ ↦ ⊥ )( x ↦ ξ )"
    it "salts a call of many named arguments in linear time" $ do
      let call =
            foldl
              (\callee position -> ExApplication callee (ArTau (AtLabel (T.pack ("a" ++ show position))) ExXi))
              (ExDispatch ExXi (AtLabel "f"))
              [0 .. 15999 :: Int]
      printed <- timeout 5000000 (evaluate (length (printExpression' call (config SALTY))))
      printed `shouldSatisfy` (== Just 212893)
