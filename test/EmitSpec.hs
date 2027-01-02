{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module EmitSpec where

import AST
import Control.Monad (forM_)
import Data.Either (fromRight)
import Data.List (isInfixOf, isPrefixOf, nub)
import Emit (emitted)
import Engine (current)
import Test.Hspec (Spec, describe, it, shouldBe, shouldNotSatisfy, shouldSatisfy)
import Yaml qualified as Y

spec :: Spec
spec = do
  compiledRules
  invalidInferenceRules
  invalidRewrites

compiledRules :: Spec
compiledRules = do
  describe "emitted" $ do
    moduleContents
    bindingReconstruction
    namedRules
    ruleDeclarations
    inferenceSteps
    metaMatching
    formationRewrites
  describe "emitted refuses a rule of contextualization" $
    it "with a premise that is no contextualization" $
      emitted
        []
        []
        [ Y.ContextualizeRule
            "cm"
            Nothing
            (ExMeta "n1")
            (ExMeta "k1")
            (ExMeta "n2")
            [Y.Premise "n2" (Y.OpNormalize (ExMeta "n1"))]
        ]
        []
        []
        []
        `shouldBe` Left
          "The contextualization rule 'cm' cannot be compiled, since its premise 'n2' is not a contextualization"
  where
    moduleContents = do
      it "writes the module the flag 'compiled' links in" $
        fromRight
          ""
          (emitted Y.normalizationRules [] Y.contextualizationRules Y.morphingRules Y.dataizationRules current)
          `shouldSatisfy` ("module Compiled (compiled) where" `isInfixOf`)
      it "writes a function for every built-in rule of normalization" $
        fromRight
          ""
          (emitted Y.normalizationRules [] Y.contextualizationRules Y.morphingRules Y.dataizationRules current)
          `shouldSatisfy` (\source -> all (\rule -> ("R.directed " ++ show rule.name) `isInfixOf` source) Y.normalizationRules)
      it "asks a built-in rule of normalization in the one walk, told it is a redex" $
        fromRight
          ""
          ( emitted
              [ Y.Rule
                  "kq"
                  Nothing
                  Nothing
                  (ExDispatch ExTermination (AtLabel "wv"))
                  ExTermination
                  Nothing
                  Nothing
                  Nothing
              ]
              []
              []
              []
              []
              []
          )
          `shouldSatisfy` ("(0, True, rewriteKq normal)" `isInfixOf`)
      it "leaves a rule of '--rule' out of the one walk" $
        fromRight
          ""
          ( emitted
              []
              [Y.Rule "jd" Nothing Nothing (ExDispatch ExXi (AtLabel "pe")) ExRoot Nothing Nothing Nothing]
              []
              []
              []
              []
          )
          `shouldNotSatisfy` ("rewriteJd)" `isInfixOf`)
      it "hands the engine the rules matching a term" $
        fromRight
          ""
          (emitted Y.normalizationRules [] Y.contextualizationRules Y.morphingRules Y.dataizationRules current)
          `shouldSatisfy` ("En._matching = \\universe -> Set.fromList . matching universe" `isInfixOf`)
      it "writes an equation for every rule of contextualization" $
        fromRight
          ""
          (emitted Y.normalizationRules [] Y.contextualizationRules Y.morphingRules Y.dataizationRules current)
          `shouldSatisfy` ( \source -> all (\rule -> ("(" ++ show rule.name ++ ", ") `isInfixOf` source) Y.contextualizationRules
                          )
      it "returns the formation cf matches with its cached validation" $
        fromRight "" (emitted [] [] Y.contextualizationRules [] [] [])
          `shouldSatisfy` ( "contextualizeCf _ term _ =\n  [ (\"cf\", pure (Right (B.validated term)))\n  | ExFormation _ <- [term]\n  ]"
                              `isInfixOf`
                          )
    bindingReconstruction = do
      it "compares the bindings of a formation it passes through with those of the context" $
        fromRight
          ""
          ( emitted
              []
              []
              [ Y.ContextualizeRule
                  "mg"
                  Nothing
                  (ExFormation [BiMeta "B3"])
                  (ExFormation [BiMeta "B3"])
                  (ExFormation [BiMeta "B3"])
                  []
              ]
              []
              []
              []
          )
          `shouldSatisfy` ( "contextualizeMg _ term context =\n  [ (\"mg\", pure (Right (B.validated term)))\n  | ExFormation x1 <- [term]\n  , ExFormation x2 <- [context]\n  , ExFormation x1 == ExFormation x2\n  ]"
                              `isInfixOf`
                          )
      it "rebuilds the bindings a contextualization rule takes out of a formation" $
        fromRight
          ""
          ( emitted
              []
              []
              [ Y.ContextualizeRule
                  "el"
                  Nothing
                  (ExFormation [BiVoid (AtLabel "vy"), BiMeta "B7"])
                  (ExMeta "k1")
                  (ExFormation [BiMeta "B7"])
                  []
              ]
              []
              []
              []
          )
          `shouldSatisfy` ("pure (Right (B.formed x3))" `isInfixOf`)
      it "keeps the facts of the formation stay returns" $
        fromRight "" (emitted Y.normalizationRules [] [] [] [] [])
          `shouldSatisfy` ("rewriteStay _ _ term =\n  [ B.validated (relocated x1 x5)\n" `isInfixOf`)
      it "keeps the facts of the formation dot names" $
        fromRight "" (emitted [] [] [] Y.morphingRules [] [])
          `shouldSatisfy` ("ArTau AtRho (B.validated (relocated x1 x4))" `isInfixOf`)
      it "rebuilds the shorter formation dot contextualizes in" $
        fromRight "" (emitted [] [] [] Y.morphingRules [] [])
          `shouldSatisfy` ("In.Contextualizes x7 (B.formed x5)" `isInfixOf`)
      it "rebuilds the formation copy fills a void of" $
        fromRight "" (emitted Y.normalizationRules [] [] [] [] [])
          `shouldSatisfy` ("rewriteCopy normal _ term =\n  [ B.formed (concat [x6, [BiTau x2 x3]])\n" `isInfixOf`)
    namedRules = do
      forM_
        [
          ( "whose binding a rule puts first"
          , ExFormation [BiMeta "B4", BiTau AtPhi (ExMeta "e6")]
          , ExFormation [BiTau AtPhi (ExMeta "e6"), BiMeta "B4"]
          )
        ,
          ( "whose binding gets another attribute"
          , ExFormation [BiMeta "B4", BiTau AtPhi (ExMeta "e6")]
          , ExFormation [BiMeta "B4", BiTau AtRho (ExMeta "e6")]
          )
        ,
          ( "whose value stood elsewhere before"
          , ExApplication (ExMeta "e6") (ArTau AtPhi (ExFormation [BiMeta "B4", BiTau AtPhi (ExMeta "e6")]))
          , ExFormation [BiMeta "B4", BiTau AtPhi (ExMeta "e6")]
          )
        ]
        ( \(desc, pattern', result) ->
            it ("rebuilds a formation " ++ desc) $
              fromRight
                ""
                (emitted [] [Y.Rule "zu" Nothing Nothing pattern' result Nothing Nothing Nothing] [] [] [] [])
                `shouldSatisfy` ("  [ B.formed (concat [" `isInfixOf`)
        )
      it "writes a rule of '--rule' beside the built-in ones" $
        fromRight
          ""
          ( emitted
              []
              [Y.Rule "kwpr" Nothing Nothing (ExDispatch ExXi (AtLabel "hq")) ExRoot Nothing Nothing Nothing]
              []
              []
              []
              []
          )
          `shouldSatisfy` ("R.directed \"kwpr\" False rewriteKwpr" `isInfixOf`)
      it "imports the texts a label of a rule is spelled with" $
        fromRight
          ""
          ( emitted
              []
              [Y.Rule "lb" Nothing Nothing (ExDispatch ExXi (AtLabel "hq")) ExRoot Nothing Nothing Nothing]
              []
              []
              []
              []
          )
          `shouldSatisfy` ("import qualified Data.Text as T" `isInfixOf`)
      it "tells two rules of the same name apart" $
        fromRight
          ""
          ( emitted
              []
              [ Y.Rule "ov" Nothing Nothing ExXi ExRoot Nothing Nothing Nothing
              , Y.Rule "ov" Nothing Nothing ExRoot ExXi Nothing Nothing Nothing
              ]
              []
              []
              []
              []
          )
          `shouldSatisfy` (\source -> all (`isInfixOf` source) ["stepOv0 ::", "stepOv1 ::"])
    ruleDeclarations = do
      forM_
        [ ["probe-a", "probe a", "probe a0"]
        , ["probe a0", "probe-a", "probe a"]
        , ["a1", "a1"] ++ ["unique" ++ show idx | idx <- [0 :: Int .. 7]] ++ ["a", "a"]
        ]
        ( \names -> it ("keeps declarations unique for " ++ show names) $ do
            let rules = [Y.Rule name Nothing Nothing ExXi ExRoot Nothing Nothing Nothing | name <- names]
                source = fromRight "" (emitted [] rules [] [] [] [])
                declarations =
                  [ name
                  | line <- lines source
                  , name : "::" : _ <- [words line]
                  , name /= "steps"
                  , any (`isPrefixOf` name) ["step", "rewrite"]
                  ]
            length declarations `shouldBe` 2 * length names
            length (nub declarations) `shouldBe` length declarations
        )
      it "keeps the comment of a rule named by a folded scalar on one line" $
        fromRight
          ""
          ( emitted
              []
              [Y.Rule "folded rule name\n" Nothing Nothing ExXi ExRoot Nothing Nothing Nothing]
              []
              []
              []
              []
          )
          `shouldSatisfy` ("-- The rule 'folded rule name'.\n" `isInfixOf`)
      it "tells two metas apart whose names differ by a hyphen and an underscore" $
        fromRight
          ""
          ( emitted
              []
              [ Y.Rule
                  "mc"
                  Nothing
                  Nothing
                  (ExMeta "e1")
                  (ExFormation [BiTau (AtLabel "y") (ExMeta "e-left"), BiTau (AtLabel "z") (ExMeta "e_left")])
                  Nothing
                  ( Just
                      [ Y.Extra
                          (Y.ArgExpression (ExMeta "e-left"))
                          "contextualize"
                          [Y.ArgExpression ExRoot, Y.ArgExpression (ExFormation [])]
                      , Y.Extra
                          (Y.ArgExpression (ExMeta "e_left"))
                          "contextualize"
                          [Y.ArgExpression ExXi, Y.ArgExpression (ExFormation [])]
                      ]
                  )
                  Nothing
              ]
              []
              []
              []
              []
          )
          `shouldSatisfy` (\source -> "let m_e_45_left =" `isInfixOf` source && "let m_e_95_left =" `isInfixOf` source)
      it "writes a function for every rule of morphing" $
        fromRight "" (emitted [] [] [] Y.morphingRules [] [])
          `shouldSatisfy` ( \source ->
                              all (\rule -> ("-- The morphing rule '" ++ rule.name ++ "'.") `isInfixOf` source) Y.morphingRules
                          )
      it "writes a function for every rule of dataization" $
        fromRight "" (emitted [] [] [] [] Y.dataizationRules [])
          `shouldSatisfy` ( \source ->
                              all
                                (\rule -> ("-- The dataization rule '" ++ rule.name ++ "'.") `isInfixOf` source)
                                Y.dataizationRules
                          )
    inferenceSteps = do
      it "hands the engine every rule of morphing it compiled" $
        fromRight
          ""
          (emitted [] [] [] [Y.MorphRule "qp" Nothing ExXi (ExMeta "e1") ExTermination Nothing []] [] [])
          `shouldSatisfy` ("morphings = [(\"qp\", In.direct morphingQp)]" `isInfixOf`)
      it "labels the step of a morphing rule with its judgment" $
        fromRight
          ""
          ( emitted
              []
              []
              []
              [ Y.MorphRule
                  "vb"
                  Nothing
                  ExXi
                  (ExMeta "e1")
                  (ExMeta "n7")
                  Nothing
                  [Y.Premise "n7" (Y.OpMorph ExTermination (ExMeta "e1"))]
              ]
              []
              []
          )
          `shouldSatisfy` ("In.Onward (In.Taken (D.Morphing, \"vb\")) ExTermination universe" `isInfixOf`)
      it "hands the answer of a premise to what the rule builds of it" $
        fromRight
          ""
          ( emitted
              []
              []
              []
              [ Y.MorphRule
                  "hn"
                  Nothing
                  ExXi
                  (ExMeta "e1")
                  (ExMeta "n3")
                  Nothing
                  [ Y.Premise "n2" (Y.OpMorph ExRoot (ExMeta "e1"))
                  , Y.Premise "n3" (Y.OpMorph (ExDispatch (ExMeta "n2") (AtLabel "rq")) (ExMeta "e1"))
                  ]
              ]
              []
              []
          )
          `shouldSatisfy` ( "In.Morphs ExRoot universe (\\n2 -> pure (In.Concludes (In.Onward (In.Taken (D.Morphing, \"hn\")) (ExDispatch n2 (AtLabel (T.pack \"rq\"))) universe)))"
                              `isInfixOf`
                          )
      it "answers with the data a dataization rule finds" $
        fromRight
          ""
          ( emitted
              []
              []
              []
              []
              [ Y.DataizeRule
                  "dz"
                  Nothing
                  (ExFormation [BiDelta (BtMeta "d1")])
                  (ExMeta "e1")
                  (BtMeta "d1")
                  Nothing
                  []
              ]
              []
          )
          `shouldSatisfy` ("In.Concludes (In.Answered (D.Dataization, \"dz\") x4)" `isInfixOf`)
    metaMatching = do
      it "compares a meta met twice in the pattern" $
        fromRight
          ""
          ( emitted
              []
              [ Y.Rule
                  "tw"
                  Nothing
                  Nothing
                  (ExApplication (ExMeta "e1") (ArTau (AtLabel "g") (ExMeta "e1")))
                  ExRoot
                  Nothing
                  Nothing
                  Nothing
              ]
              []
              []
              []
              []
          )
          `shouldSatisfy` ("x1 == x3" `isInfixOf`)
      it "asks a normal form of a '𝑛' meta the way the matcher does" $
        fromRight
          ""
          ( emitted
              []
              [ Y.Rule "nh" Nothing Nothing (ExDispatch (ExMeta "n4") (AtLabel "wq")) ExRoot Nothing Nothing Nothing
              ]
              []
              []
              []
              []
          )
          `shouldSatisfy` ("Ru.normalHeld normal x1" `isInfixOf`)
      it "asks the condition 'nf' the way the matcher does" $
        fromRight
          ""
          ( emitted
              []
              [ Y.Rule
                  "nc"
                  Nothing
                  Nothing
                  (ExDispatch (ExMeta "e3") (AtLabel "jb"))
                  ExRoot
                  (Just (Y.NF (ExMeta "e3")))
                  Nothing
                  Nothing
              ]
              []
              []
              []
              []
          )
          `shouldSatisfy` ("Ru.normalHeld normal x1" `isInfixOf`)
      it "tells a normal form with no test of a normal form inside it" $
        fromRight
          ""
          (emitted Y.normalizationRules [] Y.contextualizationRules Y.morphingRules Y.dataizationRules current)
          `shouldSatisfy` ("nf = Ru.normalWith (not . null . matchingBy (const True) Nothing)" `isInfixOf`)
    formationRewrites =
      it "compiles a rule rewriting a formation into a formation, when it has a 'when' condition" $
        fromRight
          ""
          ( emitted
              []
              [ Y.Rule
                  "fw"
                  Nothing
                  Nothing
                  (ExFormation [BiMeta "B1", BiVoid (AtLabel "x")])
                  (ExFormation [BiMeta "B1", BiVoid (AtLabel "y")])
                  (Just (Y.In [AtLabel "z"] [BiMeta "B1"]))
                  Nothing
                  Nothing
              ]
              []
              []
              []
              []
          )
          `shouldSatisfy` ("stepFw ::" `isInfixOf`)

invalidInferenceRules :: Spec
invalidInferenceRules = do
  describe "emitted refuses a rule of morphing" $ do
    it "whose conclusion no 'morph' produces" $
      emitted
        []
        []
        []
        [ Y.MorphRule
            "hq"
            Nothing
            ExXi
            (ExMeta "e1")
            (ExMeta "n2")
            Nothing
            [Y.Premise "n2" (Y.OpNormalize ExXi)]
        ]
        []
        []
        `shouldBe` Left "The morphing rule 'hq' cannot be compiled, since it concludes with no 'morph' premise"
    it "running a 'normalize' beside its spine" $
      emitted
        []
        []
        []
        [ Y.MorphRule
            "gd"
            Nothing
            ExXi
            (ExMeta "e1")
            (ExMeta "n3")
            Nothing
            [Y.Premise "n2" (Y.OpNormalize ExXi), Y.Premise "n3" (Y.OpMorph ExTermination (ExMeta "e1"))]
        ]
        []
        []
        `shouldBe` Left
          "The morphing rule 'gd' cannot be compiled, since its premise 'n2' runs beside the spine, which only a 'morph', an 'evaluate' or a 'contextualize' can"
    it "whose premise binds a meta its pattern bound" $
      emitted
        []
        []
        []
        [ Y.MorphRule
            "bb"
            Nothing
            (ExMeta "n2")
            (ExMeta "e1")
            (ExMeta "n3")
            Nothing
            [ Y.Premise "n2" (Y.OpMorph ExXi (ExMeta "e1"))
            , Y.Premise "n3" (Y.OpMorph (ExMeta "n2") (ExMeta "e1"))
            ]
        ]
        []
        []
        `shouldBe` Left "The morphing rule 'bb' cannot be compiled, since its premise 'n2' binds a meta bound already"
  describe "emitted refuses a rule of dataization" $
    it "whose data no 'dataize' produces" $
      emitted
        []
        []
        []
        []
        [ Y.DataizeRule
            "jr"
            Nothing
            ExXi
            (ExMeta "e1")
            (BtMeta "d2")
            Nothing
            [Y.Premise "d2" (Y.OpNormalize ExXi)]
        ]
        []
        `shouldBe` Left "The dataization rule 'jr' cannot be compiled, since it concludes with no 'dataize' premise"

invalidRewrites :: Spec
invalidRewrites =
  describe "emitted refuses" $
    forM_
      [
        ( "a rule with a 'having' condition"
        , Y.Rule "hv" Nothing Nothing ExXi ExRoot Nothing Nothing (Just (Y.NF (ExMeta "e1")))
        , "The rule 'hv' cannot be compiled, since it has a 'having' condition"
        )
      ,
        ( "a rule holding two binding metas in one formation of its pattern"
        , Y.Rule
            "fs"
            Nothing
            Nothing
            (ExFormation [BiMeta "B1", BiVoid (AtLabel "x"), BiMeta "B2"])
            (ExFormation [BiMeta "B1", BiVoid (AtLabel "y"), BiMeta "B2"])
            Nothing
            Nothing
            Nothing
        , "The rule 'fs' cannot be compiled, since its pattern holds a formation with two binding metas, which match bindings in no single way"
        )
      ,
        ( "a function of 'where' other than 'contextualize' and 'named'"
        , Y.Rule
            "rw"
            Nothing
            Nothing
            ExXi
            (ExMeta "e1")
            Nothing
            (Just [Y.Extra (Y.ArgExpression (ExMeta "e1")) "random-tau" []])
            Nothing
        , "The rule 'rw' cannot be compiled, since its 'where' calls the function 'random-tau', which only 'contextualize' and 'named' can be"
        )
      ,
        ( "a condition 'matches'"
        , Y.Rule
            "mt"
            Nothing
            Nothing
            (ExMeta "e1")
            ExRoot
            (Just (Y.Matches "^a$" (ExMeta "e1")))
            Nothing
            Nothing
        , "The rule 'mt' cannot be compiled, since its condition 'matches' needs a run of dataization"
        )
      ,
        ( "a condition 'part-of'"
        , Y.Rule
            "po"
            Nothing
            Nothing
            (ExMeta "e1")
            ExRoot
            (Just (Y.PartOf (ExMeta "e1") (BiMeta "B1")))
            Nothing
            Nothing
        , "The rule 'po' cannot be compiled, since its condition 'part-of' is not compiled yet"
        )
      ,
        ( "a normal form asked of a term that is no meta"
        , Y.Rule "nx" Nothing Nothing (ExMeta "e1") ExRoot (Just (Y.NF ExXi)) Nothing Nothing
        , "The rule 'nx' cannot be compiled, since its condition asks about a term that is no meta"
        )
      ,
        ( "a result naming a meta the pattern does not bind"
        , Y.Rule "ub" Nothing Nothing ExXi (ExMeta "e7") Nothing Nothing Nothing
        , "The rule 'ub' cannot be compiled, since its result names a meta its pattern does not bind"
        )
      ,
        ( "a pattern holding a fresh symbol"
        , Y.Rule
            "fr"
            Nothing
            Nothing
            (ExFormation [BiLambda (FnFresh (Slot "S" 3))])
            ExRoot
            Nothing
            Nothing
            Nothing
        , "The rule 'fr' cannot be compiled, since its pattern asks for a fresh symbol"
        )
      ]
      ( \(desc, rule, reason) ->
          it desc (emitted [] [rule] [] [] [] [] `shouldBe` Left reason)
      )
