{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module LaTeXSpec where

import AST
  ( Attribute (AtLabel, AtMeta, AtPhi, AtRho)
  , Binding (BiDelta, BiLambda, BiMeta, BiTau, BiVoid)
  , Bytes (BtMeta, BtOne)
  , Expression (ExDispatch, ExFormation, ExMeta, ExPhiAgain, ExPhiMeet, ExRoot)
  , Function (FnMeta, FnSymbol)
  )
import Control.Monad (forM_)
import Data.Aeson (FromJSON)
import Data.List (intercalate)
import Data.Text qualified as T
import Data.Yaml qualified as Yaml
import Deps (Judgment (..))
import Files (allPathsIn)
import Fixtures (explainPack)
import GHC.Generics (Generic)
import LaTeX
  ( LatexContext (..)
  , conditionToLatex
  , defaultLatexContext
  , explainContextualizeRules
  , explainDataizeRules
  , explainMorphRules
  , explainRules
  , expressionToLaTeX
  , meetInExpression
  , meetInExpressions
  , rewrittensToLatex
  )
import Lining (LineFormat (MULTILINE))
import Parser (Form (MONOFORM), parseExpressionThrows, parseExpressionThrows')
import System.FilePath (makeRelative, (<.>), (</>))
import Test.Hspec (Spec, describe, expectationFailure, it, runIO, shouldBe, shouldContain)
import Yaml qualified as Y

data LatexPack = LatexPack
  { expression :: String
  , result :: String
  }
  deriving (Generic, Show, FromJSON)

latexPack :: FilePath -> IO LatexPack
latexPack = Yaml.decodeFileThrow

spec :: Spec
spec = do
  printedExamples
  formationConditions
  rewriteSequences
  expressionMatches
  rewriteExplanations
  inferenceExplanations
  singleUseMetas

printedExamples :: Spec
printedExamples = do
  describe "LaTeX printing packs" $ do
    let resources = "test-resources/latex-packs"
    packs <- runIO (allPathsIn resources)
    forM_
      packs
      ( \pth -> it (makeRelative resources pth) $ do
          pack <- latexPack pth
          parsed <- parseExpressionThrows' MONOFORM (expression pack)
          expressionToLaTeX parsed defaultLatexContext `shouldBe` result pack
      )

  describe "explain packs" $
    forM_
      ( map (\rule -> ("normalize", rule.name, explainRules [rule])) Y.normalizationRules
          <> map (\rule -> ("morphing", rule.name, explainMorphRules [rule])) Y.morphingRules
          <> map (\rule -> ("dataization", rule.name, explainDataizeRules [rule])) Y.dataizationRules
          <> map
            (\rule -> ("contextualization", rule.name, explainContextualizeRules [rule]))
            Y.contextualizationRules
      )
      ( \(judgment, rule, explained) -> it (judgment </> rule) $ do
          latex <- explainPack ("test-resources" </> "explain-packs" </> judgment </> rule <.> "yaml")
          explained `shouldBe` latex
      )

  describe "meet expression in expression" $
    forM_
      [ ("Q.x.y", "Q.x.y", "[[ x -> Q.x.y ]]", ["Q.x.y"])
      , ("Q.x.y twice", "Q.x.y", "[[ x -> Q.x.y, y -> Q.x.y.z ]]", ["Q.x.y", "Q.x.y"])
      ,
        ( "Q.x.y.z.a and Q.x.y"
        , "Q.x.y.z.a"
        , "[[ x -> Q.x.y, y -> Q.x.y.z ]]"
        , ["Q.x.y.z", "Q.x.y", "Q.x.y"]
        )
      , ("Ignore data objects", "[[ x -> \"foo\" ]]", "Q.x( y -> \"foo\" )", [])
      , ("Not found [[ t -> 42 ]]", "⟦ ex ↦ ⟦ x ↦ ⟦ t ↦ 42 ⟧.t ⟧.x ⟧", "⟦ ex ↦ ⟦ x ↦ 42 ⟧.x ⟧", [])
      , ("Missed [[ t -> 42 ]]", "⟦ ex ↦ ⟦ x ↦ ⟦ t ↦ 42 ⟧.t ⟧.x ⟧", "⟦ ex ↦ 42 ⟧", [])
      ]
      ( \(desc, first, second, exprs) -> it desc $ do
          ptn <- parseExpressionThrows first
          tgt <- parseExpressionThrows second
          res <- traverse parseExpressionThrows exprs
          meetInExpression ptn 4 tgt `shouldBe` res
      )

  describe "meets several sub-expressions in a single step" $
    it "factors every recurring sub-expression, not only one" $ do
      let step :: String -> String
          step lastAttr = "[[ r -> [[ p -> Q.a ]], s -> [[ q -> Q.b ]], tag -> Q." <> lastAttr <> " ]]"
      exprs <- traverse parseExpressionThrows [step "one", step "two", step "three"]
      let ctx = defaultLatexContext{_compress = True, _meetLength = 6, _meetPopularity = 1}
      case meetInExpressions exprs ctx of
        (firstStep : _) -> T.count "ExPhiMeet" (T.pack (show firstStep)) `shouldBe` 2
        [] -> expectationFailure "meetInExpressions returned no expressions"

  describe "indents wrapped continuation steps in a --sequence (#981)"
    $ it
      "nests a wrapped step's members below its two-space arrow line and aligns the closing bracket with it, rather than laying the step out from column 0"
    $ do
      start <- parseExpressionThrows "[[ x -> Q.y ]]"
      wrapped <- parseExpressionThrows "[[ a -> Q.b, c -> Q.d ]]"
      let ctx = defaultLatexContext{_line = MULTILINE, _margin = 20}
      latex <-
        rewrittensToLatex
          ([(start, Just (Normalization, "first")), (wrapped, Just (Normalization, "second"))], False)
          ctx
      latex
        `shouldContain` intercalate
          "\n"
          [ "  \\phiNormalize [["
          , "    |a| -> Q . |b|,"
          , "    |c| -> Q . |d|"
          , "  ]] \\phiNormalize[\\nameref{r:second}]"
          ]

formationConditions :: Spec
formationConditions =
  describe "renders the 'formation' condition" $
    forM_
      [ ("formation", Y.IsFormation (ExMeta "n"), "{ \\phinoIsFormation{ n } }")
      , ("not formation", Y.Not (Y.IsFormation (ExMeta "n")), "{ \\phinoNotFormation{ n } }")
      , ("empty (And [])", Y.And [], "{ }")
      , ("empty (Or [])", Y.Or [], "{ }")
      , ("normal form", Y.NF (ExMeta "n"), "{ \\isnormal{ n } }")
      , ("matches", Y.Matches "abc" (ExMeta "n"), "{ matches\\lparen abc, n \\rparen }")
      ,
        ( "matches with a regex LaTeX would read"
        , Y.Matches "^a_b$" (ExMeta "n")
        , "{ matches\\lparen \\char94{}a\\char95{}b\\char36{}, n \\rparen }"
        )
      ,
        ( "part-of"
        , Y.PartOf (ExMeta "n") (BiVoid AtRho)
        , "{ part-of\\lparen n, \\phiTerminal{\\rho} -> ? \\rparen }"
        )
      , ("compare equal", Y.Eq (Y.CmpAttr AtRho) (Y.CmpAttr AtPhi), "{ \\phiTerminal{\\rho} = @ }")
      , ("compare greater", Y.Gt (Y.CmpNum (Y.Literal 3)) (Y.CmpNum (Y.Literal 4)), "{ 3 > 4 }")
      , ("not normal form", Y.Not (Y.NF (ExMeta "n")), "{ not\\lparen \\isnormal{ n } \\rparen }")
      ,
        ( "disjoint"
        , Y.Disjoint [AtRho] [BiVoid AtRho]
        , "{ [ \\phiTerminal{\\rho} ] \\cap \\phiTerminal{\\rho} -> ? = \\emptyset }"
        )
      , ("absolute", Y.Absolute (ExMeta "n"), "{ \\phinoAbsolute{ n } }")
      ]
      (\(desc, cond, expected) -> it desc (conditionToLatex (Just cond) `shouldBe` expected))

rewriteSequences :: Spec
rewriteSequences = do
  describe "expressionToLaTeX" $ do
    forM_
      [
        ( "renders '\\phiquation*' (unnumbered) when '_nonumber' is set"
        , \ctx -> ctx{_nonumber = True}
        , "\\begin{phiquation*}\nQ . |y| : |x|{.}\n\\end{phiquation*}"
        )
      ,
        ( "renders a '\\label{}' when '_label' is set"
        , \ctx -> ctx{_label = Just "eq:one"}
        , "\\begin{phiquation}\n\\label{eq:one}\nQ . |y| : |x|{.}\n\\end{phiquation}"
        )
      ,
        ( "renders a '\\phiExpression{}' prefix when '_expression' is set"
        , \ctx -> ctx{_expression = Just "e"}
        , "\\begin{phiquation}\n\\phiExpression{e} Q . |y| : |x|{.}\n\\end{phiquation}"
        )
      ]
      ( \(desc, adjustContext, expected) -> it desc $ do
          expr <- parseExpressionThrows "[[ x -> Q.y ]]"
          expressionToLaTeX expr (adjustContext defaultLatexContext) `shouldBe` expected
      )

    it "renders a non-finite double as a piped dispatch off the root" $ do
      nan <-
        parseExpressionThrows "[[ x -> Q.number(@ -> Q.bytes(@ -> [[ D> 7F-F8-00-00-00-00-00-00 ]])) ]]"
      expressionToLaTeX nan defaultLatexContext
        `shouldBe` "\\begin{phiquation}\nQ . |nan| : |x|{.}\n\\end{phiquation}"

    it "renders a bytes meta with the '\\delta' head" $ do
      bts <- parseExpressionThrows "[[ D> !d7 ]]"
      expressionToLaTeX bts defaultLatexContext
        `shouldBe` "\\begin{phiquation}\n\\delta_7 : D{.}\n\\end{phiquation}"

    it "renders a two-digit index of a meta as a whole subscript" $ do
      metas <- parseExpressionThrows "[[ !B12, !B3, x -> !e10 ]]"
      expressionToLaTeX metas defaultLatexContext
        `shouldBe` "\\begin{phiquation}\n[[ B_{12}, B_3, |x| -> e_{10} ]]{.}\n\\end{phiquation}"

    it "renders a three-digit index of a meta as a whole subscript" $ do
      meta <- parseExpressionThrows "[[ x -> !e174 ]]"
      expressionToLaTeX meta defaultLatexContext
        `shouldBe` "\\begin{phiquation}\ne_{174} : |x|{.}\n\\end{phiquation}"

    it "escapes a Greek letter in an attribute supplied by the AST" $
      expressionToLaTeX (ExFormation [BiTau (AtLabel "nameφ") ExRoot]) defaultLatexContext
        `shouldBe` "\\begin{phiquation}\nQ : |name[U+03C6]|{.}\n\\end{phiquation}"

    it "escapes punctuation in an attribute supplied by the AST" $ do
      let weird = ExFormation [BiTau (AtLabel "a@b^c_$") ExRoot]
      expressionToLaTeX weird defaultLatexContext
        `shouldBe` "\\begin{phiquation}\nQ : |a\\char64{}b\\char94{}c\\char95{}\\char36{}|{.}\n\\end{phiquation}"

    forM_
      [
        ( "renders a \\phinoMeet{} marker with its prefix"
        , ExPhiMeet (Just "pfx") 2
        , "\\begin{phiquation}\n\\phinoMeet{pfx:2}{ Q . |y| }{.}\n\\end{phiquation}"
        )
      ,
        ( "renders a \\phinoAgain{} marker without a prefix"
        , ExPhiAgain Nothing 3
        , "\\begin{phiquation}\n\\phinoAgain{3}{.}\n\\end{phiquation}"
        )
      ]
      ( \(desc, wrapInner, expected) -> it desc $ do
          inner <- parseExpressionThrows "Q.y"
          expressionToLaTeX (wrapInner inner) defaultLatexContext `shouldBe` expected
      )

  describe "rewrittensToLatex" $ do
    sequenceArrows
    focusedSteps
    compressedSequences
  where
    sequenceArrows = do
      it "trails a chain that ran out before its first step off with the arrow of normalization" $ do
        step1 <- parseExpressionThrows "[[ x -> Q.y ]]"
        latex <- rewrittensToLatex ([(step1, Nothing)], True) defaultLatexContext
        latex
          `shouldBe` "\\begin{phiquation}\nQ . |y| : |x| \\phiNormalize\n  \\phiNormalize \\dots\n\\end{phiquation}"

      it "trails a chain that ran out of steps off with the arrow of its last step" $ do
        first <- parseExpressionThrows "[[ k -> Q.m ]]"
        second <- parseExpressionThrows "[[ k -> Q.w ]]"
        latex <-
          rewrittensToLatex ([(first, Just (Morphing, "mphi")), (second, Nothing)], True) defaultLatexContext
        latex
          `shouldBe` intercalate
            "\n"
            [ "\\begin{phiquation}"
            , "Q . |m| : |k| \\phiMorph[\\nameref{r:mphi}]"
            , "  \\phiMorph Q . |w| : |k| \\phiMorph"
            , "  \\phiMorph \\dots"
            , "\\end{phiquation}"
            ]

      forM_
        [ (Normalization, "\\phiNormalize", "[\\nameref{r:tv}]")
        , (Morphing, "\\phiMorph", "[\\nameref{r:tv}]")
        , (Dataization, "\\phiDataize", "[\\nameref{r:tv}]")
        , (Evaluation, "\\phiEvaluate", "")
        , (Contextualization, "\\phiContextualize", "")
        ]
        ( \(judgment, arrow, reference) ->
            it
              ( "ends a step taken by "
                  ++ show judgment
                  ++ " with "
                  ++ arrow
                  ++ reference
                  ++ " and opens the next one with "
                  ++ arrow
              )
              $ do
                first <- parseExpressionThrows "[[ q -> Q.f ]]"
                second <- parseExpressionThrows "[[ q -> Q.j ]]"
                latex <-
                  rewrittensToLatex ([(first, Just (judgment, "tv")), (second, Nothing)], False) defaultLatexContext
                latex
                  `shouldBe` intercalate
                    "\n"
                    [ "\\begin{phiquation}"
                    , "Q . |f| : |q| " ++ arrow ++ reference
                    , "  " ++ arrow ++ " Q . |j| : |q|{.}"
                    , "\\end{phiquation}"
                    ]
        )

      it "opens every step with the arrow of the judgment that took the step before it" $ do
        first <- parseExpressionThrows "[[ u -> Q.g ]]"
        second <- parseExpressionThrows "[[ u -> Q.h ]]"
        third <- parseExpressionThrows "[[ D> 07- ]]"
        latex <-
          rewrittensToLatex
            ( [(first, Just (Normalization, "copy")), (second, Just (Dataization, "box")), (third, Nothing)]
            , False
            )
            defaultLatexContext
        latex
          `shouldBe` intercalate
            "\n"
            [ "\\begin{phiquation}"
            , "Q . |g| : |u| \\phiNormalize[\\nameref{r:copy}]"
            , "  \\phiNormalize Q . |h| : |u| \\phiDataize[\\nameref{r:box}]"
            , "  \\phiDataize |07-| : D{.}"
            , "\\end{phiquation}"
            ]
    focusedSteps = do
      it "renders a 'where' function with a hyphen as a valid macro" $ do
        ptn <- parseExpressionThrows "Q.x"
        explainRules
          [ Y.Rule
              "rt"
              Nothing
              Nothing
              ptn
              ptn
              Nothing
              (Just [Y.Extra (Y.ArgAttribute (AtMeta "t1")) "random-tau" []])
              Nothing
          ]
          `shouldContain` "\\randomTau{"

      forM_
        [ ("my_rule%1", "--hex-6d-79-5f-72-75-6c-65-25-31")
        , ("my rule x", "--hex-6d-79-20-72-75-6c-65-20-78")
        , ("a.b", "--hex-61-2e-62")
        , ("a?", "--hex-61-3f")
        , ("a,b", "--hex-61-2c-62")
        , ("a(1)", "--hex-61-28-31-29")
        , ("a-b:a/b+c", "a-b:a/b+c")
        , ("café", "--hex-63-61-66-e9")
        , ("a_", "--hex-61-5f")
        , ("--hex-61-5f", "--hex-2d-2d-68-65-78-2d-36-31-2d-35-66")
        ]
        ( \(name, key) -> it ("writes an expandable reference key for " ++ name) $ do
            step1 <- parseExpressionThrows "[[ x -> Q.y ]]"
            step2 <- parseExpressionThrows "[[ x -> Q.z ]]"
            latex <-
              rewrittensToLatex
                ([(step1, Nothing), (step2, Just (Normalization, name))], False)
                defaultLatexContext
            latex `shouldContain` ("\\nameref{r:" ++ key ++ "}")
        )

      it "escapes the name of the rule it explains" $ do
        ptn <- parseExpressionThrows "Q.x"
        explainRules [Y.Rule "my_rule%1" Nothing Nothing ptn ptn Nothing Nothing Nothing]
          `shouldContain` "\\phinoNormalizationRule{my\\char95{}rule\\char37{}1}"

      it "prefixes each step with a '% === Step' header when '_headers' is set" $ do
        step1 <- parseExpressionThrows "[[ x -> Q.y ]]"
        step2 <- parseExpressionThrows "[[ x -> Q.z ]]"
        latex <-
          rewrittensToLatex
            ([(step1, Nothing), (step2, Just (Normalization, "myrule"))], False)
            defaultLatexContext{_headers = True}
        latex
          `shouldBe` intercalate
            "\n"
            [ "\\begin{phiquation}"
            , "% === Step #1"
            , "Q . |y| : |x|"
            , "% === Step #2, Rule '?', 7t -> 7t"
            , "  \\phiNormalize Q . |z| : |x| \\phiNormalize[\\nameref{r:myrule}]{.}"
            , "\\end{phiquation}"
            ]

      it "locates the focused sub-expression at every step" $ do
        step1 <- parseExpressionThrows "[[ x -> Q.aaa.bbb.ccc.ddd ]]"
        step2 <- parseExpressionThrows "[[ x -> Q.aaa.bbb.ccc.ddd.eee ]]"
        focus <- parseExpressionThrows "Q.x"
        latex <-
          rewrittensToLatex
            ([(step1, Nothing), (step2, Just (Normalization, "r"))], False)
            defaultLatexContext{_focus = focus}
        latex
          `shouldBe` intercalate
            "\n"
            [ "\\begin{phiquation}"
            , "Q . |aaa| . |bbb| . |ccc| . |ddd|"
            , "  \\phiNormalize Q . |aaa| . |bbb| . |ccc| . |ddd| . |eee| \\phiNormalize[\\nameref{r:r}]{.}"
            , "\\end{phiquation}"
            ]
    compressedSequences = do
      it "compresses and canonizes a --sequence of full expressions above the default meet threshold" $ do
        step1 <- parseExpressionThrows "[[ x -> Q.a.b.c.d ]]"
        step2 <- parseExpressionThrows "[[ y -> Q.a.b.c.d ]]"
        step3 <- parseExpressionThrows "[[ z -> Q.a.b.c.d ]]"
        latex <-
          rewrittensToLatex
            ( [(step1, Nothing), (step2, Just (Normalization, "r1")), (step3, Just (Normalization, "r2"))]
            , False
            )
            defaultLatexContext{_compress = True, _canonize = True}
        latex
          `shouldBe` intercalate
            "\n"
            [ "\\begin{phiquation}"
            , "\\phinoMeet{1}{ Q . |a| . |b| . |c| . |d| } : |x|"
            , "  \\phiNormalize \\phinoAgain{1} : |y| \\phiNormalize[\\nameref{r:r1}]"
            , "  \\phiNormalize \\phinoAgain{1} : |z| \\phiNormalize[\\nameref{r:r2}]{.}"
            , "\\end{phiquation}"
            ]

      it "keeps the name of a function across the focused steps of a --sequence under --canonize" $ do
        focus <- parseExpressionThrows "Q.a"
        step1 <- parseExpressionThrows "[[ a -> [[ x -> [[ L> Fa ]], y -> [[ L> Fb ]] ]] ]]"
        step2 <- parseExpressionThrows "[[ a -> [[ y -> [[ L> Fb ]] ]] ]]"
        latex <-
          rewrittensToLatex
            ([(step1, Nothing), (step2, Just (Normalization, "drop"))], False)
            defaultLatexContext{_focus = focus, _canonize = True}
        latex
          `shouldBe` intercalate
            "\n"
            [ "\\begin{phiquation}"
            , "[[ |x| -> |Fn1| : L, |y| -> |Fn2| : L ]]"
            , "  \\phiNormalize |Fn2| : L : |y| \\phiNormalize[\\nameref{r:drop}]{.}"
            , "\\end{phiquation}"
            ]

      it
        "compresses and canonizes a --sequence of focused sub-expressions above the default meet threshold"
        $ do
          focus <- parseExpressionThrows "Q.x"
          step1 <- parseExpressionThrows "[[ x -> [[ w -> Q.a.b.c.d ]] ]]"
          step2 <- parseExpressionThrows "[[ x -> [[ w -> Q.a.b.c.d ]] ]]"
          step3 <- parseExpressionThrows "[[ x -> [[ w -> Q.a.b.c.d ]] ]]"
          latex <-
            rewrittensToLatex
              ( [(step1, Nothing), (step2, Just (Normalization, "r1")), (step3, Just (Normalization, "r2"))]
              , False
              )
              defaultLatexContext{_focus = focus, _compress = True, _canonize = True}
          latex
            `shouldBe` intercalate
              "\n"
              [ "\\begin{phiquation}"
              , "\\phinoMeet{1}{ Q . |a| . |b| . |c| . |d| : |w| }"
              , "  \\phiNormalize \\phinoAgain{1} \\phiNormalize[\\nameref{r:r1}]"
              , "  \\phiNormalize \\phinoAgain{1} \\phiNormalize[\\nameref{r:r2}]{.}"
              , "\\end{phiquation}"
              ]

expressionMatches :: Spec
expressionMatches =
  describe "meetInExpressions" $ do
    it "returns an empty list for an empty sequence" $
      meetInExpressions [] defaultLatexContext `shouldBe` []

    it "finds a meet using the default meet length and popularity, without overriding them" $ do
      step1 <- parseExpressionThrows "[[ x -> Q.a.b.c.d ]]"
      step2 <- parseExpressionThrows "[[ y -> Q.a.b.c.d ]]"
      step3 <- parseExpressionThrows "[[ z -> Q.a.b.c.d ]]"
      let compressed = meetInExpressions [step1, step2, step3] defaultLatexContext{_compress = True}
      length compressed `shouldBe` 3
      case compressed of
        (firstStep : _) -> T.count "ExPhiMeet" (T.pack (show firstStep)) `shouldBe` 1
        [] -> expectationFailure "meetInExpressions returned no expressions"

rewriteExplanations :: Spec
rewriteExplanations =
  describe "explainRules" $
    forM_
      [
        ( "renders a rule's label, combined 'when'/'having' condition and 'where' extras"
        , Y.Rule
            { name = "myrule"
            , label = Just "disp"
            , description = Nothing
            , pattern = ExMeta "n"
            , result = ExMeta "n"
            , when = Just (Y.NF (ExMeta "n"))
            , having = Just (Y.IsFormation (ExMeta "n"))
            , where_ =
                Just
                  [ Y.Extra
                      { meta = Y.ArgAttribute AtRho
                      , function = "foo"
                      , args = [Y.ArgExpression (ExMeta "n"), Y.ArgBinding (BiVoid AtRho), Y.ArgBytes (BtOne "01-02")]
                      }
                  , Y.Extra
                      { meta = Y.ArgAttribute AtPhi
                      , function = "bar"
                      , args = [Y.ArgExpression (ExMeta "n")]
                      }
                  ]
            }
        ,
          [ "\\phinoNormalizationRule[disp]{myrule}"
          , "{ n }"
          , "{ n }"
          , "{ \\isnormal{ n } \\phiText{and} \\phinoIsFormation{ n } }"
          , "{ \\phiTerminal{\\rho} \\coloneqq \\foo{ n, \\phiTerminal{\\rho} -> ?, 01-02- } \\phiText{and} @ \\coloneqq \\bar{ n } }"
          ]
        )
      ,
        ( "keeps the λ metas 𝑓 and 𝜎 lowercase"
        , Y.Rule
            { name = "lambdas"
            , label = Nothing
            , description = Nothing
            , pattern = ExFormation [BiMeta "B1", BiLambda (FnMeta "f"), BiMeta "B2"]
            , result = ExFormation [BiLambda (FnSymbol 1)]
            , when = Nothing
            , having = Nothing
            , where_ = Nothing
            }
        ,
          [ "\\phinoNormalizationRule{lambdas}"
          , "{ [[ B_1, L> f, B_2 ]] }"
          , "{ \\sigma_1 : L }"
          , "{ }"
          , "{ }"
          ]
        )
      ,
        ( "omits the label and the 'if'/'where' clauses when they are absent"
        , Y.Rule
            { name = "myrule2"
            , label = Nothing
            , description = Nothing
            , pattern = ExMeta "n"
            , result = ExMeta "n"
            , when = Nothing
            , having = Nothing
            , where_ = Nothing
            }
        ,
          [ "\\phinoNormalizationRule{myrule2}"
          , "{ n }"
          , "{ n }"
          , "{ }"
          , "{ }"
          ]
        )
      ,
        ( "keeps just the 'having' condition when 'when' is absent"
        , Y.Rule
            { name = "myrule3"
            , label = Nothing
            , description = Nothing
            , pattern = ExMeta "n"
            , result = ExMeta "n"
            , when = Nothing
            , having = Just (Y.IsFormation (ExMeta "n"))
            , where_ = Nothing
            }
        ,
          [ "\\phinoNormalizationRule{myrule3}"
          , "{ n }"
          , "{ n }"
          , "{ \\phinoIsFormation{ n } }"
          , "{ }"
          ]
        )
      ]
      ( \(desc, rule, expectedLines) -> it desc (explainRules [rule] `shouldBe` intercalate "\n  " expectedLines)
      )

inferenceExplanations :: Spec
inferenceExplanations = do
  describe "explainMorphRules"
    $ it
      "threads the state through every premise operation (morph, normalize, evaluate, contextualize, dataize)"
    $ do
      let rule =
            Y.MorphRule
              { name = "morph1"
              , label = Just "mlbl"
              , match = ExMeta "n"
              , ematch = ExMeta "e"
              , nresult = ExMeta "n1"
              , when = Just (Y.NF (ExMeta "n"))
              , premises =
                  [ Y.Premise{result = "n1", operation = Y.OpMorph (ExMeta "n") (ExMeta "e")}
                  , Y.Premise{result = "n2", operation = Y.OpNormalize (ExMeta "n1")}
                  , Y.Premise{result = "n3", operation = Y.OpEvaluate (ExMeta "n2") (ExMeta "e")}
                  , Y.Premise{result = "n4", operation = Y.OpContextualize (ExMeta "n3") (ExMeta "e")}
                  , Y.Premise{result = "n5", operation = Y.OpDataize (ExMeta "n4") (ExMeta "e")}
                  ]
              }
      explainMorphRules [rule]
        `shouldBe` intercalate
          "\n"
          [ "\\begin{phinoMorphingInference}"
          , "  \\phinoName{morph1}"
          , "  \\phinoLabel{mlbl}"
          , "  \\phinoCondition{ \\isnormal{ n } }"
          , "  \\phinoPremise{ \\phinoMorph{ n }{ e }{ s_1 }{ \\gamma }{ n_1 }{ s_2 } }"
          , "  \\phinoPremise{ \\phinoNormalize{ n_1 }{ n_2 } }"
          , "  \\phinoPremise{ \\phinoEvaluate{ n_2 }{ e }{ s_2 }{ \\gamma }{ n_3 }{ s_3 } }"
          , "  \\phinoPremise{ \\phinoContextualize{ n_3 }{ e }{ n_4 } }"
          , "  \\phinoPremise{ \\phinoDataize{ n_4 }{ e }{ s_3 }{ \\gamma }{ \\delta_5 }{ s_4 } }"
          , "  \\phinoConclusion{ \\phinoMorph{ n }{ e }{ s_1 }{ \\gamma }{ n_1 }{ s_4 } }"
          , "\\end{phinoMorphingInference}"
          ]

  describe "explainDataizeRules" $
    it "renders a bare 's' in the conclusion and omits an empty 'when' condition" $ do
      let rule =
            Y.DataizeRule
              { name = "dataize1"
              , label = Nothing
              , match = ExMeta "n"
              , ematch = ExMeta "e"
              , dresult = BtOne "05"
              , when = Just (Y.And [])
              , premises = []
              }
      explainDataizeRules [rule]
        `shouldBe` intercalate
          "\n"
          [ "\\begin{phinoDataizationInference}"
          , "  \\phinoName{dataize1}"
          , "  \\phinoConclusion{ \\phinoDataize{ n }{ e }{ s }{ \\gamma }{ |05-| }{ s } }"
          , "\\end{phinoDataizationInference}"
          ]

  describe "explainContextualizeRules" $
    it "renders a morph premise in the universe it names, not in a free 'e'" $ do
      let rule =
            Y.ContextualizeRule
              { name = "ctx1"
              , label = Nothing
              , match = ExMeta "n"
              , cmatch = ExMeta "c"
              , cresult = ExMeta "n1"
              , premises = [Y.Premise{result = "n1", operation = Y.OpMorph (ExMeta "n") ExRoot}]
              }
      explainContextualizeRules [rule]
        `shouldBe` intercalate
          "\n"
          [ "\\begin{phinoContextualizationInference}"
          , "  \\phinoName{ctx1}"
          , "  \\phinoPremise{ \\phinoMorph{ n }{ Q }{ s_1 }{ \\gamma }{ n_1 }{ s_2 } }"
          , "  \\phinoConclusion{ \\phinoContextualize{ n }{ e }{ n_1 } }"
          , "\\end{phinoContextualizationInference}"
          ]

singleUseMetas :: Spec
singleUseMetas =
  describe "bares the meta-variables a rule names just once" $ do
    it "keeps the index of a kind named twice and drops it from a kind named once" $ do
      let rule =
            Y.DataizeRule
              { name = "delta"
              , label = Just "\\Delta"
              , match = ExFormation [BiMeta "B1", BiDelta (BtMeta "d1"), BiMeta "B2"]
              , ematch = ExMeta "e1"
              , dresult = BtMeta "d1"
              , when = Nothing
              , premises = []
              }
      explainDataizeRules [rule]
        `shouldBe` intercalate
          "\n"
          [ "\\begin{phinoDataizationInference}"
          , "  \\phinoName{delta}"
          , "  \\phinoLabel{\\Delta}"
          , "  \\phinoConclusion{ \\phinoDataize{ [[ B_1, D> \\delta, B_2 ]] }{ e }{ s }{ \\gamma }{ \\delta }{ s } }"
          , "\\end{phinoDataizationInference}"
          ]

    it "bares a rule's condition the way it bares its pattern and result" $ do
      let rule =
            Y.Rule
              { name = "norm1"
              , label = Nothing
              , description = Nothing
              , pattern = ExDispatch (ExMeta "n1") (AtMeta "t1")
              , result = ExMeta "n1"
              , when = Just (Y.IsFormation (ExMeta "n1"))
              , having = Nothing
              , where_ = Nothing
              }
      explainRules [rule]
        `shouldBe` intercalate
          "\n  "
          [ "\\phinoNormalizationRule{norm1}"
          , "{ n . \\tau }"
          , "{ n }"
          , "{ \\phinoIsFormation{ n } }"
          , "{ }"
          ]

    it "bares the meta a premise names, while the state keeps its own index" $ do
      let rule =
            Y.MorphRule
              { name = "morph2"
              , label = Nothing
              , match = ExMeta "n1"
              , ematch = ExMeta "e1"
              , nresult = ExMeta "n1"
              , when = Nothing
              , premises = [Y.Premise{result = "d1", operation = Y.OpDataize (ExMeta "n1") (ExMeta "e1")}]
              }
      explainMorphRules [rule]
        `shouldBe` intercalate
          "\n"
          [ "\\begin{phinoMorphingInference}"
          , "  \\phinoName{morph2}"
          , "  \\phinoPremise{ \\phinoDataize{ n }{ e }{ s_1 }{ \\gamma }{ \\delta }{ s_2 } }"
          , "  \\phinoConclusion{ \\phinoMorph{ n }{ e }{ s_1 }{ \\gamma }{ n }{ s_2 } }"
          , "\\end{phinoMorphingInference}"
          ]
