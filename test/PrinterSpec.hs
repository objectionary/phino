{-# LANGUAGE OverloadedStrings #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module PrinterSpec where

import AST
import Bytes (numToBts)
import Control.Exception (evaluate)
import Control.Monad (forM_, unless)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Encoding (Encoding (..))
import Fixtures (frugal)
import Grown (Grown (..))
import Lining (LineFormat (..))
import Margin (defaultMargin)
import Matcher (Meta (Named), MetaValue (..), Subst (Subst))
import Parser (parseExpression)
import Printer
import Sugar (SugarType (..))
import Test.Hspec
  ( Spec
  , describe
  , expectationFailure
  , it
  , shouldBe
  , shouldContain
  , shouldNotContain
  , shouldReturn
  , shouldSatisfy
  )
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck (chooseInt, forAll)
import Yaml (ExtraArgument (..))

spec :: Spec
spec = do
  primitiveOutput
  voidFormations
  dataOutput
  compressedOutput
  defaultLayout
  hiddenRho
  nodeOutput
  substitutions
  substitutionMargins
  nestedRho
  formationSugar

primitiveOutput :: Spec
primitiveOutput = do
  describe "printExpression with ASCII singleline renders primitives" $
    forM_
      [ ("ξ renders as $", ExXi, "$")
      , ("Φ renders as Q", ExRoot, "Q")
      , ("⊥ renders as T", ExTermination, "T")
      , ("ρ void stays a formation of its own", ExFormation [BiVoid AtRho], "[[ ^ -> ? ]]")
      , ("φ void", ExFormation [BiVoid AtPhi], "?:@")
      , ("label void", ExFormation [BiVoid (AtLabel "名前")], "?:名前")
      , ("x to Φ", ExFormation [BiTau (AtLabel "x") ExRoot], "Q:x")
      , ("ρ to ⊥", ExFormation [BiTau AtRho ExTermination], "T:^")
      , ("empty delta", ExFormation [BiDelta BtEmpty], "--:D")
      , ("single byte", ExFormation [BiDelta (BtOne "1F")], "1F-:D")
      , ("multiple bytes", ExFormation [BiDelta (BtMany ["00", "01", "02"])], "00-01-02:D")
      , ("función lambda", ExFormation [BiLambda (Function "Función")], "Función:L")
      , ("クラス lambda", ExFormation [BiLambda (Function "クラス")], "クラス:L")
      , ("Φ.org", ExDispatch ExRoot (AtLabel "org"), "Q.org")
      , ("ξ.ρ as sugar", ExDispatch ExXi AtRho, "^")
      , ("ξ.φ as sugar", ExDispatch ExXi AtPhi, "@")
      ,
        ( "chained dispatch"
        , ExDispatch (ExDispatch ExRoot (AtLabel "org")) (AtLabel "éolang")
        , "Q.org.éolang"
        )
      ,
        ( "dispatch with app"
        , ExApplication (ExDispatch ExRoot (AtLabel "x")) (ArTau (AtLabel "y") ExXi)
        , "Q.x( y -> $ )"
        )
      ,
        ( "formation with app"
        , ExApplication (ExFormation []) (ArTau (AtLabel "kt") ExRoot)
        , "[[]]( kt -> Q )"
        )
      , ("meta expr", ExMeta "e", "!e")
      , ("meta binding", ExFormation [BiMeta "B"], "[[ !B ]]")
      , ("meta lambda", ExFormation [BiLambda (FnMeta "F")], "!F:L")
      , ("meta attr tau", ExFormation [BiTau (AtMeta "t") ExXi], "$:!t")
      ]
      ( \(desc, expr, expected) ->
          it desc (printExpression' expr (SWEET, ASCII, SINGLELINE, defaultMargin) `shouldBe` expected)
      )

  it "prints a formation of many named voids in linear time" $ do
    let voids = [BiVoid (AtLabel (T.pack ("a" ++ show i))) | i <- [1 .. 50000 :: Int]]
    printExpression'
      (ExFormation [BiTau (AtLabel "x") (ExFormation voids)])
      (SWEET, ASCII, SINGLELINE, defaultMargin)
      `shouldContain` "a50000"

voidFormations :: Spec
voidFormations = do
  describe "a nested formation of only voids" $ do
    let expr =
          ExFormation
            [ BiTau
                (AtLabel "outer")
                ( ExFormation
                    [BiTau (AtLabel "longLabel") (ExFormation [BiVoid (AtLabel "queen"), BiVoid (AtLabel "rook")])]
                )
            , BiVoid (AtLabel "tail")
            ]
    forM_
      [
        ( "wraps a salty body to the margin"
        , (SALTY, UNICODE, MULTILINE, 20)
        , "⟦\n  outer ↦ ⟦\n    longLabel ↦ ⟦\n      queen ↦ ∅,\n      rook ↦ ∅\n    ⟧\n  ⟧,\n  tail ↦ ∅\n⟧"
        )
      ,
        ( "fits a salty body on one line at a wider margin"
        , (SALTY, UNICODE, MULTILINE, 76)
        , "⟦ outer ↦ ⟦ longLabel ↦ ⟦ queen ↦ ∅, rook ↦ ∅ ⟧ ⟧, tail ↦ ∅ ⟧"
        )
      ,
        ( "keeps a salty body on one line in singleline output"
        , (SALTY, UNICODE, SINGLELINE, 20)
        , "⟦ outer ↦ ⟦ longLabel ↦ ⟦ queen ↦ ∅, rook ↦ ∅ ⟧ ⟧, tail ↦ ∅ ⟧"
        )
      ,
        ( "keeps the empty body tight in sweet output"
        , (SWEET, UNICODE, SINGLELINE, 20)
        , "⟦ outer ↦ ⟦ longLabel(queen, rook) ↦ ⟦⟧ ⟧, tail ↦ ∅ ⟧"
        )
      ]
      ( \(description, config, expected) -> it description $ do
          let actual = printExpression' expr config
          unless (actual == expected) $
            expectationFailure ("The formation did not render as " ++ show expected ++ ", got " ++ show actual)
      )

  describe "printExpression spells a term as it is read" $ do
    let given :: Expression -> Expression -> Expression
        given call part = ExApplication (ExApplication call (ArTau (AtLabel "зу") part)) (ArTau (AtLabel "ко") part)
        held :: Expression -> Expression
        held part = ExFormation [BiTau (AtLabel "зу") part, BiTau (AtLabel "ко") part]
    forM_
      [ ("a formation in a single line", held, SWEET, SINGLELINE)
      , ("a formation in many lines", held, SWEET, MULTILINE)
      , ("a sweet call in many lines", given (ExDispatch ExRoot (AtLabel "пар")), SWEET, MULTILINE)
      , ("a salty call in many lines", given (ExDispatch ExRoot (AtLabel "пар")), SALTY, MULTILINE)
      ]
      ( \(desc, grown, sugar, line) ->
          it ("starts " ++ desc ++ " that is never spelled to its end") $
            frugal
              200
              ( evaluate
                  ( length
                      ( take
                          60
                          (printExpression' (iterate grown (ExFormation []) !! 60) (sugar, UNICODE, line, defaultMargin))
                      )
                  )
              )
              `shouldReturn` 60
      )

  describe "printExpression with ASCII reads a bytes meta back" $
    forM_
      [("d1", "d1"), ("d_Z-9", "d_Z-9"), ("dbytes", "dbytes")]
      ( \(desc, name) ->
          it desc $ do
            let expr = ExFormation [BiDelta (BtMeta name), BiVoid AtRho]
            parseExpression (printExpression' expr (SWEET, ASCII, SINGLELINE, defaultMargin))
              `shouldBe` Right expr
      )

dataOutput :: Spec
dataOutput = do
  describe "printExpression writes data with meta bytes in full instead of crashing" $
    forM_
      [ ("a number, sweet", DataNumber (BtMeta "d1"), SWEET)
      , ("a number, salty", DataNumber (BtMeta "d1"), SALTY)
      , ("a string, sweet", DataString (BtMeta "d1"), SWEET)
      , ("a string, salty", DataString (BtMeta "d1"), SALTY)
      ]
      ( \(desc, expr, sugar) ->
          it desc (printExpression' expr (sugar, UNICODE, SINGLELINE, defaultMargin) `shouldContain` "𝛿1")
      )

  describe "printExpression with SWEET UNICODE renders the pretty function meta" $
    it "meta lambda becomes 𝑓" $
      printExpression' (ExFormation [BiLambda (FnMeta "F")]) (SWEET, UNICODE, SINGLELINE, defaultMargin)
        `shouldBe` "𝑓:λ"

  describe "printExpression names the non-finite doubles instead of spelling their bytes" $
    forM_
      [ ("NaN", BtMany ["7F", "F8", "00", "00", "00", "00", "00", "00"], "Q.nan", "Φ.nan")
      , ("positive infinity", BtMany ["7F", "F0", "00", "00", "00", "00", "00", "00"], "Q.pinf", "Φ.pinf")
      , ("negative infinity", BtMany ["FF", "F0", "00", "00", "00", "00", "00", "00"], "Q.ninf", "Φ.ninf")
      ]
      ( \(desc, bts, ascii, unicode) ->
          it desc $ do
            let expr = DataNumber bts
                printed = printExpression' expr (SWEET, ASCII, SINGLELINE, defaultMargin)
            printed `shouldBe` ascii
            printExpression' expr (SWEET, UNICODE, SINGLELINE, defaultMargin) `shouldBe` unicode
            parseExpression printed `shouldBe` Right expr
            let salty = printExpression' expr (SALTY, ASCII, SINGLELINE, defaultMargin)
            salty `shouldContain` "Q.number("
            salty `shouldContain` "Q.bytes("
            salty `shouldContain` printBytes bts
      )

  describe "printExpression writes a whole number as a double (#2133)" $
    prop "with a zero after the point" $
      forAll (chooseInt (-1000000, 1000000)) $ \whole ->
        printExpression'
          (DataNumber (numToBts (fromIntegral whole)))
          (SWEET, UNICODE, SINGLELINE, defaultMargin)
          `shouldBe` show whole ++ ".0"

  describe "printExpression keeps a non-finite double without a name in byte form" $
    forM_
      [ ("a NaN carrying a payload", BtMany ["7F", "F8", "00", "00", "00", "00", "00", "01"])
      , ("the negative quiet NaN", BtMany ["FF", "F8", "00", "00", "00", "00", "00", "00"])
      ]
      ( \(desc, bts) ->
          it desc $ do
            let expr = DataNumber bts
                printed = printExpression' expr (SWEET, ASCII, SINGLELINE, defaultMargin)
            printed `shouldContain` "number"
            printed `shouldContain` "bytes"
            parseExpression printed `shouldBe` Right expr
      )

  describe "printExpression keeps a number with fewer than eight bytes in byte form" $
    forM_
      [ ("one byte", BtOne "21")
      , ("three bytes", BtMany ["00", "01", "02"])
      ]
      ( \(desc, bts) ->
          it desc $ do
            let expr = DataNumber bts
                printed = printExpression' expr (SWEET, ASCII, SINGLELINE, defaultMargin)
            printed `shouldContain` "number"
            printed `shouldContain` "bytes"
            parseExpression printed `shouldBe` Right expr
      )

compressedOutput :: Spec
compressedOutput = do
  describe "printExpression keeps a string with a non-UTF-8 datum in byte form" $
    forM_
      [ ("a lone 0xFE", BtOne "FE")
      , ("a truncated surrogate sequence", BtMany ["F0", "90", "80", "41"])
      , ("a bare continuation byte", BtOne "A0")
      ]
      ( \(desc, bts) ->
          it desc $ do
            let expr = DataString bts
                printed = printExpression' expr (SWEET, ASCII, SINGLELINE, defaultMargin)
            printed `shouldContain` "string"
            printed `shouldContain` "bytes"
            parseExpression printed `shouldBe` Right expr
      )

  describe "printExpression binds a datum payload to φ in salty notation (#1142)" $
    it "names the bytes payload φ (the void the real bytes declares), not data" $ do
      let number =
            printExpression'
              (DataNumber (BtMany ["40", "45", "00", "00", "00", "00", "00", "00"]))
              (SALTY, UNICODE, SINGLELINE, defaultMargin)
          str =
            printExpression'
              (DataString (BtMany ["68", "69"]))
              (SALTY, UNICODE, SINGLELINE, defaultMargin)
      number `shouldContain` "φ ↦"
      number `shouldNotContain` "data ↦"
      str `shouldContain` "φ ↦"
      str `shouldNotContain` "data ↦"

  describe "printExpression binds a datum to the φ of number and string (#1155)" $
    it "names the outer literal argument φ (their only void), not as-bytes" $ do
      let number =
            printExpression'
              (DataNumber (BtMany ["40", "45", "00", "00", "00", "00", "00", "00"]))
              (SALTY, UNICODE, SINGLELINE, defaultMargin)
          str =
            printExpression'
              (DataString (BtMany ["68", "69"]))
              (SALTY, UNICODE, SINGLELINE, defaultMargin)
      number `shouldNotContain` "as-bytes"
      str `shouldNotContain` "as-bytes"

  it "keeps every line of a deep formation within --margin, counting indentation in columns" $
    case parseExpression "⟦ a ↦ ⟦ b ↦ ⟦ c ↦ ⟦ d ↦ ⟦ e ↦ ⟦ x ↦ ξ.yyyyyyyy, z ↦ ξ.w ⟧ ⟧ ⟧ ⟧ ⟧ ⟧" of
      Right deep ->
        maximum (map length (lines (printExpression' deep (SALTY, UNICODE, MULTILINE, 36))))
          `shouldSatisfy` (<= 36)
      Left err -> expectationFailure err

  describe "printExpression counts the width of :attr only on the last line of the asset" $ do
    let program name =
          either
            error
            id
            (parseExpression ("⟦ " ++ name ++ " ↦ Φ.f(a ↦ Φ.g(b ↦ Φ.cccccccc, d ↦ Φ.eeeeeeee)) ⟧"))
        long = replicate 30 'k'
        printed name = printExpression' (program name) (SWEET, UNICODE, MULTILINE, 48)
    it "splits the asset of a long name the same way as of a short one" $
      printed long `shouldBe` "Φ.f(\n  a ↦ Φ.g( b ↦ Φ.cccccccc, d ↦ Φ.eeeeeeee )\n):" ++ long
    it "keeps the layout of a short name" $
      printed "k" `shouldBe` "Φ.f(\n  a ↦ Φ.g( b ↦ Φ.cccccccc, d ↦ Φ.eeeeeeee )\n):k"
    it "keeps every line of a long name within the margin" $
      maximum (map length (lines (printed long))) `shouldSatisfy` (<= 48)
    it "still splits an asset that fits alone but not with its name" $
      printExpression'
        (either error id (parseExpression "⟦ kkkkkkkkkkkkkkkkkkkk ↦ Φ.f(a ↦ Φ.ggggggg) ⟧"))
        (SWEET, UNICODE, MULTILINE, 30)
        `shouldBe` "Φ.f(\n  a ↦ Φ.ggggggg\n):kkkkkkkkkkkkkkkkkkkk"

  describe "printExpression keeps a compressed meet atomic under a narrow margin" $
    it "renders the meet body on a single line even when the margin wraps its parent" $ do
      let body =
            ExFormation
              [BiTau (AtLabel "alpha") ExRoot, BiTau (AtLabel "beta") ExRoot, BiTau (AtLabel "gamma") ExRoot]
          expr = ExFormation [BiTau (AtLabel "x") (ExPhiMeet Nothing 5 body)]
          printed = printExpression' expr (SWEET, UNICODE, MULTILINE, 30)
      printed `shouldContain` "\\phinoMeet{5}{ ⟦ alpha ↦ Φ, beta ↦ Φ, gamma ↦ Φ ⟧ }"

defaultLayout :: Spec
defaultLayout = do
  describe "printExpression with default config" $
    forM_
      [ ("empty formation", ExFormation [], "⟦⟧")
      , ("dispatch", ExDispatch ExRoot (AtLabel "org"), "Φ.org")
      ]
      ( \(desc, expr, expected) ->
          it desc (printExpression expr `shouldBe` expected)
      )

  describe "printExpression in salty does not inject a duplicate void rho when rho is already present" $
    forM_
      [
        ( "rho bound to an empty formation"
        , ExFormation [BiTau AtRho (ExFormation [BiVoid AtRho])]
        , "⟦ ρ ↦ ⟦ ρ ↦ ∅ ⟧ ⟧"
        )
      ,
        ( "rho bound to a non empty formation"
        , ExFormation [BiTau AtRho (ExFormation [BiVoid (AtLabel "名前"), BiVoid AtRho])]
        , "⟦ ρ ↦ ⟦ 名前 ↦ ∅, ρ ↦ ∅ ⟧ ⟧"
        )
      ,
        ( "rho binding placed after another binding"
        , ExFormation [BiTau (AtLabel "café") ExRoot, BiTau AtRho (ExFormation [BiVoid AtRho])]
        , "⟦ café ↦ Φ, ρ ↦ ⟦ ρ ↦ ∅ ⟧ ⟧"
        )
      ]
      ( \(desc, expr, expected) ->
          it desc (printExpression' expr (SALTY, UNICODE, SINGLELINE, defaultMargin) `shouldBe` expected)
      )

hiddenRho :: Spec
hiddenRho = do
  describe "printExpressionHidingRho strips every rho binding for --hide-rho" $ do
    let issueExpr =
          ExFormation
            [ BiTau
                (AtLabel "foo")
                ( ExFormation
                    [ BiTau (AtLabel "x") (ExFormation [BiVoid AtRho])
                    , BiTau AtRho (ExDispatch ExXi (AtLabel "y"))
                    ]
                )
            , BiTau (AtLabel "y") (ExFormation [BiVoid AtRho])
            , BiVoid AtRho
            ]
    forM_
      [ ("salty clears both void and dispatch-valued rho", SALTY, issueExpr, "⟦ foo ↦ ⟦ x ↦ ⟦⟧ ⟧, y ↦ ⟦⟧ ⟧")
      , ("sweet also drops the rho that --sweet keeps", SWEET, issueExpr, "⟦ foo ↦ ⟦⟧:x, y ↦ ⟦⟧ ⟧")
      ,
        ( "a rho bound to an expression is removed"
        , SWEET
        , ExFormation [BiTau (AtLabel "a") ExRoot, BiTau AtRho (ExDispatch ExXi (AtLabel "y"))]
        , "Φ:a"
        )
      , ("a formation holding only rho collapses to empty", SALTY, ExFormation [BiVoid AtRho], "⟦⟧")
      ,
        ( "a ξ.ρ dispatch value is left untouched"
        , SALTY
        , ExFormation [BiTau (AtLabel "a") (ExDispatch ExXi AtRho)]
        , "⟦ a ↦ ξ.ρ ⟧"
        )
      ,
        ( "an application whose only argument is rho collapses to its callee"
        , SWEET
        , ExApplication (ExDispatch ExRoot (AtLabel "x")) (ArTau AtRho (ExFormation [BiVoid AtRho]))
        , "Φ.x"
        )
      ,
        ( "the same collapse happens on the salty path, without leftover parens"
        , SALTY
        , ExApplication (ExDispatch ExRoot (AtLabel "x")) (ArTau AtRho (ExFormation [BiVoid AtRho]))
        , "Φ.x"
        )
      ,
        ( "an application keeps its other arguments and drops only rho"
        , SWEET
        , ExApplication
            (ExApplication (ExDispatch ExRoot (AtLabel "e")) (ArTau (AtLabel "a") ExRoot))
            (ArTau AtRho ExXi)
        , "Φ.e( a ↦ Φ )"
        )
      ]
      ( \(desc, sugar, expr, expected) ->
          it
            desc
            (printExpressionHidingRho' expr (sugar, UNICODE, SINGLELINE, defaultMargin) `shouldBe` expected)
      )

  describe "printExpressionHidingRho keeps primitives that carry no visible rho" $
    it "renders a sweet numeric literal exactly as printExpression' does" $ do
      let number = DataNumber (BtMany ["40", "45", "00", "00", "00", "00", "00", "00"])
          config = (SWEET, UNICODE, SINGLELINE, defaultMargin)
      printExpressionHidingRho' number config `shouldBe` printExpression' number config

  describe "printAttribute with default encoding" $
    forM_
      [ ("label", AtLabel "attr", "attr")
      , ("ρ", AtRho, "ρ")
      , ("φ", AtPhi, "φ")
      , ("λ", AtLambda, "λ")
      , ("Δ", AtDelta, "Δ")
      , ("meta", AtMeta "t", "𝜏")
      ]
      ( \(desc, attr, expected) ->
          it desc (printAttribute attr `shouldBe` expected)
      )

nodeOutput :: Spec
nodeOutput = do
  describe "printBinding renders as a one-binding formation" $
    forM_
      [ ("tau binding", BiTau (AtLabel "x") ExRoot, "Φ:x")
      , ("void binding", BiVoid (AtLabel "y"), "∅:y")
      , ("delta binding", BiDelta (BtOne "00"), "00-:Δ")
      , ("lambda binding", BiLambda (Function "Func"), "Func:λ")
      , ("meta binding", BiMeta "B", "𝐵")
      ]
      ( \(desc, bd, expected) ->
          it desc (printBinding bd `shouldContain` expected)
      )

  describe "printBytes renders bytes" $
    forM_
      [ ("empty bytes", BtEmpty, "--")
      , ("single byte", BtOne "1F", "1F-")
      , ("multiple bytes", BtMany ["00", "01", "02"], "00-01-02")
      , ("meta bytes", BtMeta "D", "𝛿")
      ]
      ( \(desc, bts, expected) ->
          it desc (printBytes bts `shouldBe` expected)
      )

  describe "printExtraArg renders arguments" $
    forM_
      [ ("attribute arg", ArgAttribute (AtLabel "tëst"), "tëst")
      , ("binding arg", ArgBinding (BiVoid (AtLabel "βind")), "∅:βind")
      , ("expression arg", ArgExpression ExRoot, "Φ")
      , ("bytes arg", ArgBytes (BtOne "FF"), "FF-")
      ]
      ( \(desc, arg, expected) ->
          it desc (printExtraArg arg `shouldContain` expected)
      )

substitutions :: Spec
substitutions =
  describe "printSubsts and printSubsts' render substitutions" $
    forM_
      [
        ( "MvAttribute"
        , [Subst (Map.singleton (Named "t") (MvAttribute (AtLabel "x")))]
        , (SWEET, UNICODE, MULTILINE, defaultMargin)
        , "t >> x"
        )
      ,
        ( "MvExpression"
        , [Subst (Map.singleton (Named "e") (MvExpression ExRoot))]
        , (SWEET, UNICODE, MULTILINE, defaultMargin)
        , "e >> Φ"
        )
      ,
        ( "MvBytes"
        , [Subst (Map.singleton (Named "b") (MvBytes (BtOne "1F")))]
        , (SWEET, UNICODE, MULTILINE, defaultMargin)
        , "b >> 1F-"
        )
      ,
        ( "MvBindings"
        , [Subst (Map.singleton (Named "bnd") (MvBindings [BiVoid (AtLabel "y")]))]
        , (SWEET, UNICODE, MULTILINE, defaultMargin)
        , "bnd >> ∅:y"
        )
      ,
        ( "MvFunction"
        , [Subst (Map.singleton (Named "f") (MvFunction (Function "func")))]
        , (SWEET, UNICODE, MULTILINE, defaultMargin)
        , "f >> func"
        )
      ,
        ( "keys of a multi-entry substitution are sorted and each is on its own line"
        , [Subst (Map.fromList [(Named "a", MvBytes (BtOne "01")), (Named "b", MvBytes (BtOne "02"))])]
        , (SWEET, UNICODE, MULTILINE, defaultMargin)
        , "a >> 01-\nb >> 02-"
        )
      ,
        ( "multiple substitutions are separated with a dashed line"
        ,
          [ Subst (Map.singleton (Named "a") (MvBytes (BtOne "01")))
          , Subst (Map.singleton (Named "b") (MvBytes (BtOne "02")))
          ]
        , (SWEET, UNICODE, MULTILINE, defaultMargin)
        , "a >> 01-\n------\nb >> 02-"
        )
      ,
        ( "an empty substitution list renders the dashed placeholder"
        , []
        , (SWEET, UNICODE, SINGLELINE, defaultMargin)
        , "------"
        )
      ,
        ( "picks the encoding from its PrintConfig for an attribute meta value (ASCII rho)"
        , [Subst (Map.singleton (Named "t") (MvAttribute AtRho))]
        , (SWEET, ASCII, SINGLELINE, defaultMargin)
        , "t >> ^"
        )
      ]
      ( \(desc, substs, config, expected) ->
          it desc (printSubsts' substs config `shouldBe` expected)
      )

substitutionMargins :: Spec
substitutionMargins =
  describe "a substitution printed at the margin" $ do
    let value =
          ExApplication
            (ExDispatch ExRoot (AtLabel "f"))
            ( ArTau
                (AtLabel "x")
                ( ExFormation
                    [ BiTau (AtLabel "a") (ExDispatch ExRoot (AtLabel "alpha"))
                    , BiTau (AtLabel "b") (ExDispatch ExRoot (AtLabel "beta"))
                    ]
                )
            )
        substs = [Subst (Map.singleton (Named "境界表示幅確認") (MvExpression value))]
        flat = "境界表示幅確認 >> Φ.f( x ↦ ⟦ a ↦ Φ.alpha, b ↦ Φ.beta ⟧ )"
    forM_
      [
        ( "counts the displayed prefix width on the first line only"
        , MULTILINE
        , "境界表示幅確認 >> Φ.f(\n  x ↦ ⟦ a ↦ Φ.alpha, b ↦ Φ.beta ⟧\n)"
        )
      , ("keeps the value on one line in flat output", SINGLELINE, flat)
      ]
      ( \(description, lining, expected) -> it description $ do
          let actual = printSubsts' substs (SWEET, UNICODE, lining, length flat)
          unless (actual == expected) $
            expectationFailure
              ("The substitution did not render as " ++ show expected ++ ", got " ++ show actual)
      )
    it "wraps the argument after a prefixed callee that exceeds the margin" $ do
      let label = T.replicate 63 "f"
          application = ExApplication (ExDispatch ExRoot (AtLabel label)) (ArTau (AtLabel "x") ExRoot)
          actual =
            printSubsts'
              [Subst (Map.singleton (Named "𝑒1234567890") (MvExpression application))]
              (SWEET, UNICODE, MULTILINE, defaultMargin)
          expected = "𝑒1234567890 >> Φ." ++ T.unpack label ++ "(\n  x ↦ Φ\n)"
      unless (actual == expected) $
        expectationFailure ("The argument did not wrap after the prefixed callee, got " ++ show actual)
    it "keeps an argument on the last line of a multiline callee when it fits" $ do
      let callee = ExFormation [BiTau (AtLabel "wide") ExRoot, BiTau (AtLabel "more") ExXi]
          application = ExApplication callee (ArTau (AtLabel "x") ExRoot)
          actual =
            printSubsts'
              [Subst (Map.singleton (Named "heading") (MvExpression application))]
              (SWEET, UNICODE, MULTILINE, 17)
          expected = "heading >> ⟦\n  wide ↦ Φ,\n  more ↦ ξ\n⟧( x ↦ Φ )"
      unless (actual == expected) $
        expectationFailure ("The argument did not stay on the last line of the callee, got " ++ show actual)
    it "counts the prefix of a bindings value" $ do
      let actual =
            printSubsts'
              [ Subst
                  ( Map.singleton
                      (Named "bnd")
                      ( MvBindings
                          [ BiTau (AtLabel "a") (ExDispatch ExRoot (AtLabel "b"))
                          , BiTau (AtLabel "c") (ExDispatch ExRoot (AtLabel "d"))
                          ]
                      )
                  )
              ]
              (SWEET, UNICODE, MULTILINE, 22)
      unless (actual == "bnd >> ⟦\n  a ↦ Φ.b,\n  c ↦ Φ.d\n⟧") $
        expectationFailure ("The bindings did not wrap after the prefix, got " ++ show actual)

nestedRho :: Spec
nestedRho = do
  describe "printExpressionHidingRho strips rho at every nesting depth" $
    it "three nested formations, each with its own rho" $ do
      let deep =
            ExFormation
              [ BiTau
                  (AtLabel "a")
                  ( ExFormation
                      [ BiTau (AtLabel "b") (ExFormation [BiVoid AtRho])
                      , BiTau AtRho ExXi
                      ]
                  )
              , BiTau AtRho ExRoot
              ]
      printExpressionHidingRho' deep (SWEET, UNICODE, SINGLELINE, defaultMargin) `shouldBe` "⟦⟧:b:a"

  describe "logPrintConfig" $
    it "is a fixed SWEET/UNICODE/SINGLELINE config at the default margin" $
      logPrintConfig `shouldBe` (SWEET, UNICODE, SINGLELINE, defaultMargin)

  describe "printExpression' spells one-binding formations the way the parser reads them back" $
    forM_
      [ "⟦ x ↦ ξ.a ⟧"
      , "⟦ Δ ⤍ FF-AA ⟧"
      , "⟦ Δ ⤍ -- ⟧"
      , "⟦ λ ⤍ Plus ⟧"
      , "⟦ λ ⤍ 𝜎1 ⟧"
      , "⟦ λ ⤍ Q ⟧"
      , "⟦ λ ⤍ Tx ⟧"
      , "⟦ a ↦ ∅ ⟧"
      , "⟦ ρ ↦ ξ ⟧"
      , "⟦ φ ↦ ⊥ ⟧"
      , "⟦ φ ↦ Φ ⟧"
      , "⟦ φ ↦ 42 ⟧"
      , "⟦ φ ↦ -4.5 ⟧"
      , "⟦ φ ↦ \"hi\" ⟧"
      , "⟦ x ↦ ⟦ y ↦ ⟦ z ↦ ξ.q ⟧ ⟧ ⟧"
      , "⟦ x ↦ ⟦ φ ↦ ξ.a ⟧.b ⟧"
      , "⟦ x ↦ ⟦ φ ↦ ξ.a ⟧(y ↦ ⟦ Δ ⤍ 01- ⟧) ⟧"
      , "⟦ x(a) ↦ ⟦ φ ↦ a ⟧ ⟧"
      , "⟦ x ↦ ⟦⟧ ⟧"
      , "⟦ x ↦ Φ.number(φ ↦ Φ.bytes(φ ↦ ⟦ Δ ⤍ 7F-F8-00-00-00-00-00-01 ⟧)) ⟧"
      , "⟦ x ↦ Φ.y(a ↦ ⟦ φ ↦ ξ.z ⟧, b ↦ ⟦ λ ⤍ Fn ⟧) ⟧"
      , "⟦ x ↦ ⟦ λ ⤍ Fn, ρ ↦ ⟦ φ ↦ ξ ⟧ ⟧, y ↦ ∅ ⟧"
      , "⟦ x ↦ ⟦ 𝜏1 ↦ ∅, a ↦ ∅ ⟧ ⟧"
      , "⟦ x ↦ ⟦ a ↦ ∅, 𝜏1 ↦ ∅ ⟧ ⟧"
      , "⟦ a-very-long-attribute-name-that-wont-fit-on-one-line ↦ Φ.x(y ↦ ⟦ a-very-long-attribute-name-that-wont-fit-on-one-line ↦ Φ ⟧) ⟧"
      ]
      ( \src -> it src $ do
          let expr = either error id (parseExpression src)
          forM_
            [ (encoding, line)
            | encoding <- [UNICODE, ASCII]
            , line <- [SINGLELINE, MULTILINE]
            ]
            ( \(encoding, line) ->
                parseExpression (printExpression' expr (SWEET, encoding, line, 20)) `shouldBe` Right expr
            )
      )

  describe "printExpression' spells any expression the way the parser reads it back" $
    forM_
      [ (sugar, encoding, line)
      | sugar <- [SWEET, SALTY]
      , encoding <- [UNICODE, ASCII]
      , line <- [SINGLELINE, MULTILINE]
      ]
      ( \(sugar, encoding, line) ->
          prop (unwords [show sugar, show encoding, show line]) $ \(Grown expr) ->
            parseExpression (printExpression' expr (sugar, encoding, line, 20)) `shouldBe` Right expr
      )

formationSugar :: Spec
formationSugar =
  describe "printExpression' writes the one-binding sugar in the sweet syntax only" $
    forM_
      [ ("⟦ x ↦ ξ.a ⟧", SWEET, UNICODE, "a:x")
      , ("⟦ Δ ⤍ FF-AA ⟧", SWEET, UNICODE, "FF-AA:Δ")
      , ("⟦ Δ ⤍ FF-AA ⟧", SWEET, ASCII, "FF-AA:D")
      , ("⟦ λ ⤍ 𝜎1 ⟧", SWEET, UNICODE, "𝜎1:λ")
      , ("⟦ λ ⤍ 𝜎1 ⟧", SWEET, ASCII, "!S1:L")
      , ("⟦ a ↦ ∅ ⟧", SWEET, ASCII, "?:a")
      , ("⟦ φ ↦ ξ.a ⟧", SWEET, ASCII, "a:@")
      , ("⟦ x ↦ ⟦ y ↦ ξ.z ⟧ ⟧", SWEET, UNICODE, "z:y:x")
      , ("⟦ x ↦ ⟦ φ ↦ ξ.a ⟧.b ⟧", SWEET, UNICODE, "a:φ.b:x")
      , ("⟦ x(a) ↦ ⟦ φ ↦ a ⟧ ⟧", SWEET, UNICODE, "⟦ x(a) ↦ a:φ ⟧")
      , ("⟦ x ↦ ξ.a, y ↦ ∅ ⟧", SWEET, UNICODE, "⟦ x ↦ a, y ↦ ∅ ⟧")
      , ("⟦ x ↦ ⟦ a ↦ ∅, 𝜏1 ↦ ∅ ⟧ ⟧", SWEET, UNICODE, "⟦ x(a) ↦ ∅:𝜏1 ⟧")
      , ("⟦ x ↦ ⟦ 𝜏1 ↦ ∅, a ↦ ∅ ⟧ ⟧", SWEET, UNICODE, "⟦ 𝜏1 ↦ ∅, a ↦ ∅ ⟧:x")
      , ("Φ.bool(v ↦ ⟦ x ↦ ∅, λ ⤍ L_fork ⟧)", SWEET, UNICODE, "Φ.bool( v ↦ ⟦ x ↦ ∅, λ ⤍ L_fork ⟧ )")
      , ("Φ.bool(v ↦ ⟦ x ↦ ∅, y ↦ ξ ⟧)", SWEET, UNICODE, "Φ.bool( v ↦ ⟦ x ↦ ∅, y ↦ ξ ⟧ )")
      , ("⟦ x ↦ ξ.a ⟧", SALTY, UNICODE, "⟦ x ↦ ξ.a ⟧")
      , ("⟦ x ↦ ⟦ a ↦ ∅, Δ ⤍ 00-, b ↦ ∅ ⟧ ⟧", SWEET, UNICODE, "⟦ x(a) ↦ ⟦ Δ ⤍ 00-, b ↦ ∅ ⟧ ⟧")
      , ("⟦ x ↦ ⟦ a ↦ ∅, Δ ⤍ 00-, b ↦ ∅ ⟧ ⟧", SALTY, UNICODE, "⟦ x ↦ ⟦ a ↦ ∅, Δ ⤍ 00-, b ↦ ∅ ⟧ ⟧")
      , ("⟦ x ↦ ⟦ a ↦ ∅, λ ⤍ Fn, b ↦ ∅ ⟧ ⟧", SWEET, UNICODE, "⟦ x(a) ↦ ⟦ λ ⤍ Fn, b ↦ ∅ ⟧ ⟧")
      ,
        ( "⟦ x ↦ ⟦ a ↦ ∅, ρ ↦ ∅, Δ ⤍ 00-, b ↦ ∅, c ↦ ξ ⟧ ⟧"
        , SWEET
        , UNICODE
        , "⟦ x(a, ρ) ↦ ⟦ Δ ⤍ 00-, b ↦ ∅, c ↦ ξ ⟧ ⟧"
        )
      , ("⟦ x ↦ ⟦ a ↦ ∅, b ↦ ∅, Δ ⤍ 00- ⟧ ⟧", SWEET, UNICODE, "⟦ x(a, b) ↦ 00-:Δ ⟧")
      , ("⟦ Δ ⤍ FF-AA ⟧", SALTY, ASCII, "[[ D> FF-AA ]]")
      ]
      ( \(src, sugar, encoding, expected) ->
          it (src ++ " " ++ show sugar ++ " " ++ show encoding) $ do
            let expr = either error id (parseExpression src)
            printExpression' expr (sugar, encoding, SINGLELINE, defaultMargin) `shouldBe` expected
      )
