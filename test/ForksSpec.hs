{-# LANGUAGE OverloadedStrings #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module ForksSpec (spec) where

import AST
import Control.Exception (evaluate)
import Data.Either (isRight)
import Data.Text (Text)
import Data.Text qualified as T
import Forks (Fabric (..), Refusal (..), Side (..), fabric, forked, joined, joined')
import Parser (parseExpressionThrows)
import Sides (Worth (..))
import System.Timeout (timeout)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = do
  describe "joined" $ do
    let application :: [Int] -> Expression
        application idxs = ExApplication (ExDispatch ExRoot (AtLabel "f")) (ArTau (AtLabel "x") (ExFormation (map (\idx -> BiTau (AtLabel "k") (ExFormation [BiLambda (FnSymbol idx)])) idxs)))
    it "joins two terms that differ in one symbol under a fresh symbol past the count" $
      joined (application [3]) (application [8]) 11 `shouldBe` Right (application [12], [(12, (3, 8))], Nothing, 12)
    it "names a pair of symbols met twice by one fresh symbol" $
      joined (application [4, 4]) (application [9, 9]) 17 `shouldBe` Right (application [18, 18], [(18, (4, 9))], Nothing, 18)
    it "names two pairs sharing a symbol by two fresh symbols" $
      joined (application [5, 5]) (application [6, 7]) 20 `shouldBe` Right (application [21, 22], [(21, (5, 6)), (22, (5, 7))], Nothing, 22)
    it "joins two formations that hold their bindings in another order" $
      joined
        (ExFormation [BiTau (AtLabel "qe") (ExFormation [BiLambda (FnSymbol 3)]), BiTau (AtLabel "vi") ExRoot])
        (ExFormation [BiTau (AtLabel "vi") ExRoot, BiTau (AtLabel "qe") (ExFormation [BiLambda (FnSymbol 8)])])
        11
        `shouldBe` Right (ExFormation [BiTau (AtLabel "qe") (ExFormation [BiLambda (FnSymbol 12)]), BiTau (AtLabel "vi") ExRoot], [(12, (3, 8))], Nothing, 12)
    it "mints nothing for two terms that are the same" $
      joined (application [2, 6]) (application [2, 6]) 13 `shouldBe` Right (application [2, 6], [], Nothing, 13)
    it "tells the datum two formations differ in" $
      joined (ExFormation [BiDelta (BtOne "01"), BiLambda (FnSymbol 4)]) (ExFormation [BiDelta (BtOne "02"), BiLambda (FnSymbol 9)]) 10 `shouldBe` Left [AtDelta]
    it "tells the λ of two formations naming two functions" $
      joined (ExFormation [BiLambda (Function "L_one")]) (ExFormation [BiLambda (Function "L_two")]) 7 `shouldBe` Left [AtLambda]
    it "takes the other side for a bare symbol" $
      joined (ExFormation [BiLambda (FnSymbol 3)]) (ExFormation [BiLambda (Function "L_three")]) 5 `shouldBe` Right (ExFormation [BiLambda (Function "L_three")], [], Nothing, 5)
    it "takes the left side for a bare symbol on the right" $
      joined (ExFormation [BiDelta (BtOne "01")]) (ExFormation [BiLambda (FnSymbol 8)]) 5 `shouldBe` Right (ExFormation [BiDelta (BtOne "01")], [], Nothing, 5)
    it "pairs two bare symbols rather than taking either" $
      joined (ExFormation [BiLambda (FnSymbol 2)]) (ExFormation [BiLambda (FnSymbol 3)]) 5 `shouldBe` Right (ExFormation [BiLambda (FnSymbol 6)], [(6, (2, 3))], Nothing, 6)
    it "joins a bare symbol with a bottom rather than taking the bottom" $
      joined (ExFormation [BiLambda (FnSymbol 2)]) ExTermination 5 `shouldBe` Right (ExFormation [BiLambda (FnSymbol 7)], [(7, (2, 6))], Just 6, 7)
    it "tells the λ of a symbol held beside another binding and a function" $
      joined (ExFormation [BiTau (AtLabel "k") (ExFormation []), BiLambda (FnSymbol 3)]) (ExFormation [BiTau (AtLabel "k") (ExFormation []), BiLambda (Function "L_three")]) 5 `shouldBe` Left [AtLambda]
    it "tells no attribute of two dispatches of two attributes" $
      joined (ExDispatch (application [3]) (AtLabel "a")) (ExDispatch (application [8]) (AtLabel "b")) 9 `shouldBe` Left []
    it "tells no attribute inside an application whose arguments differ" $
      joined (application [3]) (application [3, 4]) 6 `shouldBe` Left []
    let apart :: String -> String -> IO (Either [Attribute] (Expression, [(Int, (Int, Int))], Maybe Int, Int))
        apart left right = (\one two -> joined one two 41) <$> parseExpressionThrows left <*> parseExpressionThrows right
    it "tells every attribute down to the datum two formations differ in" $
      apart "⟦ φ ↦ ⟦ ko ↦ ⟦ Δ ⤍ 01- ⟧ ⟧ ⟧" "⟦ φ ↦ ⟦ ko ↦ ⟦ Δ ⤍ 02- ⟧ ⟧ ⟧" >>= (`shouldBe` Left [AtPhi, AtLabel "ko", AtDelta])
    it "tells the attribute only the right formation binds among the others" $
      apart "⟦ ub ↦ Φ.ka, xe ↦ Φ.mo ⟧" "⟦ ub ↦ Φ.ka, ρ ↦ Φ.zi, xe ↦ Φ.mo ⟧" >>= (`shouldBe` Left [AtRho])
    it "tells the attribute only the left formation binds among the others" $
      apart "⟦ ub ↦ Φ.ka, ρ ↦ Φ.zi, xe ↦ Φ.mo ⟧" "⟦ ub ↦ Φ.ka, xe ↦ Φ.mo ⟧" >>= (`shouldBe` Left [AtRho])
    it "tells the attribute the left formation binds past the end of the right one" $
      apart "⟦ ub ↦ Φ.ka, ρ ↦ Φ ⟧" "⟦ ub ↦ Φ.ka ⟧" >>= (`shouldBe` Left [AtRho])
    it "tells the attribute one formation leaves void and the other binds" $
      apart "⟦ ws ↦ ∅ ⟧" "⟦ ws ↦ Φ.ug ⟧" >>= (`shouldBe` Left [AtLabel "ws"])
    it "tells the attribute bound to an application whose arguments differ and nothing inside it" $
      apart "⟦ φ ↦ Φ.fe( ix ↦ ⟦ ke ↦ Φ.ab ⟧ ) ⟧" "⟦ φ ↦ Φ.fe( ix ↦ ⟦ ke ↦ Φ.yo ⟧ ) ⟧" >>= (`shouldBe` Left [AtPhi])
    it "tells no attribute of a dispatch and a formation" $
      apart "Φ.ab.cd" "⟦ φ ↦ Φ.ab ⟧" >>= (`shouldBe` Left [])
    it "joins a symbol and ⊥ under a fresh symbol, past another fresh one standing for ⊥" $
      joined (ExFormation [BiLambda (FnSymbol 2)]) ExTermination 5 `shouldBe` Right (ExFormation [BiLambda (FnSymbol 7)], [(7, (2, 6))], Just 6, 7)
    it "joins ⊥ and a symbol with the symbol standing for ⊥ on the left of the pair" $
      joined ExTermination (ExFormation [BiLambda (FnSymbol 7)]) 9 `shouldBe` Right (ExFormation [BiLambda (FnSymbol 11)], [(11, (10, 7))], Just 10, 11)
    it "keeps the shape of the side facing ⊥ and joins the symbol it holds with ⊥" $ do
      expected <- parseExpressionThrows "⟦ φ ↦ Φ.qo( φ ↦ ⟦ λ ⤍ 𝜎43 ⟧ ), ko ↦ Φ.ze ⟧"
      apart "⟦ φ ↦ Φ.qo( φ ↦ ⟦ λ ⤍ 𝜎3 ⟧ ), ko ↦ Φ.ze ⟧" "⊥" >>= (`shouldBe` Right (expected, [(43, (3, 42))], Just 42, 43))
    it "names a symbol the side facing ⊥ holds twice by one fresh symbol" $ do
      expected <- parseExpressionThrows "⟦ ub ↦ ⟦ λ ⤍ 𝜎43 ⟧, xe ↦ ⟦ φ ↦ ⟦ λ ⤍ 𝜎43 ⟧ ⟧ ⟧"
      apart "⊥" "⟦ ub ↦ ⟦ λ ⤍ 𝜎8 ⟧, xe ↦ ⟦ φ ↦ ⟦ λ ⤍ 𝜎8 ⟧ ⟧ ⟧" >>= (`shouldBe` Right (expected, [(43, (42, 8))], Just 42, 43))
    it "joins ⊥ one formation binds with the symbol the other one binds there" $ do
      expected <- parseExpressionThrows "⟦ φ ↦ ⟦ λ ⤍ 𝜎43 ⟧, ws ↦ Φ.ug ⟧"
      apart "⟦ φ ↦ ⟦ λ ⤍ 𝜎5 ⟧, ws ↦ Φ.ug ⟧" "⟦ φ ↦ ⊥, ws ↦ Φ.ug ⟧" >>= (`shouldBe` Right (expected, [(43, (5, 42))], Just 42, 43))
    it "names every ⊥ a join meets by one fresh symbol" $ do
      expected <- parseExpressionThrows "⟦ ub ↦ ⟦ λ ⤍ 𝜎43 ⟧, xe ↦ ⟦ λ ⤍ 𝜎44 ⟧ ⟧"
      apart "⟦ ub ↦ ⊥, xe ↦ ⊥ ⟧" "⟦ ub ↦ ⟦ λ ⤍ 𝜎5 ⟧, xe ↦ ⟦ λ ⤍ 𝜎6 ⟧ ⟧" >>= (`shouldBe` Right (expected, [(43, (42, 5)), (44, (42, 6))], Just 42, 44))
    it "mints nothing for two sides of ⊥" $
      joined ExTermination ExTermination 4 `shouldBe` Right (ExTermination, [], Nothing, 4)
    it "keeps as it is a side facing ⊥ that holds no symbol to stand for ⊥" $ do
      expected <- parseExpressionThrows "⟦ φ ↦ Φ.ab, ko ↦ ⟦ Δ ⤍ 01- ⟧ ⟧"
      apart "⟦ φ ↦ Φ.ab, ko ↦ ⟦ Δ ⤍ 01- ⟧ ⟧" "⊥" >>= (`shouldBe` Right (expected, [], Nothing, 41))
    it "keeps as it is a side holding no symbol that ⊥ faces from the left" $ do
      expected <- parseExpressionThrows "⟦ x ↦ ∅, φ ↦ ξ.x.yu ⟧"
      apart "⊥" "⟦ x ↦ ∅, φ ↦ ξ.x.yu ⟧" >>= (`shouldBe` Right (expected, [], Nothing, 41))
    it "tells the attribute of a formation binding ⊥ where the other one binds no symbol" $
      apart "⟦ φ ↦ ⊥ ⟧" "⟦ φ ↦ Φ.ix ⟧" >>= (`shouldBe` Left [AtPhi])
    let shadow :: Int -> Expression
        shadow idx = ExApplication (ExDispatch ExRoot (AtLabel "f")) (ArTau AtRho (ExFormation [BiLambda (FnSymbol idx)]))
        boxedSide :: Expression -> Expression
        boxedSide inner = ExFormation [BiTau (AtLabel "v") inner]
    it "refuses a nested side whose only symbol is in the ρ of a dispatch" $
      joined (boxedSide (shadow 3)) (boxedSide ExTermination) 41 `shouldBe` Left [AtLabel "v"]
    it "refuses a nested side with a hidden symbol when ⊥ is on the left" $
      joined (boxedSide ExTermination) (boxedSide (shadow 3)) 41 `shouldBe` Left [AtLabel "v"]
    it "keeps an outermost side with only a hidden symbol and mints nothing" $
      joined (shadow 3) ExTermination 41 `shouldBe` Right (shadow 3, [], Nothing, 41)
    it "keeps an outermost side with only a hidden symbol when ⊥ is on the left" $
      joined ExTermination (shadow 3) 41 `shouldBe` Right (shadow 3, [], Nothing, 41)
    it "joins a symbol in the ρ of a formation rather than a dispatch" $ do
      let applied :: Int -> Expression
          applied idx = ExApplication (ExFormation [BiVoid AtRho]) (ArTau AtRho (ExFormation [BiLambda (FnSymbol idx)]))
      joined (boxedSide (applied 3)) (boxedSide ExTermination) 41 `shouldBe` Right (boxedSide (applied 43), [(43, (3, 42))], Just 42, 43)
      joined (boxedSide ExTermination) (boxedSide (applied 3)) 41 `shouldBe` Right (boxedSide (applied 43), [(43, (42, 3))], Just 42, 43)
    it "joins a visible symbol in an ordinary argument of a dispatch in either order" $ do
      let applied :: Int -> Expression
          applied idx = ExApplication (ExDispatch ExRoot (AtLabel "f")) (ArTau (AtLabel "x") (ExFormation [BiLambda (FnSymbol idx)]))
      joined (boxedSide (applied 3)) (boxedSide ExTermination) 41 `shouldBe` Right (boxedSide (applied 43), [(43, (3, 42))], Just 42, 43)
      joined (boxedSide ExTermination) (boxedSide (applied 3)) 41 `shouldBe` Right (boxedSide (applied 43), [(43, (42, 3))], Just 42, 43)
    it "passes over two equal sides holding a part twice at once" $ do
      let doubled :: Expression -> Expression
          doubled inner = ExFormation [BiTau (AtLabel "zo") inner, BiTau (AtLabel "ep") inner]
          side :: Expression
          side = iterate doubled (ExFormation [BiTau (AtLabel "ka") (ExFormation [BiLambda (FnSymbol 3)])]) !! 60
      answer <- timeout 10000000 (evaluate (joined side side 17 == Right (side, [], Nothing, 17)))
      answer `shouldBe` Just True
    it "walks a part two sides hold twice and differ in a symbol under once" $ do
      let doubled :: Expression -> Expression
          doubled inner = ExFormation [BiTau (AtLabel "mu") inner, BiTau (AtLabel "ri") inner]
          side :: Int -> Expression
          side idx = iterate doubled (ExFormation [BiTau (AtLabel "go") (ExFormation [BiLambda (FnSymbol idx)])]) !! 60
      answer <- timeout 10000000 (evaluate (joined (side 3) (side 8) 11 == Right (side 12, [(12, (3, 8))], Nothing, 12)))
      answer `shouldBe` Just True
    it "walks a part the side facing ⊥ holds twice once" $ do
      let doubled :: Expression -> Expression
          doubled inner = ExFormation [BiTau (AtLabel "te") inner, BiTau (AtLabel "wa") inner]
          side :: Int -> Expression
          side idx = iterate doubled (ExFormation [BiTau (AtLabel "lu") (ExFormation [BiLambda (FnSymbol idx)])]) !! 60
      answer <- timeout 10000000 (evaluate (joined ExTermination (side 5) 9 == Right (side 11, [(11, (10, 5))], Just 10, 11)))
      answer `shouldBe` Just True

  describe "joined'" $ do
    let symbol :: Int -> Expression
        symbol idx = ExFormation [BiLambda (FnSymbol idx)]
        holding :: Expression -> Expression
        holding inner = ExFormation [BiTau (AtLabel "uñ") inner]
        shadow :: Int -> Expression
        shadow idx = ExApplication (ExDispatch ExRoot (AtLabel "f")) (ArTau AtRho (symbol idx))
        rhoName :: Text -> Expression
        rhoName name = ExApplication (ExDispatch ExRoot (AtLabel "f")) (ArTau AtRho (ExMeta name))
        worth :: Text -> Maybe Worth
        worth "qa" = Just (Known (symbol 3))
        worth "zb" = Just (Known (symbol 8))
        worth "vw" = Just (Known (ExDispatch (symbol 3) (AtLabel "ю")))
        worth "hr" = Just (Known (shadow 3))
        worth "hw" = Just (Known (rhoName "n·7"))
        worth "fr" = Just (Known (ExApplication (ExFormation [BiVoid AtRho]) (ArTau AtRho (symbol 3))))
        worth "wa" = Just Waiting
        worth "n·7" = Just Waiting
        worth "n·8" = Just (Known (symbol 3))
        worth _ = Nothing
        answer :: Expression -> Expression -> Either [Attribute] (Expression, [(Int, (Int, Int))], Maybe Int, Int)
        answer left right = (\(result, _, _) -> result) <$> joined' worth left right 11
        waiting :: Expression -> Expression -> Either [Attribute] [Text]
        waiting left right = (\(_, names, _) -> names) <$> joined' worth left right 11
    it "joins the terms two names stand for" $
      answer (holding (ExMeta "qa")) (holding (ExMeta "zb")) `shouldBe` Right (holding (symbol 12), [(12, (3, 8))], Nothing, 12)
    it "joins the term a name stands for with a term that has no name" $
      answer (holding (symbol 9)) (holding (ExMeta "zb")) `shouldBe` Right (holding (symbol 12), [(12, (9, 8))], Nothing, 12)
    it "keeps the name of a term the other side holds with no name" $
      answer (holding (ExMeta "qa")) (holding (symbol 3)) `shouldBe` Right (holding (ExMeta "qa"), [], Nothing, 11)
    it "opens a name that faces ⊥ where no symbol is seen beside it" $
      answer (holding ExTermination) (holding (ExMeta "vw")) `shouldBe` Right (holding (ExDispatch (symbol 13) (AtLabel "ю")), [(13, (12, 3))], Just 12, 13)
    it "refuses a name whose term holds a symbol only in the ρ of a dispatch" $ do
      answer (holding (ExMeta "hr")) (holding ExTermination) `shouldBe` Left [AtLabel "uñ"]
      answer (holding ExTermination) (holding (ExMeta "hr")) `shouldBe` Left [AtLabel "uñ"]
    it "waits for a late name beside a symbol hidden in the ρ of a dispatch" $ do
      let side = holding (ExFormation [BiTau (AtLabel "pa") (shadow 3), BiTau (AtLabel "qu") (ExMeta "n·7")])
      waiting side (holding ExTermination) `shouldBe` Right ["n·7"]
      waiting (holding ExTermination) side `shouldBe` Right ["n·7"]
    it "opens a known name beside a symbol hidden in the ρ of a dispatch" $ do
      let side = holding (ExFormation [BiTau (AtLabel "pa") (shadow 3), BiTau (AtLabel "qu") (ExMeta "n·8")])
          made = holding (ExFormation [BiTau (AtLabel "pa") (shadow 13), BiTau (AtLabel "qu") (symbol 13)])
      answer side (holding ExTermination) `shouldBe` Right (made, [(13, (3, 12))], Just 12, 13)
    it "waits for no late name hidden in the ρ of a dispatch" $ do
      waiting (holding (rhoName "n·7")) (holding ExTermination) `shouldBe` Left [AtLabel "uñ"]
      waiting (holding ExTermination) (holding (rhoName "n·7")) `shouldBe` Left [AtLabel "uñ"]
    it "refuses a known name hidden in the ρ of a dispatch" $
      answer (holding (rhoName "n·8")) (holding ExTermination) `shouldBe` Left [AtLabel "uñ"]
    it "waits for no late name a known term hides in the ρ of a dispatch" $
      waiting (holding (ExMeta "hw")) (holding ExTermination) `shouldBe` Left [AtLabel "uñ"]
    it "joins a symbol a name holds in the ρ of a formation" $ do
      let applied = ExApplication (ExFormation [BiVoid AtRho]) (ArTau AtRho (symbol 13))
      answer (holding ExTermination) (holding (ExMeta "fr")) `shouldBe` Right (holding applied, [(13, (12, 3))], Just 12, 13)
    it "keeps a late name closed beside a visible symbol facing ⊥" $ do
      let side = holding (ExFormation [BiTau (AtLabel "pa") (symbol 3), BiTau (AtLabel "qu") (ExMeta "wa")])
          made = holding (ExFormation [BiTau (AtLabel "pa") (symbol 13), BiTau (AtLabel "qu") (ExMeta "wa")])
      answer side (holding ExTermination) `shouldBe` Right (made, [(13, (3, 12))], Just 12, 13)
      waiting side (holding ExTermination) `shouldBe` Right []
    it "tells the names it waits for" $
      waiting (holding (ExMeta "wa")) (holding (ExMeta "zb")) `shouldBe` Right ["wa"]
    it "waits for no name where the sides differ elsewhere" $
      waiting (ExFormation [BiTau (AtLabel "uñ") (ExMeta "wa"), BiDelta (BtOne "01")]) (ExFormation [BiTau (AtLabel "uñ") (ExMeta "zb"), BiDelta (BtOne "02")]) `shouldBe` Left [AtDelta]
    it "tells the attribute bound to names of terms that do not join and nothing inside them" $
      waiting (holding (ExMeta "vw")) (holding (ExMeta "zb")) `shouldBe` Left [AtLabel "uñ"]
    it "leaves apart two names it knows nothing of" $
      waiting (holding (ExMeta "no")) (holding (ExMeta "yo")) `shouldBe` Left [AtLabel "uñ"]
    it "walks once a part held twice behind a name at every level" $ do
      let doubled :: Expression -> Expression
          doubled inner = ExFormation [BiTau (AtLabel "mu") inner, BiTau (AtLabel "ri") inner]
          tall :: Text -> Maybe Worth
          tall name = case T.breakOn "·" name of
            (idx, rest) | T.length rest > 1 -> Just (Known (doubled (ExMeta (idx <> "·" <> T.drop 2 rest))))
            ("a", _) -> Just (Known (symbol 3))
            _ -> Just (Known (symbol 8))
          name' :: Text -> Expression
          name' side = ExMeta (side <> "·" <> T.replicate 60 "i")
      found <- timeout 10000000 (evaluate ((\((_, made, _, _), _, _) -> made) <$> joined' tall (name' "a") (name' "b") 11))
      found `shouldBe` Just (Right [(12, (3, 8))])

  describe "forked" $ do
    let fork :: Text -> Either Int Bytes -> String -> String -> IO (Either Refusal Expression)
        fork func condition left right = do
          left' <- parseExpressionThrows left
          right' <- parseExpressionThrows right
          forked (leading (const Nothing) []) (fabric (Function func)) Nothing condition (twice left') (twice right')
        among :: [String] -> String -> String -> IO (Either Refusal Expression)
        among objects left right = do
          known <- mapM parseExpressionThrows objects
          left' <- parseExpressionThrows left
          right' <- parseExpressionThrows right
          forked (leading (const Nothing) [BiTau attr term | ExFormation bds <- known, BiTau attr term <- bds]) (fabric (Function "L_bi")) Nothing (Left 7) (twice left') (twice right')
        leading :: (Text -> Maybe Expression) -> [Binding] -> (Expression -> Bool) -> Expression -> IO [Expression]
        leading known world wanted term = pure (go 9 [] term >>= chained)
          where
            chained :: Expression -> [Expression]
            chained form
              | wanted form = [form]
              | otherwise = go 9 [] (ExDispatch form AtPhi) >>= chained
            go :: Int -> [Binding] -> Expression -> [Expression]
            go 0 _ _ = []
            go _ _ ExRoot = [ExFormation world]
            go _ scope ExXi = [ExFormation scope]
            go left scope (ExMeta name) = maybe [] (go (left - 1) scope) (known name)
            go left scope (ExApplication base _) = go left scope base
            go left scope (ExDispatch base attr) = [made | form@(ExFormation bds) <- go left scope base, let bound = [body | BiTau label body <- bds, label == attr], made <- if null bound && attr /= AtPhi then go (left - 1) bds (ExDispatch (ExDispatch form AtPhi) attr) else rooted form <$> concatMap (go (left - 1) bds) bound]
            go _ _ form@(ExFormation _) = [form]
            go _ _ _ = []
        rooted :: Expression -> Expression -> Expression
        rooted whole (ExFormation bds) = ExFormation (map (\bd -> if bd == BiVoid AtRho then BiTau AtRho whole else bd) bds)
        rooted _ term = term
        twice :: Expression -> (Expression, Expression)
        twice side = (side, side)
    it "asks the copies of both sides for an attribute the λ it is given picks between" $ do
      expected <- parseExpressionThrows "⟦ left🌵 ↦ ⟦ φ ↦ Φ.hx ⟧, right🌵 ↦ ⟦ φ ↦ Φ.zu( ke ↦ Φ.ty ) ⟧, φ ↦ ⟦ ρ ↦ ∅, λ ⤍ L_qw, on🌵 ↦ ⟦ Δ ⤍ 1C- ⟧, left🌵 ↦ ξ.ρ.left🌵.φ, right🌵 ↦ ξ.ρ.right🌵.φ ⟧ ⟧"
      fork "L_qw" (Right (BtOne "1C")) "⟦ φ ↦ Φ.hx ⟧" "⟦ φ ↦ Φ.zu( ke ↦ Φ.ty ) ⟧" >>= (`shouldBe` Right expected)
    it "asks the copies of both sides for an attribute only one of them binds" $ do
      expected <- parseExpressionThrows "⟦ left🌵 ↦ ⟦ gv ↦ Φ.ob ⟧, right🌵 ↦ ⟦ mu ↦ Φ.ra ⟧, gv ↦ ⟦ ρ ↦ ∅, λ ⤍ L_ny, on🌵 ↦ ⟦ Δ ⤍ 2B-31-70-0F ⟧, left🌵 ↦ ξ.ρ.left🌵.gv, right🌵 ↦ ξ.ρ.right🌵.gv ⟧, mu ↦ ⟦ ρ ↦ ∅, λ ⤍ L_ny, on🌵 ↦ ⟦ Δ ⤍ 2B-31-70-0F ⟧, left🌵 ↦ ξ.ρ.left🌵.mu, right🌵 ↦ ξ.ρ.right🌵.mu ⟧ ⟧"
      fork "L_ny" (Right (BtMany ["2B", "31", "70", "0F"])) "⟦ gv ↦ Φ.ob ⟧" "⟦ mu ↦ Φ.ra ⟧" >>= (`shouldBe` Right expected)
    it "keeps the ρ of both sides in their copies and asks neither for it" $ do
      expected <- parseExpressionThrows "⟦ left🌵 ↦ ⟦ ρ ↦ Φ.ji, φ ↦ Φ.wo ⟧, right🌵 ↦ ⟦ ρ ↦ Φ.sa, φ ↦ Φ.pl ⟧, φ ↦ ⟦ ρ ↦ ∅, λ ⤍ L_ef, on🌵 ↦ ⟦ Δ ⤍ 0A- ⟧, left🌵 ↦ ξ.ρ.left🌵.φ, right🌵 ↦ ξ.ρ.right🌵.φ ⟧ ⟧"
      fork "L_ef" (Right (BtOne "0A")) "⟦ ρ ↦ Φ.ji, φ ↦ Φ.wo ⟧" "⟦ ρ ↦ Φ.sa, φ ↦ Φ.pl ⟧" >>= (`shouldBe` Right expected)
    it "takes every void of both sides as a void of its own and applies each side to its voids" $ do
      expected <- parseExpressionThrows "⟦ tu ↦ ∅, os ↦ ∅, left🌵 ↦ ⟦ φ ↦ Φ.km( za ↦ ξ.tu ), tu ↦ ∅ ⟧( tu ↦ ξ.tu ), right🌵 ↦ ⟦ φ ↦ Φ.wb( ne ↦ ξ.os ), os ↦ ∅ ⟧( os ↦ ξ.os ), φ ↦ ⟦ ρ ↦ ∅, λ ⤍ L_gi, on🌵 ↦ ⟦ Δ ⤍ 6D- ⟧, left🌵 ↦ ξ.ρ.left🌵.φ, right🌵 ↦ ξ.ρ.right🌵.φ ⟧ ⟧"
      fork "L_gi" (Right (BtOne "6D")) "⟦ φ ↦ Φ.km( za ↦ ξ.tu ), tu ↦ ∅ ⟧" "⟦ φ ↦ Φ.wb( ne ↦ ξ.os ), os ↦ ∅ ⟧" >>= (`shouldBe` Right expected)
    it "applies a side binding its ρ to its voids and keeps that ρ" $ do
      expected <- parseExpressionThrows "⟦ pe ↦ ∅, left🌵 ↦ ⟦ ρ ↦ Φ.ov, φ ↦ Φ.ha( li ↦ ξ.pe ), pe ↦ ∅ ⟧( pe ↦ ξ.pe ), right🌵 ↦ ⟦ φ ↦ Φ.ix ⟧, φ ↦ ⟦ ρ ↦ ∅, λ ⤍ L_dz, on🌵 ↦ ⟦ Δ ⤍ 44- ⟧, left🌵 ↦ ξ.ρ.left🌵.φ, right🌵 ↦ ξ.ρ.right🌵.φ ⟧ ⟧"
      fork "L_dz" (Right (BtOne "44")) "⟦ ρ ↦ Φ.ov, φ ↦ Φ.ha( li ↦ ξ.pe ), pe ↦ ∅ ⟧" "⟦ φ ↦ Φ.ix ⟧" >>= (`shouldBe` Right expected)
    it "keeps one void for an attribute both sides leave void" $ do
      expected <- parseExpressionThrows "⟦ dk ↦ ∅, left🌵 ↦ ⟦ dk ↦ ∅, φ ↦ Φ.ic ⟧( dk ↦ ξ.dk ), right🌵 ↦ ⟦ φ ↦ Φ.yo, dk ↦ ∅ ⟧( dk ↦ ξ.dk ), φ ↦ ⟦ ρ ↦ ∅, λ ⤍ L_vb, on🌵 ↦ ⟦ Δ ⤍ 3E- ⟧, left🌵 ↦ ξ.ρ.left🌵.φ, right🌵 ↦ ξ.ρ.right🌵.φ ⟧ ⟧"
      fork "L_vb" (Right (BtOne "3E")) "⟦ dk ↦ ∅, φ ↦ Φ.ic ⟧" "⟦ φ ↦ Φ.yo, dk ↦ ∅ ⟧" >>= (`shouldBe` Right expected)
    it "names its parts by the names it is given" $ do
      expected <- parseExpressionThrows "⟦ ab🌵 ↦ ⟦ ke ↦ Φ.qo, ty ↦ Φ.wa ⟧, cd🌵 ↦ ⟦ ke ↦ Φ.ri ⟧, ke ↦ ⟦ ρ ↦ ∅, λ ⤍ L_xu, ef🌵 ↦ ⟦ λ ⤍ 𝜎5 ⟧, ab🌵 ↦ ξ.ρ.ab🌵.ke, cd🌵 ↦ ξ.ρ.cd🌵.ke ⟧, ty ↦ ⟦ ρ ↦ ∅, λ ⤍ L_xu, ef🌵 ↦ ⟦ λ ⤍ 𝜎5 ⟧, ab🌵 ↦ ξ.ρ.ab🌵.ty, cd🌵 ↦ ξ.ρ.cd🌵.ty ⟧ ⟧"
      left <- parseExpressionThrows "⟦ ke ↦ Φ.qo, ty ↦ Φ.wa ⟧"
      right <- parseExpressionThrows "⟦ ke ↦ Φ.ri ⟧"
      forked (leading (const Nothing) []) (Fabric (Function "L_xu") (AtLabel "ef🌵") (AtLabel "ab🌵") (AtLabel "cd🌵")) Nothing (Left 5) (left, left) (right, right) >>= (`shouldBe` Right expected)
    it "gives every branch the site of the fork it fabricates from" $ do
      expected <- parseExpressionThrows "⟦ left🌵 ↦ ⟦ ke ↦ Φ.qo, ty ↦ Φ.wa ⟧, right🌵 ↦ ⟦ ke ↦ Φ.ri ⟧, ke ↦ ⟦ ρ ↦ ∅, λ ⤍ L_mo, site🌵 ↦ ⟦ Δ ⤍ 3A-91 ⟧, on🌵 ↦ ⟦ λ ⤍ 𝜎5 ⟧, left🌵 ↦ ξ.ρ.left🌵.ke, right🌵 ↦ ξ.ρ.right🌵.ke ⟧, ty ↦ ⟦ ρ ↦ ∅, λ ⤍ L_mo, site🌵 ↦ ⟦ Δ ⤍ 3A-91 ⟧, on🌵 ↦ ⟦ λ ⤍ 𝜎5 ⟧, left🌵 ↦ ξ.ρ.left🌵.ty, right🌵 ↦ ξ.ρ.right🌵.ty ⟧ ⟧"
      left <- parseExpressionThrows "⟦ ke ↦ Φ.qo, ty ↦ Φ.wa ⟧"
      right <- parseExpressionThrows "⟦ ke ↦ Φ.ri ⟧"
      forked (leading (const Nothing) []) (fabric (Function "L_mo")) (Just (BiTau (AtLabel "site🌵") (ExFormation [BiDelta (BtMany ["3A", "91"])]))) (Left 5) (left, left) (right, right) >>= (`shouldBe` Right expected)
    it "leaves the site void in a branch whose side waits for a site of its own and hands it on" $ do
      expected <- parseExpressionThrows "⟦ left🌵 ↦ ⟦ ke ↦ ⟦ vo ↦ ∅, site🌵 ↦ ∅, φ ↦ Φ.qo ⟧, ty ↦ Φ.wa ⟧, right🌵 ↦ ⟦ ke ↦ ⟦ vo ↦ ∅, site🌵 ↦ ∅, φ ↦ Φ.ri ⟧ ⟧, ke ↦ ⟦ ρ ↦ ∅, λ ⤍ L_mo, vo ↦ ∅, site🌵 ↦ ∅, on🌵 ↦ ⟦ λ ⤍ 𝜎5 ⟧, left🌵 ↦ ξ.ρ.left🌵.ke( vo ↦ ξ.vo, site🌵 ↦ ξ.site🌵 ), right🌵 ↦ ξ.ρ.right🌵.ke( vo ↦ ξ.vo, site🌵 ↦ ξ.site🌵 ) ⟧, ty ↦ ⟦ ρ ↦ ∅, λ ⤍ L_mo, site🌵 ↦ ⟦ Δ ⤍ 3A-91 ⟧, on🌵 ↦ ⟦ λ ⤍ 𝜎5 ⟧, left🌵 ↦ ξ.ρ.left🌵.ty, right🌵 ↦ ξ.ρ.right🌵.ty ⟧ ⟧"
      left <- parseExpressionThrows "⟦ ke ↦ ⟦ vo ↦ ∅, site🌵 ↦ ∅, φ ↦ Φ.qo ⟧, ty ↦ Φ.wa ⟧"
      right <- parseExpressionThrows "⟦ ke ↦ ⟦ vo ↦ ∅, site🌵 ↦ ∅, φ ↦ Φ.ri ⟧ ⟧"
      forked (leading (const Nothing) []) (fabric (Function "L_mo")) (Just (BiTau (AtLabel "site🌵") (ExFormation [BiDelta (BtMany ["3A", "91"])]))) (Left 5) (left, left) (right, right) >>= (`shouldBe` Right expected)
    it "tells that the left side leaves void an attribute the right side binds" $
      fork "L_oh" (Right (BtOne "52")) "⟦ ws ↦ ∅ ⟧" "⟦ ws ↦ Φ.ug ⟧" >>= (`shouldBe` Left (Unripe Lefthand [AtLabel "ws"]))
    it "tells that the right side leaves void an attribute the left side binds" $
      fork "L_yk" (Left 17) "⟦ φ ↦ Φ.di, ob ↦ ⟦ ⟧ ⟧" "⟦ ob ↦ ∅, φ ↦ Φ.ru( fa ↦ ξ.ob ) ⟧" >>= (`shouldBe` Left (Unripe Righthand [AtLabel "ob"]))
    it "tells about a void of the left side before a void of the right side" $
      fork "L_ze" (Right (BtOne "6A")) "⟦ ma ↦ Φ.pi, iv ↦ ∅ ⟧" "⟦ ma ↦ ∅, iv ↦ Φ.go ⟧" >>= (`shouldBe` Left (Unripe Lefthand [AtLabel "iv"]))
    it "tells that the right side leaves void what the left side binds inside an attribute of both" $
      fork "L_wu" (Left 23) "⟦ gi ↦ ⟦ ob ↦ Φ.di ⟧, φ ↦ Φ.ta ⟧" "⟦ φ ↦ Φ.ro, gi ↦ ⟦ ob ↦ ∅ ⟧ ⟧" >>= (`shouldBe` Left (Unripe Righthand [AtLabel "gi", AtLabel "ob"]))
    it "tells that the left side leaves void what the right side binds inside an attribute of both" $
      fork "L_pe" (Right (BtOne "7C")) "⟦ mo ↦ ⟦ φ ↦ ξ.ni, ni ↦ ∅ ⟧ ⟧" "⟦ mo ↦ ⟦ ni ↦ ⟦ ⟧, φ ↦ Φ.sy ⟧ ⟧" >>= (`shouldBe` Left (Unripe Lefthand [AtLabel "mo", AtLabel "ni"]))
    it "tells about a void of a side before a void inside its attribute" $
      fork "L_aj" (Left 8) "⟦ li ↦ ⟦ we ↦ ∅ ⟧, xo ↦ Φ.be ⟧" "⟦ xo ↦ ∅, li ↦ ⟦ we ↦ Φ.ka ⟧ ⟧" >>= (`shouldBe` Left (Unripe Righthand [AtLabel "xo"]))
    it "tells that a side leaves void what a fork on the other side asks both of its sides for" $ do
      inner <- parseExpressionThrows "⟦ ru ↦ ⟦ ya ↦ Φ.ge ⟧ ⟧"
      other <- parseExpressionThrows "⟦ ru ↦ ⟦ ya ↦ Φ.ho, ce ↦ Φ.pu ⟧ ⟧"
      void <- parseExpressionThrows "⟦ ru ↦ ⟦ ya ↦ ∅ ⟧ ⟧"
      let known name = lookup name [("n·1", inner), ("n·2", other)]
          names = fabric (Function "L_zo")
      forked (leading known []) names Nothing (Left 6) (ExMeta "n·1", inner) (ExMeta "n·2", other) >>= either (pure . Left) (\made -> forked (leading known []) names Nothing (Left 9) (made, made) (void, void)) >>= (`shouldBe` Left (Unripe Righthand [AtLabel "ru", AtLabel "ya"]))
    it "fabricates of a fork no side of which has what the other side leaves void" $ do
      inner <- parseExpressionThrows "⟦ ru ↦ ⟦ ya ↦ Φ.ge ⟧ ⟧"
      other <- parseExpressionThrows "⟦ ce ↦ Φ.pu ⟧"
      void <- parseExpressionThrows "⟦ ru ↦ ⟦ ce ↦ ∅ ⟧, ce ↦ Φ.la ⟧"
      let known name = lookup name [("n·1", inner), ("n·2", other)]
          names = fabric (Function "L_ib")
      forked (leading known []) names Nothing (Left 14) (ExMeta "n·1", inner) (ExMeta "n·2", other) >>= either (pure . Left) (\made -> forked (leading known []) names Nothing (Left 3) (made, made) (void, void)) >>= (`shouldSatisfy` isRight)
    it "looks into the sides of a fork another entry made" $ do
      inner <- parseExpressionThrows "⟦ ho ↦ ⟦ ze ↦ Φ.ge ⟧ ⟧"
      other <- parseExpressionThrows "⟦ ho ↦ ⟦ ze ↦ Φ.ho, ce ↦ Φ.pu ⟧ ⟧"
      void <- parseExpressionThrows "⟦ ho ↦ ⟦ ze ↦ ∅ ⟧ ⟧"
      let known name = lookup name [("n·1", inner), ("n·2", other)]
      forked (leading known []) (fabric (Function "L_gu")) Nothing (Left 12) (ExMeta "n·1", inner) (ExMeta "n·2", other) >>= either (pure . Left) (\made -> forked (leading known []) (fabric (Function "L_ny")) Nothing (Left 31) (made, made) (void, void)) >>= (`shouldBe` Left (Unripe Righthand [AtLabel "ho", AtLabel "ze"]))
    it "looks into the sides of a fork whose parts have names of their own" $ do
      inner <- parseExpressionThrows "⟦ ti ↦ ⟦ jo ↦ Φ.ge ⟧ ⟧"
      other <- parseExpressionThrows "⟦ ti ↦ ⟦ jo ↦ Φ.ho, ce ↦ Φ.pu ⟧ ⟧"
      void <- parseExpressionThrows "⟦ ti ↦ ⟦ jo ↦ ∅ ⟧ ⟧"
      let known name = lookup name [("n·1", inner), ("n·2", other)]
      forked (leading known []) (Fabric (Function "L_ek") (AtLabel "uv🌵") (AtLabel "wx🌵") (AtLabel "yz🌵")) Nothing (Left 27) (ExMeta "n·1", inner) (ExMeta "n·2", other) >>= either (pure . Left) (\made -> forked (leading known []) (fabric (Function "L_va")) Nothing (Left 4) (made, made) (void, void)) >>= (`shouldBe` Left (Unripe Righthand [AtLabel "ti", AtLabel "jo"]))
    it "looks into the sides of a fork with default names while its own parts have other ones" $ do
      inner <- parseExpressionThrows "⟦ ny ↦ ⟦ ex ↦ Φ.ge ⟧ ⟧"
      other <- parseExpressionThrows "⟦ ny ↦ ⟦ ex ↦ Φ.ho, ce ↦ Φ.pu ⟧ ⟧"
      void <- parseExpressionThrows "⟦ ny ↦ ⟦ ex ↦ ∅ ⟧ ⟧"
      let known name = lookup name [("n·1", inner), ("n·2", other)]
      forked (leading known []) (fabric (Function "L_ur")) Nothing (Left 19) (ExMeta "n·1", inner) (ExMeta "n·2", other) >>= either (pure . Left) (\made -> forked (leading known []) (Fabric (Function "L_cy") (AtLabel "uv🌵") (AtLabel "wx🌵") (AtLabel "yz🌵")) Nothing (Left 44) (made, made) (void, void)) >>= (`shouldBe` Left (Unripe Righthand [AtLabel "ny", AtLabel "ex"]))
    it "takes no object beside a part of a fork for a side that fork asks" $
      fork "L_hi" (Left 35) "⟦ left🌵 ↦ ⟦ do ↦ ⟦ ke ↦ Φ.su ⟧ ⟧, do ↦ ⟦ λ ⤍ L_plus, ag ↦ Φ.mi ⟧ ⟧" "⟦ do ↦ ⟦ ke ↦ ∅ ⟧ ⟧" >>= (`shouldSatisfy` isRight)
    it "takes no atom reading a neighbour by the name of its own attribute for a fork" $
      fork "L_pu" (Left 58) "⟦ ag ↦ ⟦ do ↦ ⟦ ke ↦ Φ.su ⟧ ⟧, do ↦ ⟦ λ ⤍ L_plus, ag ↦ ξ.ρ.ag.do ⟧ ⟧" "⟦ do ↦ ⟦ ke ↦ ∅ ⟧ ⟧" >>= (`shouldSatisfy` isRight)
    it "refuses an atom with no forwarding paths to its parent's shared sides" $ do
      let void = BiVoid (AtLabel "n")
          atom = [BiLambda (Function "L_plain"), void]
          parent = ExFormation [BiTau (AtLabel "p") (ExFormation (BiVoid AtRho : atom)), BiTau (AtLabel "unrelated🌵") (ExMeta "n·1"), BiTau (AtLabel "also-unrelated🌵") (ExMeta "n·2")]
      forked (leading (const Nothing) []) (fabric (Function "L_outer")) Nothing (Left 41) (ExMeta "n·3", ExFormation (BiTau AtRho parent : atom)) (ExMeta "n·4", ExFormation [void]) >>= (`shouldBe` Left (Holding Lefthand AtLambda))
    it "tells about a void behind an alias of an attribute the other side binds in full" $
      fork "L_ok" (Left 41) "⟦ fe ↦ ξ.ha, ha ↦ ⟦ iq ↦ ∅ ⟧ ⟧" "⟦ fe ↦ ⟦ iq ↦ Φ.vu ⟧ ⟧" >>= (`shouldBe` Left (Unripe Lefthand [AtLabel "fe", AtLabel "iq"]))
    it "keeps a path both sides bind an attribute to" $ do
      expected <- parseExpressionThrows "⟦ left🌵 ↦ ⟦ ke ↦ Φ.qo, ty ↦ Φ.wa ⟧, right🌵 ↦ ⟦ ke ↦ Φ.qo ⟧, ke ↦ Φ.qo, ty ↦ ⟦ ρ ↦ ∅, λ ⤍ L_xe, on🌵 ↦ ⟦ λ ⤍ 𝜎5 ⟧, left🌵 ↦ ξ.ρ.left🌵.ty, right🌵 ↦ ξ.ρ.right🌵.ty ⟧ ⟧"
      fork "L_xe" (Left 5) "⟦ ke ↦ Φ.qo, ty ↦ Φ.wa ⟧" "⟦ ke ↦ Φ.qo ⟧" >>= (`shouldBe` Right expected)
    it "takes as voids of a branch the voids of the objects two paths lead to" $ do
      expected <- parseExpressionThrows "⟦ left🌵 ↦ ⟦ ke ↦ Φ.qo ⟧, right🌵 ↦ ⟦ ke ↦ Φ.wa ⟧, ke ↦ ⟦ ρ ↦ ∅, λ ⤍ L_bi, zu ↦ ∅, ed ↦ ∅, on🌵 ↦ ⟦ λ ⤍ 𝜎7 ⟧, left🌵 ↦ ξ.ρ.left🌵.ke( zu ↦ ξ.zu ), right🌵 ↦ ξ.ρ.right🌵.ke( ed ↦ ξ.ed ) ⟧ ⟧"
      among ["⟦ qo ↦ ⟦ zu ↦ ∅ ⟧, wa ↦ ⟦ ed ↦ ∅ ⟧ ⟧"] "⟦ ke ↦ Φ.qo ⟧" "⟦ ke ↦ Φ.wa ⟧" >>= (`shouldBe` Right expected)
    it "tells about a void the object behind a path binds" $
      among ["⟦ qo ↦ Φ.wa, wa ↦ ⟦ zu ↦ Φ.om ⟧ ⟧"] "⟦ ke ↦ Φ.qo ⟧" "⟦ ke ↦ ⟦ zu ↦ ∅ ⟧ ⟧" >>= (`shouldBe` Left (Unripe Righthand [AtLabel "ke", AtLabel "zu"]))
    it "tells about a void the object behind a path leaves" $
      among ["⟦ qo ↦ ⟦ zu ↦ ∅ ⟧ ⟧"] "⟦ ke ↦ Φ.qo ⟧" "⟦ ke ↦ ⟦ zu ↦ Φ.om ⟧ ⟧" >>= (`shouldBe` Left (Unripe Lefthand [AtLabel "ke", AtLabel "zu"]))
    it "tells about a void of an attribute the other side decorates an object binding it with" $
      among ["⟦ qo ↦ ⟦ φ ↦ Φ.wa ⟧, wa ↦ ⟦ zu ↦ Φ.om ⟧ ⟧"] "⟦ ke ↦ ⟦ φ ↦ Φ.qo ⟧ ⟧" "⟦ ke ↦ ⟦ zu ↦ ∅ ⟧ ⟧" >>= (`shouldBe` Left (Unripe Righthand [AtLabel "ke", AtLabel "zu"]))
    it "fabricates over a void the object the other side decorates leaves too" $
      among ["⟦ wa ↦ ⟦ zu ↦ ∅ ⟧ ⟧"] "⟦ ke ↦ ⟦ φ ↦ Φ.wa ⟧ ⟧" "⟦ ke ↦ ⟦ zu ↦ ∅ ⟧ ⟧" >>= (`shouldSatisfy` isRight)
    it "tells about a void of a side the object the other side decorates binds" $
      among ["⟦ wa ↦ ⟦ zu ↦ Φ.om ⟧ ⟧"] "⟦ zu ↦ ∅ ⟧" "⟦ φ ↦ Φ.wa ⟧" >>= (`shouldBe` Left (Unripe Lefthand [AtLabel "zu"]))
    it "tells about a void of an attribute the other side has only behind its φ" $
      among ["⟦ wa ↦ ⟦ ke ↦ ⟦ zu ↦ Φ.om ⟧ ⟧ ⟧"] "⟦ ke ↦ ⟦ zu ↦ ∅ ⟧ ⟧" "⟦ φ ↦ Φ.wa ⟧" >>= (`shouldBe` Left (Unripe Lefthand [AtLabel "ke", AtLabel "zu"]))
    it "tells about a void one side of a fork leaves and the other one binds" $
      forked (\_ term -> pure [form | term == ExDispatch (ExFormation [BiTau (AtLabel "ke") (ExDispatch ExRoot (AtLabel "qo"))]) (AtLabel "ke"), form <- [ExFormation [BiVoid (AtLabel "zu")], ExFormation [BiTau (AtLabel "zu") ExRoot]]]) (fabric (Function "L_gy")) Nothing (Left 9) (twice (ExFormation [BiTau (AtLabel "ke") (ExDispatch ExRoot (AtLabel "qo"))])) (twice (ExFormation [])) >>= (`shouldBe` Left (Torn Lefthand [AtLabel "ke", AtLabel "zu"]))
    it "fabricates a formation of a side leaving its ρ void and a side binding it" $ do
      expected <- parseExpressionThrows "⟦ left🌵 ↦ ⟦ ρ ↦ ∅, φ ↦ Φ.ah ⟧, right🌵 ↦ ⟦ ρ ↦ Φ.nu, φ ↦ Φ.ek ⟧, φ ↦ ⟦ ρ ↦ ∅, λ ⤍ L_sa, on🌵 ↦ ⟦ Δ ⤍ 0D- ⟧, left🌵 ↦ ξ.ρ.left🌵.φ, right🌵 ↦ ξ.ρ.right🌵.φ ⟧ ⟧"
      fork "L_sa" (Right (BtOne "0D")) "⟦ ρ ↦ ∅, φ ↦ Φ.ah ⟧" "⟦ ρ ↦ Φ.nu, φ ↦ Φ.ek ⟧" >>= (`shouldBe` Right expected)
    it "skips an attribute of a side whose name ends with the 🌵 mark" $ do
      expected <- parseExpressionThrows "⟦ left🌵 ↦ ⟦ left🌵 ↦ Φ.ub, rq🌵 ↦ ∅, φ ↦ Φ.ar ⟧, right🌵 ↦ ⟦ φ ↦ Φ.se ⟧, φ ↦ ⟦ ρ ↦ ∅, λ ⤍ L_hn, on🌵 ↦ ⟦ Δ ⤍ 19- ⟧, left🌵 ↦ ξ.ρ.left🌵.φ, right🌵 ↦ ξ.ρ.right🌵.φ ⟧ ⟧"
      fork "L_hn" (Right (BtOne "19")) "⟦ left🌵 ↦ Φ.ub, rq🌵 ↦ ∅, φ ↦ Φ.ar ⟧" "⟦ φ ↦ Φ.se ⟧" >>= (`shouldBe` Right expected)
    it "binds the condition to the symbol it came down to, not to the bytes of that symbol" $ do
      expected <- parseExpressionThrows "⟦ left🌵 ↦ ⟦ φ ↦ Φ.re ⟧, right🌵 ↦ ⟦ φ ↦ Φ.dy( to ↦ Φ.ka ) ⟧, φ ↦ ⟦ ρ ↦ ∅, λ ⤍ L_uo, on🌵 ↦ ⟦ λ ⤍ 𝜎37 ⟧, left🌵 ↦ ξ.ρ.left🌵.φ, right🌵 ↦ ξ.ρ.right🌵.φ ⟧ ⟧"
      fork "L_uo" (Left 37) "⟦ φ ↦ Φ.re ⟧" "⟦ φ ↦ Φ.dy( to ↦ Φ.ka ) ⟧" >>= (`shouldBe` Right expected)
    it "takes as voids of a copy of the function the voids of the formations both sides bind its attribute to" $ do
      expected <- parseExpressionThrows "⟦ left🌵 ↦ ⟦ ke ↦ ⟦ ix ↦ ∅, φ ↦ Φ.qa ⟧ ⟧, right🌵 ↦ ⟦ ke ↦ ⟦ φ ↦ Φ.vu, ow ↦ ∅ ⟧ ⟧, ke ↦ ⟦ ρ ↦ ∅, λ ⤍ L_bj, ix ↦ ∅, ow ↦ ∅, on🌵 ↦ ⟦ Δ ⤍ 5E- ⟧, left🌵 ↦ ξ.ρ.left🌵.ke( ix ↦ ξ.ix ), right🌵 ↦ ξ.ρ.right🌵.ke( ow ↦ ξ.ow ) ⟧ ⟧"
      fork "L_bj" (Right (BtOne "5E")) "⟦ ke ↦ ⟦ ix ↦ ∅, φ ↦ Φ.qa ⟧ ⟧" "⟦ ke ↦ ⟦ φ ↦ Φ.vu, ow ↦ ∅ ⟧ ⟧" >>= (`shouldBe` Right expected)
    it "keeps one void of a copy of the function for a void both sides leave in its attribute" $ do
      expected <- parseExpressionThrows "⟦ left🌵 ↦ ⟦ ke ↦ ⟦ ix ↦ ∅ ⟧, φ ↦ Φ.ne ⟧, right🌵 ↦ ⟦ ke ↦ ⟦ ix ↦ ∅, φ ↦ Φ.ag ⟧ ⟧, ke ↦ ⟦ ρ ↦ ∅, λ ⤍ L_wy, ix ↦ ∅, on🌵 ↦ ⟦ Δ ⤍ 2F- ⟧, left🌵 ↦ ξ.ρ.left🌵.ke( ix ↦ ξ.ix ), right🌵 ↦ ξ.ρ.right🌵.ke( ix ↦ ξ.ix ) ⟧, φ ↦ ⟦ ρ ↦ ∅, λ ⤍ L_wy, on🌵 ↦ ⟦ Δ ⤍ 2F- ⟧, left🌵 ↦ ξ.ρ.left🌵.φ, right🌵 ↦ ξ.ρ.right🌵.φ ⟧ ⟧"
      fork "L_wy" (Right (BtOne "2F")) "⟦ ke ↦ ⟦ ix ↦ ∅ ⟧, φ ↦ Φ.ne ⟧" "⟦ ke ↦ ⟦ ix ↦ ∅, φ ↦ Φ.ag ⟧ ⟧" >>= (`shouldBe` Right expected)
    it "orders the voids of a copy of the function by the left side first" $ do
      expected <- parseExpressionThrows "⟦ left🌵 ↦ ⟦ ke ↦ ⟦ zo ↦ ∅, ab ↦ ∅ ⟧ ⟧, right🌵 ↦ ⟦ ke ↦ ⟦ mi ↦ ∅, ab ↦ ∅ ⟧ ⟧, ke ↦ ⟦ ρ ↦ ∅, λ ⤍ L_rc, zo ↦ ∅, ab ↦ ∅, mi ↦ ∅, on🌵 ↦ ⟦ λ ⤍ 𝜎61 ⟧, left🌵 ↦ ξ.ρ.left🌵.ke( zo ↦ ξ.zo, ab ↦ ξ.ab ), right🌵 ↦ ξ.ρ.right🌵.ke( mi ↦ ξ.mi, ab ↦ ξ.ab ) ⟧ ⟧"
      fork "L_rc" (Left 61) "⟦ ke ↦ ⟦ zo ↦ ∅, ab ↦ ∅ ⟧ ⟧" "⟦ ke ↦ ⟦ mi ↦ ∅, ab ↦ ∅ ⟧ ⟧" >>= (`shouldBe` Right expected)
    it "takes no ρ of the formation a side binds an attribute to as a void of a copy of the function" $ do
      expected <- parseExpressionThrows "⟦ left🌵 ↦ ⟦ ke ↦ ⟦ ρ ↦ ∅, ux ↦ ∅ ⟧ ⟧, right🌵 ↦ ⟦ ke ↦ ⟦ ρ ↦ ∅, ux ↦ ∅, φ ↦ Φ.sl ⟧ ⟧, ke ↦ ⟦ ρ ↦ ∅, λ ⤍ L_tp, ux ↦ ∅, on🌵 ↦ ⟦ Δ ⤍ 6B- ⟧, left🌵 ↦ ξ.ρ.left🌵.ke( ux ↦ ξ.ux ), right🌵 ↦ ξ.ρ.right🌵.ke( ux ↦ ξ.ux ) ⟧ ⟧"
      fork "L_tp" (Right (BtOne "6B")) "⟦ ke ↦ ⟦ ρ ↦ ∅, ux ↦ ∅ ⟧ ⟧" "⟦ ke ↦ ⟦ ρ ↦ ∅, ux ↦ ∅, φ ↦ Φ.sl ⟧ ⟧" >>= (`shouldBe` Right expected)
    it "hands the voids of a copy of the function to a side binding its attribute to no formation" $ do
      expected <- parseExpressionThrows "⟦ left🌵 ↦ ⟦ ke ↦ Φ.ob ⟧, right🌵 ↦ ⟦ ke ↦ ⟦ ux ↦ ∅, φ ↦ ξ.ux ⟧ ⟧, ke ↦ ⟦ ρ ↦ ∅, λ ⤍ L_ga, ux ↦ ∅, on🌵 ↦ ⟦ Δ ⤍ 0C- ⟧, left🌵 ↦ ξ.ρ.left🌵.ke( ux ↦ ξ.ux ), right🌵 ↦ ξ.ρ.right🌵.ke( ux ↦ ξ.ux ) ⟧ ⟧"
      fork "L_ga" (Right (BtOne "0C")) "⟦ ke ↦ Φ.ob ⟧" "⟦ ke ↦ ⟦ ux ↦ ∅, φ ↦ ξ.ux ⟧ ⟧" >>= (`shouldBe` Right expected)
    it "takes no void of an attribute of a side whose name ends with the 🌵 mark" $ do
      expected <- parseExpressionThrows "⟦ left🌵 ↦ ⟦ ke ↦ ⟦ left🌵 ↦ ∅, ux ↦ ∅ ⟧ ⟧, right🌵 ↦ ⟦ ke ↦ Φ.ob ⟧, ke ↦ ⟦ ρ ↦ ∅, λ ⤍ L_md, ux ↦ ∅, on🌵 ↦ ⟦ Δ ⤍ 71- ⟧, left🌵 ↦ ξ.ρ.left🌵.ke( ux ↦ ξ.ux ), right🌵 ↦ ξ.ρ.right🌵.ke( ux ↦ ξ.ux ) ⟧ ⟧"
      fork "L_md" (Right (BtOne "71")) "⟦ ke ↦ ⟦ left🌵 ↦ ∅, ux ↦ ∅ ⟧ ⟧" "⟦ ke ↦ Φ.ob ⟧" >>= (`shouldBe` Right expected)
    it "applies nothing to a side binding the attribute of a copy of the function to a formation with no void" $ do
      expected <- parseExpressionThrows "⟦ left🌵 ↦ ⟦ ke ↦ ⟦ φ ↦ Φ.lo ⟧ ⟧, right🌵 ↦ ⟦ ke ↦ ⟦ ev ↦ ∅ ⟧ ⟧, ke ↦ ⟦ ρ ↦ ∅, λ ⤍ L_fz, ev ↦ ∅, on🌵 ↦ ⟦ Δ ⤍ 3A- ⟧, left🌵 ↦ ξ.ρ.left🌵.ke, right🌵 ↦ ξ.ρ.right🌵.ke( ev ↦ ξ.ev ) ⟧ ⟧"
      fork "L_fz" (Right (BtOne "3A")) "⟦ ke ↦ ⟦ φ ↦ Φ.lo ⟧ ⟧" "⟦ ke ↦ ⟦ ev ↦ ∅ ⟧ ⟧" >>= (`shouldBe` Right expected)
    it "hands the voids of a copy of the function to a side that does not bind its attribute" $ do
      expected <- parseExpressionThrows "⟦ left🌵 ↦ ⟦ ke ↦ ⟦ ev ↦ ∅, jo ↦ ∅ ⟧ ⟧, right🌵 ↦ ⟦ φ ↦ Φ.ty ⟧, ke ↦ ⟦ ρ ↦ ∅, λ ⤍ L_pu, ev ↦ ∅, jo ↦ ∅, on🌵 ↦ ⟦ Δ ⤍ 5C- ⟧, left🌵 ↦ ξ.ρ.left🌵.ke( ev ↦ ξ.ev, jo ↦ ξ.jo ), right🌵 ↦ ξ.ρ.right🌵.ke( ev ↦ ξ.ev, jo ↦ ξ.jo ) ⟧, φ ↦ ⟦ ρ ↦ ∅, λ ⤍ L_pu, on🌵 ↦ ⟦ Δ ⤍ 5C- ⟧, left🌵 ↦ ξ.ρ.left🌵.φ, right🌵 ↦ ξ.ρ.right🌵.φ ⟧ ⟧"
      fork "L_pu" (Right (BtOne "5C")) "⟦ ke ↦ ⟦ ev ↦ ∅, jo ↦ ∅ ⟧ ⟧" "⟦ φ ↦ Φ.ty ⟧" >>= (`shouldBe` Right expected)
    it "takes the voids of the formation an attribute both sides alias as voids of its copy of the function" $ do
      expected <- parseExpressionThrows "⟦ left🌵 ↦ ⟦ wa ↦ ⟦ ov ↦ ∅, φ ↦ ξ.ov ⟧, ky ↦ ξ.wa ⟧, right🌵 ↦ ⟦ wa ↦ ⟦ ov ↦ ∅, ip ↦ ∅, φ ↦ ξ.ip ⟧, ky ↦ ξ.wa ⟧, wa ↦ ⟦ ρ ↦ ∅, λ ⤍ L_ko, ov ↦ ∅, ip ↦ ∅, on🌵 ↦ ⟦ λ ⤍ 𝜎14 ⟧, left🌵 ↦ ξ.ρ.left🌵.wa( ov ↦ ξ.ov ), right🌵 ↦ ξ.ρ.right🌵.wa( ov ↦ ξ.ov, ip ↦ ξ.ip ) ⟧, ky ↦ ⟦ ρ ↦ ∅, λ ⤍ L_ko, ov ↦ ∅, ip ↦ ∅, on🌵 ↦ ⟦ λ ⤍ 𝜎14 ⟧, left🌵 ↦ ξ.ρ.left🌵.ky( ov ↦ ξ.ov ), right🌵 ↦ ξ.ρ.right🌵.ky( ov ↦ ξ.ov, ip ↦ ξ.ip ) ⟧ ⟧"
      fork "L_ko" (Left 14) "⟦ wa ↦ ⟦ ov ↦ ∅, φ ↦ ξ.ov ⟧, ky ↦ ξ.wa ⟧" "⟦ wa ↦ ⟦ ov ↦ ∅, ip ↦ ∅, φ ↦ ξ.ip ⟧, ky ↦ ξ.wa ⟧" >>= (`shouldBe` Right expected)
    it "takes the voids of the formation an attribute only the left side aliases as voids of its copy of the function" $ do
      expected <- parseExpressionThrows "⟦ left🌵 ↦ ⟦ fk ↦ ⟦ le ↦ ∅, ri ↦ ∅ ⟧, ik ↦ ξ.fk ⟧, right🌵 ↦ ⟦ φ ↦ Φ.dw ⟧, fk ↦ ⟦ ρ ↦ ∅, λ ⤍ L_vo, le ↦ ∅, ri ↦ ∅, on🌵 ↦ ⟦ λ ⤍ 𝜎22 ⟧, left🌵 ↦ ξ.ρ.left🌵.fk( le ↦ ξ.le, ri ↦ ξ.ri ), right🌵 ↦ ξ.ρ.right🌵.fk( le ↦ ξ.le, ri ↦ ξ.ri ) ⟧, ik ↦ ⟦ ρ ↦ ∅, λ ⤍ L_vo, le ↦ ∅, ri ↦ ∅, on🌵 ↦ ⟦ λ ⤍ 𝜎22 ⟧, left🌵 ↦ ξ.ρ.left🌵.ik( le ↦ ξ.le, ri ↦ ξ.ri ), right🌵 ↦ ξ.ρ.right🌵.ik( le ↦ ξ.le, ri ↦ ξ.ri ) ⟧, φ ↦ ⟦ ρ ↦ ∅, λ ⤍ L_vo, on🌵 ↦ ⟦ λ ⤍ 𝜎22 ⟧, left🌵 ↦ ξ.ρ.left🌵.φ, right🌵 ↦ ξ.ρ.right🌵.φ ⟧ ⟧"
      fork "L_vo" (Left 22) "⟦ fk ↦ ⟦ le ↦ ∅, ri ↦ ∅ ⟧, ik ↦ ξ.fk ⟧" "⟦ φ ↦ Φ.dw ⟧" >>= (`shouldBe` Right expected)
    it "follows a chain of aliases down to the formation it ends in" $ do
      expected <- parseExpressionThrows "⟦ left🌵 ↦ ⟦ φ ↦ Φ.gu ⟧, right🌵 ↦ ⟦ oq ↦ ξ.ha, ha ↦ ξ.ym, ym ↦ ⟦ qe ↦ ∅ ⟧ ⟧, φ ↦ ⟦ ρ ↦ ∅, λ ⤍ L_bx, on🌵 ↦ ⟦ Δ ⤍ 4D- ⟧, left🌵 ↦ ξ.ρ.left🌵.φ, right🌵 ↦ ξ.ρ.right🌵.φ ⟧, oq ↦ ⟦ ρ ↦ ∅, λ ⤍ L_bx, qe ↦ ∅, on🌵 ↦ ⟦ Δ ⤍ 4D- ⟧, left🌵 ↦ ξ.ρ.left🌵.oq( qe ↦ ξ.qe ), right🌵 ↦ ξ.ρ.right🌵.oq( qe ↦ ξ.qe ) ⟧, ha ↦ ⟦ ρ ↦ ∅, λ ⤍ L_bx, qe ↦ ∅, on🌵 ↦ ⟦ Δ ⤍ 4D- ⟧, left🌵 ↦ ξ.ρ.left🌵.ha( qe ↦ ξ.qe ), right🌵 ↦ ξ.ρ.right🌵.ha( qe ↦ ξ.qe ) ⟧, ym ↦ ⟦ ρ ↦ ∅, λ ⤍ L_bx, qe ↦ ∅, on🌵 ↦ ⟦ Δ ⤍ 4D- ⟧, left🌵 ↦ ξ.ρ.left🌵.ym( qe ↦ ξ.qe ), right🌵 ↦ ξ.ρ.right🌵.ym( qe ↦ ξ.qe ) ⟧ ⟧"
      fork "L_bx" (Right (BtOne "4D")) "⟦ φ ↦ Φ.gu ⟧" "⟦ oq ↦ ξ.ha, ha ↦ ξ.ym, ym ↦ ⟦ qe ↦ ∅ ⟧ ⟧" >>= (`shouldBe` Right expected)
    it "leaves a circle of aliases as it is" $ do
      expected <- parseExpressionThrows "⟦ left🌵 ↦ ⟦ ec ↦ ξ.ul, ul ↦ ξ.ec ⟧, right🌵 ↦ ⟦ ec ↦ ⟦ ah ↦ ∅ ⟧ ⟧, ec ↦ ⟦ ρ ↦ ∅, λ ⤍ L_jt, ah ↦ ∅, on🌵 ↦ ⟦ Δ ⤍ 0E- ⟧, left🌵 ↦ ξ.ρ.left🌵.ec( ah ↦ ξ.ah ), right🌵 ↦ ξ.ρ.right🌵.ec( ah ↦ ξ.ah ) ⟧, ul ↦ ⟦ ρ ↦ ∅, λ ⤍ L_jt, on🌵 ↦ ⟦ Δ ⤍ 0E- ⟧, left🌵 ↦ ξ.ρ.left🌵.ul, right🌵 ↦ ξ.ρ.right🌵.ul ⟧ ⟧"
      fork "L_jt" (Right (BtOne "0E")) "⟦ ec ↦ ξ.ul, ul ↦ ξ.ec ⟧" "⟦ ec ↦ ⟦ ah ↦ ∅ ⟧ ⟧" >>= (`shouldBe` Right expected)
    it "asks the copies of both sides for an attribute both bind to an attribute the fabricated formation lacks" $ do
      expected <- parseExpressionThrows "⟦ left🌵 ↦ ⟦ ky ↦ ξ.ub ⟧, right🌵 ↦ ⟦ ky ↦ ξ.ub ⟧, ky ↦ ⟦ ρ ↦ ∅, λ ⤍ L_ex, on🌵 ↦ ⟦ Δ ⤍ 2A- ⟧, left🌵 ↦ ξ.ρ.left🌵.ky, right🌵 ↦ ξ.ρ.right🌵.ky ⟧ ⟧"
      fork "L_ex" (Right (BtOne "2A")) "⟦ ky ↦ ξ.ub ⟧" "⟦ ky ↦ ξ.ub ⟧" >>= (`shouldBe` Right expected)
    it "asks the copies of both sides for an attribute they bind to two other attributes" $ do
      expected <- parseExpressionThrows "⟦ left🌵 ↦ ⟦ ma ↦ Φ.ro, ni ↦ Φ.su, ky ↦ ξ.ma ⟧, right🌵 ↦ ⟦ ma ↦ Φ.ro, ni ↦ Φ.su, ky ↦ ξ.ni ⟧, ma ↦ Φ.ro, ni ↦ Φ.su, ky ↦ ⟦ ρ ↦ ∅, λ ⤍ L_ud, on🌵 ↦ ⟦ Δ ⤍ 3B- ⟧, left🌵 ↦ ξ.ρ.left🌵.ky, right🌵 ↦ ξ.ρ.right🌵.ky ⟧ ⟧"
      fork "L_ud" (Right (BtOne "3B")) "⟦ ma ↦ Φ.ro, ni ↦ Φ.su, ky ↦ ξ.ma ⟧" "⟦ ma ↦ Φ.ro, ni ↦ Φ.su, ky ↦ ξ.ni ⟧" >>= (`shouldBe` Right expected)
    it "refuses a handwritten atom even when both paths forward its empty argument" $
      fork "L_fork" (Left 1) "⟦ λ ⤍ L_fork, n ↦ ∅, on🌵 ↦ ⟦ λ ⤍ 𝜎2 ⟧, left🌵 ↦ ξ.ρ.left🌵.p( n ↦ ξ.n ), right🌵 ↦ ξ.ρ.right🌵.p( n ↦ ξ.n ) ⟧" "⟦ n ↦ ∅ ⟧" >>= (`shouldBe` Left (Holding Lefthand AtLambda))
    it "tells that the left side has a datum" $
      fork "L_ax" (Right (BtOne "11")) "⟦ Δ ⤍ 4F- ⟧" "⟦ φ ↦ Φ.bu ⟧" >>= (`shouldBe` Left (Holding Lefthand AtDelta))
    it "tells that the left side has a λ function" $
      fork "L_cz" (Right (BtOne "07")) "⟦ λ ⤍ L_kp, φ ↦ Φ.ev ⟧" "⟦ φ ↦ Φ.ni ⟧" >>= (`shouldBe` Left (Holding Lefthand AtLambda))
    it "tells that the right side has a λ when it is a bare symbol" $
      fork "L_wq" (Left 83) "⟦ φ ↦ Φ.ju( ce ↦ ξ.zi ), zi ↦ Φ.ko ⟧" "⟦ λ ⤍ 𝜎329 ⟧" >>= (`shouldBe` Left (Holding Righthand AtLambda))
    it "tells that the right side is no formation" $
      fork "L_rt" (Right (BtOne "2D")) "⟦ φ ↦ Φ.mo ⟧" "Φ.gl.fy" >>= (`shouldBe` Left (Unformed Righthand))
    it "tells about the left side before the right one" $
      fork "L_ib" (Left 5) "Φ.vy" "⟦ Δ ⤍ 1A- ⟧" >>= (`shouldBe` Left (Unformed Lefthand))
