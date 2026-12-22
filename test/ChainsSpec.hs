{-# LANGUAGE OverloadedStrings #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module ChainsSpec where

import AST
import Chains (Chains, chained, copying, dotted, follow, planted, renamed, rounds, started, unfired)
import Control.Monad (foldM)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)

spec :: Spec
spec = do
  describe "rounds" $ do
    it "finds no round of a formation nothing was entered before" $ do
      chains <- chained
      rounds chains 0 [] (copy (datum "3F")) `shouldReturn` Nothing
    it "finds the very formation entered before" $ do
      chains <- chained
      rounds chains 0 [copy (datum "71")] (copy (datum "71")) `shouldReturn` Just (copy (datum "71"))
    it "lets the very formation in as many times as it is allowed" $ do
      chains <- chained
      rounds chains 2 (replicate 2 (copy (datum "0A"))) (copy (datum "0A")) `shouldReturn` Nothing
    it "takes a copy made where the copy that made it was made for one more round" $ do
      chains <- chained
      made <- called chains 3
      rounds chains 0 (NE.tail made) (NE.head made) `shouldReturn` Just (made NE.!! 1)
    it "takes the first copy made inside another one for no round" $ do
      chains <- chained
      made <- called chains 2
      rounds chains 0 (NE.tail made) (NE.head made) `shouldReturn` Nothing
    it "counts the rounds a recursion is allowed" $ do
      chains <- chained
      made <- called chains 5
      found <- mapM (\allowed -> rounds chains allowed (NE.tail made) (NE.head made)) [2, 3, 4]
      found `shouldBe` [Just (made NE.!! 2), Just (made NE.!! 3), Nothing]
    it "takes calls nested by hand for no round" $ do
      chains <- chained
      started chains ExRoot (call (call (datum "C4")))
      copying chains (call (datum "C4")) (copy (datum "C4"))
      copying chains (call (call (datum "C4"))) (copy (call (datum "C4")))
      rounds chains 0 [copy (call (datum "C4"))] (copy (datum "C4")) `shouldReturn` Nothing
    it "takes a copy an atom answered with every round for one more round" $ do
      chains <- chained
      let atom :: Int -> Expression
          atom index = ExFormation [BiTau (AtLabel "n") (ExFormation [BiLambda (FnSymbol index)]), BiLambda (Function "L_zu")]
          answers :: Int -> IO ()
          answers index = planted chains "L_zu" (atom index) (atom (succ index)) (atom (succ index))
      mapM_ answers [4, 5, 6]
      rounds chains 0 [atom 6, atom 5, atom 4] (atom 7) `shouldReturn` Just (atom 6)
    it "takes a copy a neighbour made at the same place for no round" $ do
      chains <- chained
      let atom :: Int -> Expression
          atom index = ExFormation [BiTau (AtLabel "k") (ExFormation [BiLambda (FnSymbol index)]), BiLambda (Function "L_yo")]
          answers :: Int -> Int -> IO ()
          answers maker index = planted chains "L_yo" (atom maker) (atom index) (atom index)
      mapM_ (uncurry answers) [(11, 12), (11, 13), (12, 14), (13, 15)]
      rounds chains 0 [atom 14] (atom 15) `shouldReturn` Nothing
    it "takes a formation without its λ for the formation that holds it" $ do
      chains <- chained
      let whole :: Expression
          whole = ExFormation [BiTau (AtLabel "wo") (datum "19"), BiLambda (Function "L_ix")]
          bare :: Expression
          bare = ExFormation [BiTau (AtLabel "wo") (datum "19")]
      unfired chains whole bare
      rounds chains 0 [whole] bare `shouldReturn` Just whole
  describe "follow" $
    it "hands the place of a term on to what it was rewritten to" $ do
      chains <- chained
      made <- called chains 3
      follow (const Nothing) chains (NE.head made) (copy (datum "E8"))
      rounds chains 0 (NE.tail made) (copy (datum "E8")) `shouldReturn` Just (made NE.!! 1)
  describe "renamed" $
    it "takes the answer of the memo for one made by the firing that took it" $ do
      chains <- chained
      made <- called chains 3
      renamed (const Nothing) chains (made NE.!! 1) (NE.head made) (copy (datum "5D"))
      rounds chains 0 (NE.tail made) (copy (datum "5D")) `shouldReturn` Just (made NE.!! 1)
  where
    datum :: String -> Expression
    datum byte = ExFormation [BiDelta (BtOne byte)]
    argument :: Expression -> Argument
    argument = ArTau (AtLabel "ka")
    body :: Expression -> Expression
    body = ExApplication (ExDispatch ExRoot (AtLabel "mu")) . argument
    call :: Expression -> Expression
    call = ExApplication (ExFormation [BiVoid (AtLabel "ka"), BiTau AtPhi (body (ExDispatch ExXi (AtLabel "ka")))]) . argument
    copy :: Expression -> Expression
    copy arg = ExFormation [BiTau (AtLabel "ka") arg, BiTau AtPhi (body (ExDispatch ExXi (AtLabel "ka")))]
    called :: Chains -> Int -> IO (NonEmpty Expression)
    called chains count = do
      started chains ExRoot (call (value 0))
      copying chains (call (value 0)) (copy (value 0))
      foldM again (copy (value 0) :| []) [1 .. pred count]
      where
        value :: Int -> Expression
        value index = iterate (`ExDispatch` AtLabel "ti") ExRoot !! index
        again :: NonEmpty Expression -> Int -> IO (NonEmpty Expression)
        again made index = do
          dotted chains False (ExDispatch (NE.head made) AtPhi) (body (value index))
          follow (const Nothing) chains (body (value index)) (call (value index))
          copying chains (call (value index)) (copy (value index))
          pure (NE.cons (copy (value index)) made)
