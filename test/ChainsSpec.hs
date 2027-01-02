{-# LANGUAGE OverloadedStrings #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module ChainsSpec where

import AST
import Chains (Chains, chained, copying, dotted, follow, planted, renamed, rounds, started, unfired)
import Control.Exception (evaluate)
import Control.Monad (foldM)
import Data.Int (Int64)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import System.Mem (getAllocationCounter)
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn, shouldSatisfy)

spec :: Spec
spec = do
  rounding
  chainTraversal
  where
    datum :: String -> Expression
    datum byte = ExFormation [BiDelta (BtOne byte)]
    argument :: Expression -> Argument
    argument = ArTau (AtLabel "ka")
    body :: Expression -> Expression
    body = ExApplication (ExDispatch ExRoot (AtLabel "mu")) . argument
    call :: Expression -> Expression
    call =
      ExApplication
        (ExFormation [BiVoid (AtLabel "ka"), BiTau AtPhi (body (ExDispatch ExXi (AtLabel "ka")))])
        . argument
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
    rounding =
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
              atom index =
                ExFormation
                  [BiTau (AtLabel "n") (ExFormation [BiLambda (FnSymbol index)]), BiLambda (Function "L_zu")]
              answers :: Int -> IO ()
              answers index = planted chains "L_zu" (atom index) (atom (succ index)) (atom (succ index))
          mapM_ answers [4, 5, 6]
          rounds chains 0 [atom 6, atom 5, atom 4] (atom 7) `shouldReturn` Just (atom 6)
        it "takes a copy a neighbour made at the same place for no round" $ do
          chains <- chained
          let atom :: Int -> Expression
              atom index =
                ExFormation
                  [BiTau (AtLabel "k") (ExFormation [BiLambda (FnSymbol index)]), BiLambda (Function "L_yo")]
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
        it "keeps both places of a call one body holds twice" $ do
          chains <- chained
          let first' :: Expression
              first' = ExDispatch ExRoot (AtLabel "wi")
              second' :: Expression
              second' = ExDispatch ExRoot (AtLabel "yu")
              third :: Expression
              third = ExDispatch ExRoot (AtLabel "xo")
              pair :: Expression -> Expression -> Expression
              pair left right =
                ExApplication
                  (ExApplication (ExDispatch ExRoot (AtLabel "nu")) (ArTau (AtLabel "le") (body left)))
                  (ArTau (AtLabel "ri") (body right))
              code :: Binding
              code = BiTau AtPhi (pair (ExDispatch ExXi (AtLabel "ka")) (ExDispatch ExXi (AtLabel "ka")))
              called' :: Expression -> Expression
              called' = ExApplication (ExFormation [BiVoid (AtLabel "ka"), code]) . argument
              copy' :: Expression -> Expression
              copy' arg = ExFormation [BiTau (AtLabel "ka") arg, code]
              turned :: Expression -> Expression -> Expression -> IO ()
              turned maker left right = do
                dotted chains False (ExDispatch (copy' maker) AtPhi) (pair left right)
                follow (const Nothing) chains (body right) (called' right)
                copying chains (called' right) (copy' right)
          started chains ExRoot (called' first')
          copying chains (called' first') (copy' first')
          turned first' second' second'
          turned second' first' third
          rounds chains 0 [copy' second', copy' first'] (copy' third) `shouldReturn` Just (copy' second')
    chainTraversal = do
      describe "dotted" $
        it "walks a value holding the level below it twice as a graph and not as a tree" $ do
          let doubled :: Expression -> Expression
              doubled inner =
                ExApplication
                  (ExApplication (ExDispatch ExRoot (AtLabel "ny")) (ArTau (AtLabel "lo") inner))
                  (ArTau (AtLabel "re") inner)
              spent :: Int -> IO Int64
              spent depth = do
                chains <- chained
                object <- evaluate (iterate doubled (datum "6C") !! depth)
                redex <- evaluate (ExDispatch (ExFormation [BiTau (AtLabel "va") object]) (AtLabel "va"))
                opening <- getAllocationCounter
                dotted chains False redex object
                closing <- getAllocationCounter
                pure (opening - closing)
          small <- spent 7
          large <- spent 14
          large `shouldSatisfy` (< 10 * small)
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
