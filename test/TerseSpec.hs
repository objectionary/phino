{-# LANGUAGE OverloadedStrings #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module TerseSpec (spec) where

import AST
import Control.Monad (forM_)
import Data.ByteString qualified as BS
import Data.IORef (newIORef)
import Deps (Evaluation (..), Judgment (Morphing), standing)
import Fixtures (recordedTerse, withTemp)
import System.IO (IOMode (WriteMode), withFile)
import System.Timeout (timeout)
import Terse (Dialect (..), emptyTerse, endTerse, saveTerse)
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)

spec :: Spec
spec =
  describe "saveTerse" $ do
    let dispatch :: Expression -> Expression
        dispatch term = ExDispatch term (AtLabel "дно")
        called :: Expression -> Expression
        called = ExApplication (ExDispatch ExRoot (AtLabel "щука")) . ArTau (AtLabel "ёж")
        five :: Bytes
        five = BtMany ["40", "14", "00", "00", "00", "00", "00", "00"]
    forM_
      [ ("names the λ function that minted a symbol after its operands", [EvFiring 1 "L_ф" Morphing ExRoot, EvMinted 2 91 [Left 37, Right five]], "𝜎2 ≔ L_ф( 𝜎1, 5.0 )\n")
      , ("names the outer λ function once the inner firing is over", [EvFiring 1 "L_ф" Morphing ExRoot, EvFiring 2 "L_ю" Morphing ExRoot, EvMinted 2 91 []], "𝜎1 ≔ L_ф\n")
      , ("writes a datum of any length but eight as bytes", [EvSymbolized 4 17 (BtMany ["0A", "0B"])], "𝜎1 ≔ 0A-0B\n")
      , ("spells the condition of a join by its value", [EvJoined 3 (Left "𝛿7") (Left 6) 40 (12, 11) Nothing Nothing], "𝜎4 ≔ 𝜎1 ? 𝜎2 : 𝜎3\n")
      , ("writes ⊥ for the side of a join that raises", [EvJoined 3 (Left "𝛿7") (Left 6) 40 (12, 39) (Just 39) Nothing], "𝜎3 ≔ 𝜎1 ? 𝜎2 : ⊥\n")
      , ("writes a dispatch off a symbol", [EvOpaqued 2 8 (dispatch (standing 3))], "𝜎2 ≔ 𝜎1.дно\n")
      , ("writes the call a cut answered", [EvLooped 2 Morphing ExRoot ExRoot (Just (77, called (standing 5)))], "𝜎2 ≔ looped Φ.щука( ёж ↦ 𝜎1 )\n")
      , ("writes the call a defer line put off", [EvDeferred 2 77 Morphing ExRoot (Just (called (standing 5))) ExRoot], "𝜎2 ≔ deferred Φ.щука( ёж ↦ 𝜎1 )\n")
      , ("writes a copy decorating a symbol as that symbol", [EvFed 2 77 (called (ExFormation [BiTau AtPhi (standing 5), BiTau (AtLabel "х") ExRoot]))], "𝜎2 ≔ Φ.щука( ёж ↦ 𝜎1 )\n")
      , ("writes a copy of a number as that number", [EvFed 2 77 (called (ExFormation [BiTau AtPhi (ExApplication (BaseObject "bytes") (ArTau AtPhi (ExFormation [BiDelta five])))]))], "𝜎1 ≔ Φ.щука( ёж ↦ 5.0 )\n")
      , ("spells back a name inside a name", [EvShared 1 (ExMeta "n·1") (dispatch (standing 5)), EvShared 1 (ExMeta "n·2") (called (ExMeta "n·1")), EvFed 2 77 (dispatch (ExMeta "n·2"))], "𝜎2 ≔ Φ.щука( ёж ↦ 𝜎1.дно ).дно\n")
      , ("defines a symbol only a renaming made", [EvSymbolized 2 20 five, EvRenamed 2 ExRoot ExRoot ExRoot [(20, 31)]], "𝜎1 ≔ 5.0\n𝜎2 ≔ 5.0\n")
      , ("defines no symbol a renaming paired with one of the program", [EvSymbolized 2 20 five, EvRenamed 2 ExRoot ExRoot ExRoot [(20, 4)]], "𝜎1 ≔ 5.0\n")
      , ("writes nothing for a cut that made no symbol", [EvLooped 2 Morphing ExRoot ExRoot Nothing], "")
      ]
      ( \(desc, records, expected) ->
          it desc $
            (snd <$> recordedTerse (forM_ records)) `shouldReturn` expected
      )
    it "walks every distinct part once in a term holding the level below it twice" $ do
      cursor <- newIORef emptyTerse
      let deep :: Expression
          deep = iterate (\inner -> ExFormation [BiTau AtRho inner, BiTau (AtLabel "x") inner]) (dispatch (standing 5)) !! 60
          dialect :: Dialect
          dialect = Dialect "" "" "" (\_ origin -> pure (show (sum (length . symbols <$> origin))))
      done <- timeout 10000000 $
        withTemp "phino-terse-.txt" BS.empty $ \path ->
          withFile path WriteMode $ \handle -> do
            saveTerse handle cursor dialect (EvFed 2 77 deep)
            endTerse handle cursor dialect
      done `shouldBe` Just ()
