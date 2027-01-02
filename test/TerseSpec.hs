{-# LANGUAGE OverloadedStrings #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module TerseSpec (spec) where

import AST
import Control.Monad (forM_)
import Data.ByteString qualified as BS
import Data.IORef (newIORef)
import Data.Text qualified as T
import Data.Time (utc, utcToZonedTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Deps
  ( Evaluation (..)
  , Header (Header)
  , Judgment (Morphing)
  , World (World)
  , committed
  , standing
  )
import Fixtures (recordedTerse, withTemp)
import System.IO (IOMode (WriteMode), withFile)
import System.Timeout (timeout)
import Terse (Dialect (..), draftTerse, emptyTerse, endTerse)
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)

spec :: Spec
spec =
  describe "saveTerse" $ do
    forM_
      ( firingEvents
          ++ formationAndSymbolEvents
          ++ openingEvents
      )
      ( \(desc, records, expected) ->
          it desc $
            (snd <$> recordedTerse (forM_ records)) `shouldReturn` expected
      )
    it "walks every distinct part once in a term holding the level below it twice" $ do
      cursor <- newIORef emptyTerse
      let deep :: Expression
          deep =
            iterate
              (\inner -> ExFormation [BiTau AtRho inner, BiTau (AtLabel "x") inner])
              (dispatch (standing 5))
              !! 60
          dialect :: Dialect
          dialect = Dialect "" "" "" (\_ _ -> pure "") (\_ origin -> pure (show (sum (length . symbols <$> origin))))
      done <- timeout 10000000 $
        withTemp "phino-terse-.txt" BS.empty $ \path ->
          withFile path WriteMode $ \handle -> do
            committed (draftTerse handle cursor dialect) (EvFed 2 77 deep)
            endTerse handle cursor dialect
      done `shouldBe` Just ()
  where
    dispatch :: Expression -> Expression
    dispatch term = ExDispatch term (AtLabel "дно")
    called :: Expression -> Expression
    called = ExApplication (ExDispatch ExRoot (AtLabel "щука")) . ArTau (AtLabel "ёж")
    header :: Expression -> Evaluation
    header =
      EvHeader
        ( Header
            "0.0.183"
            Nothing
            (utcToZonedTime utc (posixSecondsToUTCTime 0))
            ["morph"]
            (World Nothing 1 1 1 1)
            Nothing
        )
        ExRoot
    passed :: T.Text -> Expression -> Expression -> Expression
    passed name value term = ExApplication term (ArTau (AtLabel name) value)
    five :: Bytes
    five = BtMany ["40", "14", "00", "00", "00", "00", "00", "00"]
    firingEvents =
      [
        ( "names the λ function that minted a symbol after its operands"
        , [EvFiring 1 "L_ф" Morphing ExRoot, EvMinted 2 91 [Left 37, Right five]]
        , "𝜎2 ≔ L_ф(𝜎1, 5.0)\n"
        )
      ,
        ( "names the outer λ function once the inner firing is over"
        , [EvFiring 1 "L_ф" Morphing ExRoot, EvFiring 2 "L_ю" Morphing ExRoot, EvMinted 2 91 []]
        , "𝜎1 ≔ L_ф\n"
        )
      ,
        ( "writes a datum of any length but eight as bytes"
        , [EvSymbolized 4 17 (BtMany ["0A", "0B"])]
        , "𝜎1 ≔ 0A-0B\n"
        )
      ,
        ( "spells the condition of a join by its value"
        , [EvJoined 3 (Left "𝛿7") (Left 6) 40 (12, 11) Nothing Nothing]
        , "𝜎4 ≔ 𝜎1 ? 𝜎2 : 𝜎3\n"
        )
      ,
        ( "writes ⊥ for the side of a join that raises"
        , [EvJoined 3 (Left "𝛿7") (Left 6) 40 (12, 39) (Just 39) Nothing]
        , "𝜎3 ≔ 𝜎1 ? 𝜎2 : ⊥\n"
        )
      , ("writes a dispatch off a symbol", [EvOpaqued 2 8 (dispatch (standing 3))], "𝜎2 ≔ 𝜎1.дно\n")
      ,
        ( "writes the call a cut answered"
        , [EvLooped 2 Morphing ExRoot ExRoot (Just (77, called (standing 5)))]
        , "𝜎2 ≔ looped Φ.щука(ёж ↦ 𝜎1)\n"
        )
      ,
        ( "writes the call a defer line put off"
        , [EvDeferred 2 77 Morphing ExRoot (Just (called (standing 5))) ExRoot]
        , "𝜎2 ≔ deferred Φ.щука(ёж ↦ 𝜎1)\n"
        )
      ]
    formationAndSymbolEvents =
      [
        ( "writes a formation with nothing between its brackets and its bindings"
        ,
          [ EvFed
              2
              77
              (called (ExFormation [BiLambda (Function "L_ы"), BiTau (AtLabel "х") (called (ExFormation []))]))
          ]
        , "𝜎1 ≔ Φ.щука(ёж ↦ ⟦λ ⤍ L_ы, х ↦ Φ.щука(ёж ↦ ⟦⟧)⟧)\n"
        )
      ,
        ( "writes a copy decorating a symbol as that symbol"
        , [EvFed 2 77 (called (ExFormation [BiTau AtPhi (standing 5), BiTau (AtLabel "х") ExRoot]))]
        , "𝜎2 ≔ Φ.щука(ёж ↦ 𝜎1)\n"
        )
      ,
        ( "writes a copy of a number as that number"
        ,
          [ EvFed
              2
              77
              ( called
                  ( ExFormation
                      [BiTau AtPhi (ExApplication (BaseObject "bytes") (ArTau AtPhi (ExFormation [BiDelta five])))]
                  )
              )
          ]
        , "𝜎1 ≔ Φ.щука(ёж ↦ 5.0)\n"
        )
      ,
        ( "spells back a name inside a name"
        ,
          [ EvShared 1 (ExMeta "n·1") (dispatch (standing 5))
          , EvShared 1 (ExMeta "n·2") (called (ExMeta "n·1"))
          , EvFed 2 77 (dispatch (ExMeta "n·2"))
          ]
        , "𝜎2 ≔ Φ.щука(ёж ↦ 𝜎1.дно).дно\n"
        )
      ,
        ( "defines a symbol only a renaming made"
        , [EvSymbolized 2 20 five, EvRenamed 2 (Just ExRoot) ExRoot (Just ExRoot) [(20, 31)]]
        , "𝜎1 ≔ 5.0\n𝜎2 ≔ 5.0\n"
        )
      ,
        ( "defines no symbol a renaming paired with one of the program"
        , [EvSymbolized 2 20 five, EvRenamed 2 (Just ExRoot) ExRoot (Just ExRoot) [(20, 4)]]
        , "𝜎1 ≔ 5.0\n"
        )
      ]
    openingEvents =
      [
        ( "opens with the call under its attributes and numbers its arguments first"
        ,
          [ header (dispatch (passed "n" (standing 5) (called (standing 8))))
          , EvOpaqued 2 12 (dispatch (standing 5))
          ]
        , "щука(𝜎1, 𝜎2):\n𝜎3 ≔ 𝜎2.дно\n"
        )
      ,
        ( "opens with the call an object decorates"
        , [header (ExFormation [BiTau AtPhi (dispatch (called (standing 8))), BiVoid AtRho])]
        , "щука(𝜎1):\n"
        )
      ,
        ( "opens with the path of a nested object and a datum"
        , [header (passed "ёж" (DataNumber five) (dispatch (dispatch ExRoot)))]
        , "дно.дно(5.0):\n"
        )
      ,
        ( "opens with one number for a symbol passed twice"
        , [header (passed "n" (standing 8) (called (standing 8)))]
        , "щука(𝜎1, 𝜎1):\n"
        )
      ,
        ( "drops the receiver from the call it opens with"
        , [header (ExApplication (called (standing 8)) (ArTau AtRho (standing 3)))]
        , "щука(𝜎1):\n"
        )
      ,
        ( "opens with no call where the locator points at a path"
        , [header (dispatch ExRoot), EvOpaqued 2 8 (dispatch (standing 3))]
        , "𝜎2 ≔ 𝜎1.дно\n"
        )
      , ("opens with no call where the locator points at a number", [header (DataNumber five)], "")
      ,
        ( "opens with no call where its head is no path"
        , [header (passed "n" (standing 8) (dispatch (called (standing 3))))]
        , ""
        )
      , ("writes nothing for a cut that made no symbol", [EvLooped 2 Morphing ExRoot ExRoot Nothing], "")
      ]
