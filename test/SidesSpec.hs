{-# LANGUAGE OverloadedStrings #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module SidesSpec where

import AST
import Control.Exception (evaluate)
import Data.Text qualified as T
import Sides
  ( Sides
  , Worth (..)
  , barren
  , behind
  , hopeless
  , late
  , minted
  , named
  , postponed
  , redubbed
  , ripe
  , shelved
  , sides
  , spelled
  , spelledBy
  , told
  , veiled
  , worths
  )
import System.Timeout (timeout)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = do
  postponedSides
  sideValues
  visibleSides

postponedSides :: Spec
postponedSides = do
  describe "postponed" $ do
    it "keeps the term waiting under the name it gives" $ do
      store <- sides
      name <- postponed store (ExDispatch ExXi (AtLabel "жу"))
      late store name >>= (`shouldBe` Just (ExDispatch ExXi (AtLabel "жу")))
    it "keeps nothing waiting under a name given before" $ do
      store <- sides
      _ <- minted store (ExDispatch ExXi (AtLabel "qw"))
      name <- postponed store (ExDispatch ExXi (AtLabel "qw"))
      late store name >>= (`shouldBe` Nothing)
  describe "ripe" $ do
    it "keeps the term waiting no more" $ do
      store <- sides
      name <- postponed store (ExDispatch ExXi (AtLabel "ñb"))
      ripe store name (ExFormation [BiVoid (AtLabel "kz")])
      late store name >>= (`shouldBe` Nothing)
    it "spells the name as the term it came to" $ do
      store <- sides
      name <- postponed store (ExDispatch ExXi (AtLabel "vd"))
      ripe store name (ExFormation [BiVoid (AtLabel "üp")])
      spelled store name >>= (`shouldBe` ExFormation [BiVoid (AtLabel "üp")])
  describe "minted" $
    it "spells back a term once named as a side of a fork" $ do
      store <- sides
      _ <- named store (ExDispatch ExXi (AtLabel "ňu"))
      name <- minted store (ExDispatch ExXi (AtLabel "ňu"))
      spelled store name >>= (`shouldBe` ExDispatch ExXi (AtLabel "ňu"))
  describe "redubbed" $ do
    let again :: (Sides -> IO Expression) -> (Sides -> Expression -> IO result) -> IO result
        again naming asking = do
          store <- sides
          before <- naming store
          after <- redubbed store before (ExDispatch ExXi (AtLabel "λø"))
          asking store after
    it "spells back the new name of an argument" $
      again (\store -> minted store (ExDispatch ExXi (AtLabel "жы"))) spelled
        >>= (`shouldBe` ExDispatch ExXi (AtLabel "λø"))
    it "keeps a postponed argument waiting under its new name" $
      again (\store -> postponed store (ExDispatch ExXi (AtLabel "ää"))) late
        >>= (`shouldBe` Just (ExDispatch ExXi (AtLabel "λø")))
    it "keeps the name of a side of a fork closed" $
      again
        (\store -> named store (ExDispatch ExXi (AtLabel "ßq")))
        (\store name -> (== name) <$> spelled store name)
        >>= (`shouldBe` True)
    it "keeps the name of an argument that came to another term and stayed so" $ do
      store <- sides
      name <- postponed store (ExDispatch ExXi (AtLabel "юг"))
      ripe store name (ExFormation [BiVoid (AtLabel "ñe")])
      redubbed store name (ExFormation [BiVoid (AtLabel "ñe")]) >>= (`shouldBe` name)

sideValues :: Spec
sideValues = do
  describe "worths" $ do
    let worth :: (Expression -> Bool) -> (Sides -> IO Expression) -> IO (Maybe Worth)
        worth normal naming = do
          store <- sides
          name <- naming store
          found <- worths normal store
          pure (case name of ExMeta text -> found text; _ -> Nothing)
    it "tells that a postponed name is still waiting" $
      worth (const True) (\store -> postponed store (ExDispatch ExXi (AtLabel "ёж")))
        >>= (`shouldBe` Just Waiting)
    it "tells the term a name given to an argument stands for" $
      worth (const True) (\store -> minted store (ExDispatch ExXi (AtLabel "λq")))
        >>= (`shouldBe` Just (Known (ExDispatch ExXi (AtLabel "λq"))))
    it "tells nothing of a name that stands for no normal form" $
      worth (const False) (\store -> minted store (ExDispatch ExXi (AtLabel "øz")))
        >>= (`shouldBe` Nothing)
    it "tells nothing of a name given to a side of a fork" $
      worth (const True) (\store -> named store (ExDispatch ExXi (AtLabel "щи"))) >>= (`shouldBe` Nothing)
    it "tells nothing of a postponed name found barren" $
      worth
        (const True)
        ( \store ->
            postponed store (ExDispatch ExXi (AtLabel "ĝu")) >>= \name -> name <$ (case name of ExMeta text -> barren store text; _ -> pure ())
        )
        >>= (`shouldBe` Nothing)
    it "tells nothing of a postponed name a join has shelved" $
      worth
        (const True)
        ( \store ->
            postponed store (ExDispatch ExXi (AtLabel "ŝi")) >>= \name -> name <$ (case name of ExMeta text -> shelved store text; _ -> pure ())
        )
        >>= (`shouldBe` Nothing)
  describe "hopeless" $ do
    let hope :: (Sides -> T.Text -> IO ()) -> IO Bool
        hope marking = do
          store <- sides
          name <- postponed store (ExDispatch ExXi (AtLabel "ŭk"))
          (case name of ExMeta text -> marking store text; _ -> pure ())
          hopeless store name
    it "holds for a name with no normal form" $
      hope barren >>= (`shouldBe` True)
    it "does not hold for a name a join has shelved" $
      hope shelved >>= (`shouldBe` False)
  describe "veiled" $ do
    let symbol :: Expression
        symbol = ExFormation [BiLambda (FnSymbol 7)]
    it "names a part that holds another one it was told of" $ do
      store <- sides
      let part :: Expression
          part = ExDispatch symbol (AtLabel "ïx")
          whole :: Expression
          whole = ExDispatch part (AtLabel "yч")
      (term, _) <- veiled store [whole, part] (ExFormation [BiTau (AtLabel "wж") whole])
      name <- minted store whole
      term `shouldBe` ExFormation [BiTau (AtLabel "wж") name]
    it "names no part that holds none of those it was told of" $ do
      store <- sides
      veiled store [symbol] (ExDispatch symbol (AtLabel "kо"))
        >>= (`shouldBe` (ExDispatch symbol (AtLabel "kо"), []))
  describe "spelledBy" $
    it "spells the name as what is made of the term it stands for" $ do
      store <- sides
      name <- minted store (ExDispatch ExXi (AtLabel "цк"))
      found <-
        spelledBy
          (\term -> pure (ExDispatch term (AtLabel "ß")))
          store
          (ExFormation [BiTau (AtLabel "оó") name])
      found
        `shouldBe` ExFormation [BiTau (AtLabel "оó") (ExDispatch (ExDispatch ExXi (AtLabel "цк")) (AtLabel "ß"))]

visibleSides :: Spec
visibleSides = do
  describe "spelled" $
    it "walks every distinct term once in a term holding the level below it twice" $ do
      let doubled :: Expression -> Expression
          doubled inner = ExFormation [BiTau AtRho inner, BiTau (AtLabel "x") inner]
          deep :: Expression -> Expression
          deep leaf = iterate doubled leaf !! 60
          arg :: Expression
          arg =
            ExApplication
              (ExDispatch ExRoot (AtLabel "f"))
              (ArTau (AtLabel "a") (ExDispatch ExRoot (AtLabel "g")))
      store <- sides
      name <- minted store arg
      found <- timeout 10000000 (hashExpression <$> spelled store (deep name))
      found `shouldBe` Just (hashExpression (deep arg))
  describe "behind" $ do
    it "tells of the name behind another name before that other one" $ do
      store <- sides
      inner <- minted store (ExDispatch ExXi (AtLabel "ящ"))
      outer <- minted store (ExDispatch inner (AtLabel "ö"))
      found <- behind id store [ExFormation [BiTau (AtLabel "wé") outer]]
      found
        `shouldBe` [ (inner, ExDispatch ExXi (AtLabel "ящ"), ExDispatch ExXi (AtLabel "ящ"))
                   , (outer, ExDispatch inner (AtLabel "ö"), ExDispatch inner (AtLabel "ö"))
                   ]
    it "keeps the term a line spelled apart from the one the name came to" $ do
      store <- sides
      name <- postponed store (ExDispatch ExXi (AtLabel "йk"))
      _ <- told (\_ _ -> False) store name (ExDispatch ExXi (AtLabel "йk"))
      ripe store name (ExFormation [BiVoid (AtLabel "ûm")])
      found <- behind id store [name]
      found `shouldBe` [(name, ExDispatch ExXi (AtLabel "йk"), ExFormation [BiVoid (AtLabel "ûm")])]
    it "walks every distinct term once in names holding the one before twice" $ do
      let wrapped :: Sides -> Int -> Expression -> IO Expression
          wrapped _ 0 inner = pure inner
          wrapped store left inner =
            minted store (ExFormation [BiTau AtRho inner, BiTau (AtLabel "ґ") inner])
              >>= wrapped store (left - 1)
      store <- sides
      whole <- wrapped store 60 (ExDispatch ExXi (AtLabel "ç"))
      found <- timeout 10000000 (behind id store [whole] >>= evaluate . length)
      found `shouldBe` Just 60
