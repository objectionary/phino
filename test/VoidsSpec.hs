{-# LANGUAGE OverloadedStrings #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module VoidsSpec where

import AST
import Control.Exception (evaluate)
import Data.Maybe (isJust, listToMaybe)
import System.Timeout (timeout)
import Test.Hspec (Spec, describe, it, shouldBe)
import Voids (Trail (..), Voids, bottomed, doubtful, dubbed, faded, holders, imprinted, kept, legible, novel, overlaid, revealed, revived, silent, unprinted, vacated, voids)

spec :: Spec
spec = do
  let hollow :: Expression
      hollow = ExFormation [BiVoid (AtLabel "ёж"), BiVoid (AtLabel "уж")]
      taken :: Expression -> Expression
      taken body = ExApplication (ExDispatch ExRoot (AtLabel "щи")) (ArTau (AtLabel "z") body)
      hollowed :: Expression -> Expression
      hollowed body = ExFormation [BiVoid (AtLabel "нора"), BiTau (AtLabel "ï") body]
  describe "vacated" $ do
    let lone :: Expression
        lone = ExFormation [BiVoid (AtLabel "ёж")]
        small :: Expression
        small = ExFormation [BiVoid (AtLabel "ёж"), BiTau (AtLabel "c") ExXi]
        wide :: Expression -> Expression
        wide body = ExFormation [BiVoid (AtLabel "ёж"), BiTau (AtLabel "c") ExXi, BiTau (AtLabel "a") body]
        opened :: Expression -> Attribute -> (Expression, Expression)
        opened whole attr = (ExDispatch whole attr, taken ExRoot)
    it "tells what was read and with what argument" $ do
      store <- voids
      (_, found) <- vacated store (Trail [] []) [ExDispatch hollow (AtLabel "ёж")] (taken (ExApplication (ExDispatch hollow (AtLabel "ёж")) (ArTau (AtLabel "x") ExRoot)))
      map snd found `shouldBe` [ExApplication (ExDispatch hollow (AtLabel "ёж")) (ArTau (AtLabel "x") ExRoot)]
    it "gives two voids of one formation two names" $ do
      store <- voids
      (_, found) <- vacated store (Trail [] []) [ExDispatch hollow (AtLabel "ёж"), ExDispatch hollow (AtLabel "уж")] (ExApplication (taken (ExDispatch hollow (AtLabel "ёж"))) (ArTau (AtLabel "w") (ExDispatch hollow (AtLabel "уж"))))
      length found `shouldBe` 2
    it "gives one name to a void read off an object shortened two ways" $ do
      store <- voids
      let whole :: Expression
          whole = ExFormation [BiVoid (AtLabel "ёж"), BiTau (AtLabel "a") ExXi, BiTau (AtLabel "c") ExXi]
          shortened :: Attribute -> Expression
          shortened attr = ExFormation [bd | bd <- [BiVoid (AtLabel "ёж"), BiTau (AtLabel "a") ExXi, BiTau (AtLabel "c") ExXi], attributeFromBinding bd /= Just attr]
      (_, found) <- vacated store (Trail [[opened whole (AtLabel "a"), opened whole (AtLabel "c")]] []) [ExDispatch (shortened (AtLabel "a")) (AtLabel "ёж"), ExDispatch (shortened (AtLabel "c")) (AtLabel "ёж")] (ExApplication (taken (ExDispatch (shortened (AtLabel "a")) (AtLabel "ёж"))) (ArTau (AtLabel "w") (ExDispatch (shortened (AtLabel "c")) (AtLabel "ёж"))))
      map snd found `shouldBe` [ExDispatch whole (AtLabel "ёж")]
      (_, again) <- vacated store (Trail [[opened whole (AtLabel "a"), opened whole (AtLabel "c")]] []) [ExDispatch (shortened (AtLabel "c")) (AtLabel "ёж")] (taken (ExDispatch (shortened (AtLabel "c")) (AtLabel "ёж")))
      again `shouldBe` found
    it "names a void by the object a step shortened and not by a wider one of that step" $ do
      store <- voids
      (_, found) <- vacated store (Trail [[opened small (AtLabel "c"), opened (wide ExXi) (AtLabel "a")]] []) [ExDispatch lone (AtLabel "ёж")] (taken (ExDispatch lone (AtLabel "ёж")))
      map snd found `shouldBe` [ExDispatch small (AtLabel "ёж")]
    it "names a void by the wider object an earlier step shortened" $ do
      store <- voids
      (_, found) <- vacated store (Trail [[opened small (AtLabel "c")], [opened (wide ExXi) (AtLabel "a")]] []) [ExDispatch lone (AtLabel "ёж")] (taken (ExDispatch lone (AtLabel "ёж")))
      map snd found `shouldBe` [ExDispatch (wide ExXi) (AtLabel "ёж")]
    it "names no void by a wider object whose attribute never reads the rest of it" $ do
      store <- voids
      (_, found) <- vacated store (Trail [[opened small (AtLabel "c")], [opened (wide ExRoot) (AtLabel "a")]] []) [ExDispatch lone (AtLabel "ёж")] (taken (ExDispatch lone (AtLabel "ёж")))
      map snd found `shouldBe` [ExDispatch small (AtLabel "ёж")]
    it "names a void by the wider object where the known smaller one stands nowhere else" $ do
      store <- voids
      _ <- vacated store (Trail [] []) [ExDispatch small (AtLabel "ёж")] (taken (ExDispatch small (AtLabel "ёж")))
      (_, found) <- vacated store (Trail [[opened (wide ExXi) (AtLabel "a")]] []) [ExDispatch small (AtLabel "ёж")] (taken (ExDispatch small (AtLabel "ёж")))
      map snd found `shouldBe` [ExDispatch (wide ExXi) (AtLabel "ёж")]
    it "leaves bare a void of a known object the term held beside a wider one" $ do
      store <- voids
      _ <- vacated store (Trail [] []) [ExDispatch small (AtLabel "ёж")] (taken (ExDispatch small (AtLabel "ёж")))
      (made, _) <- vacated store (Trail [[opened (wide ExXi) (AtLabel "a")]] [taken (ExDispatch small (AtLabel "ёж"))]) [ExDispatch small (AtLabel "ёж")] (taken (ExDispatch small (AtLabel "ёж")))
      made `shouldBe` taken (ExMeta "n·⊥")
    it "leaves bare a void of a known object a step made beside a wider one" $ do
      store <- voids
      _ <- vacated store (Trail [] []) [ExDispatch small (AtLabel "ёж")] (taken (ExDispatch small (AtLabel "ёж")))
      (made, _) <- vacated store (Trail [[(taken small, small)], [opened (wide ExXi) (AtLabel "a")]] []) [ExDispatch small (AtLabel "ёж")] (taken (ExDispatch small (AtLabel "ёж")))
      made `shouldBe` taken (ExMeta "n·⊥")
    it "tells of no read where the attribute is absent" $ do
      store <- voids
      (_, found) <- vacated store (Trail [] []) [ExDispatch hollow (AtLabel "хвост")] (taken (ExDispatch hollow (AtLabel "хвост")))
      found `shouldBe` []
    it "drops from the read an argument given after a dispatch" $ do
      store <- voids
      (_, found) <- vacated store (Trail [] []) [ExDispatch hollow (AtLabel "уж")] (taken (ExApplication (ExDispatch (ExDispatch hollow (AtLabel "уж")) (AtLabel "ü")) (ArTau (AtLabel "x") ExRoot)))
      map snd found `shouldBe` [ExDispatch hollow (AtLabel "уж")]
    it "names a named terminator applied to an argument anew" $ do
      store <- voids
      (made, found) <- vacated store (Trail [] []) [] (taken (ExApplication (ExMeta "n·⊥8") (ArTau (AtLabel "ф") ExRoot)))
      (made, map snd found) `shouldBe` (maybe made (taken . fst) (listToMaybe found), [ExApplication (ExMeta "n·⊥8") (ArTau (AtLabel "ф") ExRoot)])
    it "leaves bare a terminator with no name applied to an argument" $ do
      store <- voids
      (_, found) <- vacated store (Trail [] []) [] (taken (ExApplication (ExMeta "n·⊥") (ArTau (AtLabel "ф") ExRoot)))
      found `shouldBe` []
    it "keeps the name of a terminator applied to a rho alone" $ do
      store <- voids
      (made, _) <- vacated store (Trail [] []) [] (taken (ExApplication (ExMeta "n·⊥6") (ArTau AtRho ExRoot)))
      made `shouldBe` taken (ExMeta "n·⊥6")
    it "tells what was read in a part it met before the read" $ do
      store <- voids
      let part :: Expression
          part = ExApplication (taken (ExDispatch hollow (AtLabel "уж"))) (ArTau (AtLabel "ы") (ExMeta "n·⊥5"))
      _ <- vacated store (Trail [] []) [] part
      (_, found) <- vacated store (Trail [] []) [ExDispatch hollow (AtLabel "уж")] part
      map snd found `shouldBe` [ExDispatch hollow (AtLabel "уж")]
  describe "unprinted" $ do
    it "tells of no part it told of before" $ do
      store <- voids
      _ <- unprinted store (taken (ExMeta "n·⊥4"))
      unprinted store (taken (ExMeta "n·⊥4")) >>= (`shouldBe` [])
    it "tells of a new part around one it told of before" $ do
      store <- voids
      _ <- unprinted store (taken (ExMeta "n·⊥7"))
      unprinted store (ExApplication (taken (ExMeta "n·⊥7")) (ArTau (AtLabel "ъ") (ExMeta "n·⊥3")))
        >>= (`shouldBe` [(ExApplication (taken ExTermination) (ArTau (AtLabel "ъ") ExTermination), ExApplication (taken ExTermination) (ArTau (AtLabel "ъ") (ExMeta "n·⊥3")))])
  describe "bottomed" $
    it "puts the terminator back where a name stands" $ do
      store <- voids
      (made, _) <- vacated store (Trail [] []) [ExDispatch hollow (AtLabel "ёж")] (taken (ExDispatch hollow (AtLabel "ёж")))
      bottomed made `shouldBe` taken ExTermination
  describe "holders" $
    it "leaves bare the terminator two equal calls got from two voids" $ do
      store <- voids
      (made, _) <- vacated store (Trail [] []) [ExDispatch hollow (AtLabel "ёж"), ExDispatch hollow (AtLabel "уж")] (ExFormation [BiTau (AtLabel "l") (taken (ExDispatch hollow (AtLabel "ёж"))), BiTau (AtLabel "r") (taken (ExDispatch hollow (AtLabel "уж")))])
      holders made `shouldBe` [(taken ExTermination, taken ExTermination)]
  describe "dubbed" $ do
    let called :: Expression -> Expression -> Expression
        called one two = ExApplication (ExApplication (ExDispatch ExRoot (AtLabel "жо")) (ArTau (AtLabel "p") one)) (ArTau (AtLabel "q") two)
    it "puts a name where the term got one and keeps the name of a terminator beside it" $
      dubbed (called (ExDispatch hollow (AtLabel "л")) ExTermination) (called (ExMeta "n·4") ExTermination) (called (ExDispatch hollow (AtLabel "л")) (ExMeta "n·⊥2"))
        `shouldBe` called (ExMeta "n·4") (ExMeta "n·⊥2")
    it "puts a name where the shadow holds a named terminator inside" $
      dubbed (called (taken ExTermination) ExRoot) (called (ExMeta "n·6") ExRoot) (called (taken (ExMeta "n·⊥1")) ExRoot)
        `shouldBe` called (ExMeta "n·6") ExRoot
    it "puts no name where the shadow holds another term" $
      dubbed (called ExRoot ExRoot) (called (ExMeta "n·3") ExRoot) (called hollow ExRoot)
        `shouldBe` called hollow ExRoot
    it "puts no name where the shadow gives the argument to another attribute" $
      dubbed (taken ExRoot) (taken (ExMeta "n·5")) (ExApplication (ExDispatch ExRoot (AtLabel "щи")) (ArTau (AtLabel "ю") ExRoot))
        `shouldBe` ExApplication (ExDispatch ExRoot (AtLabel "щи")) (ArTau (AtLabel "ю") ExRoot)
    it "walks every distinct part once in a call holding the level below it twice" $ do
      let deep :: Expression -> Expression
          deep leaf = iterate (\below -> called below below) leaf !! 60
      found <- timeout 10000000 (evaluate (hashExpression (dubbed (deep (called ExRoot ExTermination)) (deep (called (ExMeta "n·8") ExTermination)) (deep (called ExRoot (ExMeta "n·⊥3"))))))
      found `shouldBe` Just (hashExpression (deep (called (ExMeta "n·8") (ExMeta "n·⊥3"))))
  describe "faded" $ do
    it "tells of a name gone from a formation listing its bindings in another order" $
      faded (ExFormation [BiTau (AtLabel "ящ") (ExMeta "n·⊥4"), BiTau (AtLabel "ль") hollow]) (ExFormation [BiTau (AtLabel "ль") hollow, BiTau (AtLabel "ящ") (ExMeta "n·⊥")])
        `shouldBe` True
    it "tells of no name gone from a formation that only lists its bindings in another order" $
      faded (ExFormation [BiTau (AtLabel "ящ") (ExMeta "n·⊥4"), BiTau (AtLabel "ль") hollow]) (ExFormation [BiTau (AtLabel "ль") hollow, BiTau (AtLabel "ящ") (ExMeta "n·⊥4")])
        `shouldBe` False
    it "tells of nothing gone where the terminator was bare before" $
      faded (taken (ExMeta "n·⊥")) (taken (ExMeta "n·⊥9")) `shouldBe` False
    it "walks every distinct part once in a term handing one value to two arguments" $ do
      let deep :: Expression -> Expression
          deep leaf = iterate (\below -> ExApplication (ExApplication (ExDispatch ExRoot (AtLabel "ю")) (ArTau (AtLabel "l") below)) (ArTau (AtLabel "r") below)) (taken leaf) !! 60
      timeout 2000000 (evaluate (faded (deep (ExMeta "n·⊥")) (deep (ExMeta "n·⊥2")))) >>= (`shouldBe` Just False)
  describe "legible" $ do
    it "leaves bare a terminator of a void read in silence" $ do
      store <- voids
      (made, _) <- vacated (silent store) (Trail [] []) [ExDispatch hollow (AtLabel "ёж")] (taken (ExDispatch hollow (AtLabel "ёж")))
      legible store made >>= (`shouldBe` taken (ExMeta "n·⊥"))
    it "keeps the name of a void read aloud after silence" $ do
      store <- voids
      _ <- vacated (silent store) (Trail [] []) [ExDispatch hollow (AtLabel "уж")] (taken (ExDispatch hollow (AtLabel "уж")))
      (made, _) <- vacated store (Trail [] []) [ExDispatch hollow (AtLabel "уж")] (taken (ExDispatch hollow (AtLabel "уж")))
      legible store made >>= (`shouldBe` made)
  describe "revealed" $ do
    it "takes a terminator standing alone for one with no name" $ do
      store <- voids
      revealed store id ExTermination >>= (`shouldBe` ExMeta "n·⊥")
    it "gives a call back the name of its terminator" $ do
      store <- voids
      _ <- kept store (taken ExTermination) (taken (ExMeta "n·⊥5"))
      revealed store id (taken ExTermination) >>= (`shouldBe` taken (ExMeta "n·⊥5"))
    it "leaves as it is a call holding no terminator" $ do
      store <- voids
      revealed store id (taken hollow) >>= (`shouldBe` taken hollow)
  describe "revived" $ do
    it "puts the name of a call back into it" $ do
      store <- voids
      (made, _) <- vacated store (Trail [] []) [ExDispatch hollow (AtLabel "уж")] (taken (ExDispatch hollow (AtLabel "уж")))
      mapM_ (uncurry (kept store)) (holders made)
      revived store id (taken ExTermination) >>= (`shouldBe` Just made)
    it "tells that a formation holds a terminator nobody named" $ do
      store <- voids
      _ <- kept store (taken ExTermination) (taken (ExMeta "n·⊥7"))
      let bare :: Expression
          bare = ExFormation [BiTau (AtLabel "ящ") ExTermination, BiVoid (AtLabel "ль")]
      revived store id bare >>= (`shouldBe` Just [(bare, bare)]) . fmap holders
    it "changes nothing before any void was read" $ do
      store <- voids
      revived store id (taken ExTermination) >>= (`shouldBe` Nothing)
    it "walks every distinct part once in a term handing one value to two arguments" $ do
      store <- voids
      _ <- kept store (taken ExTermination) (taken (ExMeta "n·⊥3"))
      let doubled :: Expression -> Expression
          doubled inner = ExApplication (ExApplication (ExDispatch ExRoot (AtLabel "ы")) (ArTau (AtLabel "l") inner)) (ArTau (AtLabel "r") inner)
          deep :: Expression
          deep = iterate doubled (taken ExTermination) !! 60
      timeout 2000000 (isJust <$> revived store id deep) >>= (`shouldBe` Just True)
    it "tells of a terminator nobody named in a call of a formation" $ do
      store <- voids
      _ <- kept store (taken ExTermination) (taken (ExMeta "n·⊥5"))
      let nesting :: Expression -> Expression
          nesting body = ExFormation [BiTau (AtLabel "ящ") (ExFormation [BiTau (AtLabel "ї") (ExApplication (ExDispatch ExRoot (AtLabel "эх")) (ArTau (AtLabel "q") body))])]
      revived store id (nesting ExTermination) >>= (`shouldBe` Just (nesting (ExMeta "n·⊥")))
    it "puts the name of a call back into a formation nested in another one" $ do
      store <- voids
      _ <- kept store (taken ExTermination) (taken (ExMeta "n·⊥5"))
      let nesting :: Expression -> Expression
          nesting body = ExFormation [BiVoid (AtLabel "ль"), BiTau (AtLabel "ящ") (ExFormation [BiTau (AtLabel "ї") (taken body)])]
      revived store id (nesting ExTermination) >>= (`shouldBe` Just (nesting (ExMeta "n·⊥5")))
    it "walks every distinct part once in a formation holding one value under two attributes" $ do
      store <- voids
      _ <- kept store (taken ExXi) (taken (ExMeta "n·⊥3"))
      let doubled :: Expression -> Expression
          doubled inner = ExFormation [BiTau (AtLabel "лев") inner, BiTau (AtLabel "ñ") (ExDispatch inner (AtLabel "ы"))]
          deep :: Expression
          deep = iterate doubled (taken ExTermination) !! 60
      timeout 2000000 (isJust <$> revived store id deep) >>= (`shouldBe` Just True)
  describe "imprinted" $ do
    it "keeps the terminators of the world with no name" $ do
      store <- voids
      _ <- kept store (hollowed ExTermination) (hollowed (ExMeta "n·⊥1"))
      imprinted store (hollowed (taken ExTermination))
      revived store id (hollowed (taken ExTermination)) >>= (`shouldBe` Just (hollowed (taken (ExMeta "n·⊥"))))
    it "leaves the parts of the world out of what a shadow holds" $ do
      store <- voids
      imprinted store (hollowed (taken ExTermination))
      unprinted store (hollowed (taken (ExMeta "n·⊥"))) >>= (`shouldBe` [])
    it "tells of a named terminator beside a part of the world" $ do
      store <- voids
      imprinted store (hollowed ExTermination)
      unprinted store (ExApplication (hollowed (ExMeta "n·⊥")) (ArTau (AtLabel "ґ") (ExMeta "n·⊥2")))
        >>= (`shouldBe` [(ExApplication (hollowed ExTermination) (ArTau (AtLabel "ґ") ExTermination), ExApplication (hollowed ExTermination) (ArTau (AtLabel "ґ") (ExMeta "n·⊥2")))])
  describe "overlaid" $ do
    let copied :: Attribute -> Expression -> Expression
        copied attr body = ExFormation [BiTau (AtLabel "щ") body, BiTau attr ExRoot]
        named :: [Attribute] -> IO Voids
        named attrs = do
          store <- voids
          mapM_ (\(attr, name) -> kept store (copied attr ExTermination) (copied attr (ExMeta name))) (zip attrs ["n·⊥4", "n·⊥9"])
          pure store
        fresh :: Expression -> Expression
        fresh body = ExFormation [BiTau (AtLabel "ю") ExXi, BiTau (AtLabel "щ") body]
    it "puts the name of a terminator into another term at the same place" $ do
      store <- named [AtLabel "ф"]
      overlaid store id [copied (AtLabel "ф") ExTermination] (fresh ExTermination) >>= (`shouldBe` fresh (ExMeta "n·⊥4"))
    it "puts the name of a call argument into a call of another target" $ do
      store <- voids
      _ <- kept store (taken ExTermination) (taken (ExMeta "n·⊥2"))
      let other :: Expression -> Expression
          other body = ExApplication (ExDispatch ExRoot (AtLabel "ять")) (ArTau (AtLabel "z") body)
      overlaid store id [taken ExTermination] (other ExTermination) >>= (`shouldBe` other (ExMeta "n·⊥2"))
    it "leaves bare a terminator two terms name differently" $ do
      store <- named [AtLabel "ф", AtLabel "ъ"]
      overlaid store id [copied (AtLabel "ф") ExTermination, copied (AtLabel "ъ") ExTermination] (fresh ExTermination) >>= (`shouldBe` [(fresh ExTermination, fresh ExTermination)]) . holders
    it "leaves bare a terminator standing at another place" $ do
      store <- named [AtLabel "ф"]
      overlaid store id [ExFormation [BiTau (AtLabel "ы") (copied (AtLabel "ф") ExTermination)]] (fresh ExTermination) >>= (`shouldBe` [(fresh ExTermination, fresh ExTermination)]) . holders
    it "walks every distinct part once in two terms handing one value to two arguments" $ do
      store <- named [AtLabel "ф"]
      let doubled :: Expression -> Expression
          doubled inner = ExApplication (ExApplication (ExDispatch ExRoot (AtLabel "ы")) (ArTau (AtLabel "l") inner)) (ArTau (AtLabel "r") inner)
          deep :: Expression -> Expression
          deep bottom = iterate doubled bottom !! 60
      timeout 2000000 (overlaid store id [deep (copied (AtLabel "ф") ExTermination)] (deep (fresh ExTermination)) >>= evaluate . length . holders) >>= (`shouldBe` Just 1)
  describe "novel" $ do
    let named :: IO Voids
        named = do
          store <- voids
          store <$ kept store (taken ExTermination) (taken (ExMeta "n·⊥6"))
        paired :: Expression -> Expression -> Expression
        paired left right = ExFormation [BiTau (AtLabel "лес") left, BiTau (AtLabel "ñ") right]
    it "tells of a terminator in a part no source holds" $ do
      store <- named
      novel store [paired (taken ExTermination) ExXi] (paired (taken ExTermination) (taken ExTermination)) >>= (`shouldBe` True)
    it "tells of no terminator in a part a source holds at the same place" $ do
      store <- named
      novel store [paired (taken ExTermination) ExXi] (paired (taken ExTermination) ExRoot) >>= (`shouldBe` False)
    it "tells of nothing before any void was named" $ do
      store <- voids
      novel store [ExXi] (taken ExTermination) >>= (`shouldBe` False)
  describe "doubtful" $ do
    it "trusts a term holding one named terminator under two attributes" $ do
      store <- voids
      _ <- kept store (ExFormation [BiTau (AtLabel "ё") ExTermination, BiTau (AtLabel "ł") ExTermination]) (ExFormation [BiTau (AtLabel "ё") (ExMeta "n·⊥8"), BiTau (AtLabel "ł") (ExMeta "n·⊥8")])
      doubtful store [ExFormation [BiTau (AtLabel "ё") ExTermination, BiTau (AtLabel "ł") ExTermination]] >>= (`shouldBe` False)
    it "doubts a term holding a terminator nobody named" $ do
      store <- voids
      doubtful store [taken hollow, taken ExTermination] >>= (`shouldBe` True)
