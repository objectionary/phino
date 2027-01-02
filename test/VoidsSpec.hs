{-# LANGUAGE OverloadedStrings #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module VoidsSpec where

import AST
import Control.Exception (evaluate)
import Data.Maybe (isJust, listToMaybe)
import System.Timeout (timeout)
import Test.Hspec (Spec, describe, it, shouldBe)
import Voids
  ( Marks
  , Voids
  , bottomed
  , concealed
  , disclosed
  , doored
  , doubtful
  , dubbed
  , faded
  , holders
  , imprinted
  , kept
  , legible
  , marked
  , marks
  , novel
  , overlaid
  , remade
  , revealed
  , revived
  , shed
  , silent
  , surviving
  , swapped
  , unprinted
  , vacated
  , voids
  )

spec :: Spec
spec = do
  voidReads
  rebuiltVoids
  renamedVoids
  visibleVoids
  revivedVoids
  imprintOverlays
  newVoids
  where
    hollow :: Expression
    hollow = ExFormation [BiVoid (AtLabel "ёж"), BiVoid (AtLabel "уж")]
    taken :: Expression -> Expression
    taken body = ExApplication (ExDispatch ExRoot (AtLabel "щи")) (ArTau (AtLabel "z") body)
    hollowed :: Expression -> Expression
    hollowed body = ExFormation [BiVoid (AtLabel "нора"), BiTau (AtLabel "ï") body]
    small :: Expression
    small = ExFormation [BiVoid (AtLabel "ёж"), BiTau (AtLabel "c") ExXi]
    wide :: Expression
    wide = ExFormation [BiVoid (AtLabel "ёж"), BiTau (AtLabel "c") ExXi, BiTau (AtLabel "a") ExXi]
    opened :: Expression -> Attribute -> Marks -> IO (Expression, Marks)
    opened whole attr =
      marked
        (const pure)
        (ExDispatch whole attr)
        (shortened whole attr, [(ExDispatch whole attr, shortened whole attr)])
    shortened :: Expression -> Attribute -> Expression
    shortened (ExFormation bds) attr = ExFormation [bd | bd <- bds, attributeFromBinding bd /= Just attr]
    shortened term _ = term
    voidReads = do
      describe "vacated" $ do
        distinctReads
        unavailableReads
        nestedReads
      describe "unprinted" $ do
        it "tells of no part it told of before" $ do
          store <- voids
          _ <- unprinted store (taken (ExMeta "n·⊥4"))
          unprinted store (taken (ExMeta "n·⊥4")) >>= (`shouldBe` [])
        it "tells of a new part around one it told of before" $ do
          store <- voids
          _ <- unprinted store (taken (ExMeta "n·⊥7"))
          unprinted store (ExApplication (taken (ExMeta "n·⊥7")) (ArTau (AtLabel "ъ") (ExMeta "n·⊥3")))
            >>= ( `shouldBe`
                    [
                      ( ExApplication (taken ExTermination) (ArTau (AtLabel "ъ") ExTermination)
                      , ExApplication (taken ExTermination) (ArTau (AtLabel "ъ") (ExMeta "n·⊥3"))
                      )
                    ]
                )
      describe "bottomed" $
        it "puts the terminator back where a name stands" $ do
          store <- voids
          (made, _) <-
            vacated store marks [ExDispatch hollow (AtLabel "ёж")] (taken (ExDispatch hollow (AtLabel "ёж")))
          bottomed made `shouldBe` taken ExTermination
      describe "holders" $
        it "leaves bare the terminator two equal calls got from two voids" $ do
          store <- voids
          (made, _) <-
            vacated
              store
              marks
              [ExDispatch hollow (AtLabel "ёж"), ExDispatch hollow (AtLabel "уж")]
              ( ExFormation
                  [ BiTau (AtLabel "l") (taken (ExDispatch hollow (AtLabel "ёж")))
                  , BiTau (AtLabel "r") (taken (ExDispatch hollow (AtLabel "уж")))
                  ]
              )
          holders made `shouldBe` [(taken ExTermination, taken ExTermination)]
      describe "marked" $ do
        it "leaves as it is the object taken off a formation with no void" $ do
          let whole :: Expression
              whole = ExFormation [BiTau (AtLabel "ж") ExXi, BiTau (AtLabel "й") ExRoot]
          (made, _) <-
            marked
              (const pure)
              (ExDispatch whole (AtLabel "ж"))
              (hollow, [(ExDispatch whole (AtLabel "ж"), hollow)])
              marks
          made `shouldBe` hollow
        it "changes nothing the bottomed term shows" $ do
          let left :: Expression
              left = ExFormation [BiVoid (AtLabel "нора")]
          (made, _) <-
            marked
              (const pure)
              (taken (ExDispatch (hollowed ExXi) (AtLabel "ï")))
              (taken left, [(ExDispatch (hollowed ExXi) (AtLabel "ï"), left)])
              marks
          (made == taken left, bottomed made) `shouldBe` (False, taken left)
    distinctReads = do
      it "tells what was read and with what argument" $ do
        store <- voids
        (_, found) <-
          vacated
            store
            marks
            [ExDispatch hollow (AtLabel "ёж")]
            (taken (ExApplication (ExDispatch hollow (AtLabel "ёж")) (ArTau (AtLabel "x") ExRoot)))
        map snd found
          `shouldBe` [ExApplication (ExDispatch hollow (AtLabel "ёж")) (ArTau (AtLabel "x") ExRoot)]
      it "gives two voids of one formation two names" $ do
        store <- voids
        (_, found) <-
          vacated
            store
            marks
            [ExDispatch hollow (AtLabel "ёж"), ExDispatch hollow (AtLabel "уж")]
            ( ExApplication
                (taken (ExDispatch hollow (AtLabel "ёж")))
                (ArTau (AtLabel "w") (ExDispatch hollow (AtLabel "уж")))
            )
        length found `shouldBe` 2
      it "gives one name to a void read off an object shortened two ways" $ do
        store <- voids
        let whole :: Expression
            whole = ExFormation [BiVoid (AtLabel "ёж"), BiTau (AtLabel "a") ExXi, BiTau (AtLabel "c") ExXi]
        (one, table) <- opened whole (AtLabel "a") marks
        (two, table') <- opened whole (AtLabel "c") table
        let reads' :: [Expression]
            reads' = [ExDispatch part (AtLabel "ёж") | part <- [one, two]]
        (_, found) <-
          vacated
            store
            table'
            (map bottomed reads')
            (foldl (\inner body -> ExApplication inner (ArTau (AtLabel "w") body)) ExRoot reads')
        map snd found `shouldBe` [ExDispatch whole (AtLabel "ёж")]
      it "names a void by the wider object and one of an equal object beside it by its own" $ do
        store <- voids
        (part, table) <- opened wide (AtLabel "a") marks
        (_, found) <-
          vacated
            store
            table
            [ExDispatch small (AtLabel "ёж")]
            ( ExApplication
                (taken (ExDispatch part (AtLabel "ёж")))
                (ArTau (AtLabel "w") (ExDispatch small (AtLabel "ёж")))
            )
        map snd found `shouldBe` [ExDispatch wide (AtLabel "ёж"), ExDispatch small (AtLabel "ёж")]
      it "leaves bare a void of an object filled after an attribute left it" $ do
        store <- voids
        (part, table) <- opened wide (AtLabel "a") marks
        let filled :: Expression
            filled = case part of
              ExFormation bds ->
                ExFormation [if bd == BiTau (AtLabel "c") ExXi then BiTau (AtLabel "c") ExRoot else bd | bd <- bds]
              other -> other
        (made, _) <-
          vacated
            store
            table
            [ExDispatch (bottomed filled) (AtLabel "ёж")]
            (taken (ExDispatch filled (AtLabel "ёж")))
        made `shouldBe` taken (ExMeta "n·⊥")
      it "leaves bare a void of an object equal to one handed over without an attribute" $ do
        store <- voids
        (part, _) <- opened wide (AtLabel "a") marks
        shed store [part]
        (made, _) <-
          vacated store marks [ExDispatch small (AtLabel "ёж")] (taken (ExDispatch small (AtLabel "ёж")))
        made `shouldBe` taken (ExMeta "n·⊥")
    unavailableReads = do
      it "leaves bare a void of an object filled after it was handed over without an attribute" $ do
        store <- voids
        let whole :: Expression
            whole = ExFormation [BiVoid (AtLabel "ёж"), BiVoid (AtLabel "уж"), BiTau (AtLabel "a") ExXi]
            filled :: Expression
            filled = ExFormation [BiTau (AtLabel "уж") ExRoot, BiVoid (AtLabel "ёж")]
        (part, _) <- opened whole (AtLabel "a") marks
        shed store [part]
        (made, _) <-
          vacated store marks [ExDispatch filled (AtLabel "ёж")] (taken (ExDispatch filled (AtLabel "ёж")))
        made `shouldBe` taken (ExMeta "n·⊥")
      it "leaves bare a void of an object binding otherwise what one handed over binds" $ do
        store <- voids
        shed store [hollowed ExXi]
        (made, _) <-
          vacated
            store
            marks
            [ExDispatch (hollowed ExRoot) (AtLabel "нора")]
            (taken (ExDispatch (hollowed ExRoot) (AtLabel "нора")))
        made `shouldBe` taken (ExMeta "n·⊥")
      it "leaves bare a void of an atom handed over without an attribute, read without its lambda" $ do
        store <- voids
        shed
          store
          [ExFormation [BiLambda (Function "Фу"), BiVoid (AtLabel "нора"), BiTau (AtLabel "ï") ExXi]]
        (made, _) <-
          vacated
            store
            marks
            [ExDispatch (hollowed ExRoot) (AtLabel "нора")]
            (taken (ExDispatch (hollowed ExRoot) (AtLabel "нора")))
        made `shouldBe` taken (ExMeta "n·⊥")
      it "leaves bare a void of an object holding a symbol where one handed over holds a datum" $ do
        store <- voids
        shed store [ExFormation [BiDelta (BtOne "1F"), BiVoid (AtLabel "нора")]]
        let masked :: Expression
            masked = ExDispatch (ExFormation [BiVoid (AtLabel "нора"), BiLambda (FnSymbol 7)]) (AtLabel "нора")
        (made, _) <- vacated store marks [masked] (taken masked)
        made `shouldBe` taken (ExMeta "n·⊥")
      it "names a void of an object leaving void what one handed over has filled" $ do
        store <- voids
        shed store [hollowed ExRoot]
        let empty' :: Expression
            empty' = ExDispatch (ExFormation [BiVoid (AtLabel "нора"), BiVoid (AtLabel "ï")]) (AtLabel "нора")
        (_, found) <- vacated store marks [empty'] (taken empty')
        map snd found `shouldBe` [empty']
      it "names a void of an object equal to none that was handed over" $ do
        store <- voids
        (part, _) <- opened wide (AtLabel "a") marks
        shed store [part]
        (_, found) <-
          vacated store marks [ExDispatch wide (AtLabel "ёж")] (taken (ExDispatch wide (AtLabel "ёж")))
        map snd found `shouldBe` [ExDispatch wide (AtLabel "ёж")]
      it "tells of no read where the attribute is absent" $ do
        store <- voids
        (_, found) <-
          vacated
            store
            marks
            [ExDispatch hollow (AtLabel "хвост")]
            (taken (ExDispatch hollow (AtLabel "хвост")))
        found `shouldBe` []
    nestedReads = do
      it "drops from the read an argument given after a dispatch" $ do
        store <- voids
        (_, found) <-
          vacated
            store
            marks
            [ExDispatch hollow (AtLabel "уж")]
            ( taken
                ( ExApplication
                    (ExDispatch (ExDispatch hollow (AtLabel "уж")) (AtLabel "ü"))
                    (ArTau (AtLabel "x") ExRoot)
                )
            )
        map snd found `shouldBe` [ExDispatch hollow (AtLabel "уж")]
      it "names a named terminator applied to an argument anew" $ do
        store <- voids
        (made, found) <-
          vacated store marks [] (taken (ExApplication (ExMeta "n·⊥8") (ArTau (AtLabel "ф") ExRoot)))
        (made, map snd found)
          `shouldBe` ( maybe made (taken . fst) (listToMaybe found)
                     , [ExApplication (ExMeta "n·⊥8") (ArTau (AtLabel "ф") ExRoot)]
                     )
      it "leaves bare a terminator with no name applied to an argument" $ do
        store <- voids
        (_, found) <-
          vacated store marks [] (taken (ExApplication (ExMeta "n·⊥") (ArTau (AtLabel "ф") ExRoot)))
        found `shouldBe` []
      it "keeps the name of a terminator applied to a rho alone" $ do
        store <- voids
        (made, _) <- vacated store marks [] (taken (ExApplication (ExMeta "n·⊥6") (ArTau AtRho ExRoot)))
        made `shouldBe` taken (ExMeta "n·⊥6")
      it "tells what was read in a part it met before the read" $ do
        store <- voids
        let part :: Expression
            part = ExApplication (taken (ExDispatch hollow (AtLabel "уж"))) (ArTau (AtLabel "ы") (ExMeta "n·⊥5"))
        _ <- vacated store marks [] part
        (_, found) <- vacated store marks [ExDispatch hollow (AtLabel "уж")] part
        map snd found `shouldBe` [ExDispatch hollow (AtLabel "уж")]
    rebuiltVoids = do
      describe "remade" $ do
        it "tells of an object binding other attributes than the one it was made of" $
          remade [hollowed ExXi] [hollow] `shouldBe` [hollow]
        it "tells of no object binding the attributes it was made of" $
          remade [hollowed ExXi] [hollowed ExRoot] `shouldBe` []
        it "tells of no object made of one with no void" $
          remade [ExFormation [BiTau (AtLabel "ю") ExXi]] [hollow] `shouldBe` []
      describe "surviving" $ do
        let door :: Expression
            door =
              ExDispatch
                (ExFormation [BiVoid (AtLabel "нора"), BiTau (AtLabel "ï") ExRoot, BiTau (AtLabel "ъ") ExXi])
                (AtLabel "ъ")
        it "finds what may be left of an object that lost an attribute" $
          surviving (fst (doored id [door] marks)) [taken (hollowed ExXi)] `shouldBe` True
        it "finds nothing left where every object binds other attributes" $
          surviving (fst (doored id [door] marks)) [taken hollow] `shouldBe` False
      describe "doored" $ do
        let worldly :: Expression -> Expression
            worldly term
              | term == hollowed ExXi = ExDispatch ExRoot (AtLabel "мир")
              | otherwise = term
            behind :: Marks
            behind =
              fst
                ( doored
                    worldly
                    [ ExDispatch
                        (ExFormation [BiVoid (AtLabel "нора"), BiTau (AtLabel "ï") ExXi, BiTau (AtLabel "ъ") ExXi])
                        (AtLabel "ъ")
                    ]
                    marks
                )
        it "tells of what is left of an object that is spelled as a path" $
          snd (doored worldly [ExDispatch (hollowed ExXi) (AtLabel "ï")] behind) `shouldBe` [hollowed ExXi]
        it "tells of no object of the world where nothing lost an attribute" $
          snd (doored worldly [ExDispatch (hollowed ExXi) (AtLabel "ï")] marks) `shouldBe` []
      describe "swapped" $ do
        it "tells the part of the shadow a name took the place of" $
          swapped (taken hollow) (taken (ExMeta "n·9")) (taken hollow) `shouldBe` [hollow]
        it "tells once a part that a call holding the level below it twice holds" $ do
          let deep :: Expression -> Expression
              deep leaf =
                iterate
                  ( \below ->
                      ExApplication
                        (ExApplication (ExDispatch ExRoot (AtLabel "юг")) (ArTau (AtLabel "l") below))
                        (ArTau (AtLabel "r") below)
                  )
                  (taken leaf)
                  !! 60
          found <-
            timeout
              10000000
              ( let parts = swapped (deep hollow) (deep (ExMeta "n·7")) (deep hollow)
                 in parts <$ evaluate (length parts)
              )
          found `shouldBe` Just [hollow]
    renamedVoids = do
      describe "dubbed" $ do
        let called :: Expression -> Expression -> Expression
            called one two =
              ExApplication
                (ExApplication (ExDispatch ExRoot (AtLabel "жо")) (ArTau (AtLabel "p") one))
                (ArTau (AtLabel "q") two)
        it "puts a name where the term got one and keeps the name of a terminator beside it" $
          dubbed
            (called (ExDispatch hollow (AtLabel "л")) ExTermination)
            (called (ExMeta "n·4") ExTermination)
            (called (ExDispatch hollow (AtLabel "л")) (ExMeta "n·⊥2"))
            `shouldBe` called (ExMeta "n·4") (ExMeta "n·⊥2")
        it "puts a name where the shadow holds a named terminator inside" $
          dubbed
            (called (taken ExTermination) ExRoot)
            (called (ExMeta "n·6") ExRoot)
            (called (taken (ExMeta "n·⊥1")) ExRoot)
            `shouldBe` called (ExMeta "n·6") ExRoot
        it "puts no name where the shadow holds another term" $
          dubbed (called ExRoot ExRoot) (called (ExMeta "n·3") ExRoot) (called hollow ExRoot)
            `shouldBe` called hollow ExRoot
        it "puts no name where the shadow gives the argument to another attribute" $
          dubbed
            (taken ExRoot)
            (taken (ExMeta "n·5"))
            (ExApplication (ExDispatch ExRoot (AtLabel "щи")) (ArTau (AtLabel "ю") ExRoot))
            `shouldBe` ExApplication (ExDispatch ExRoot (AtLabel "щи")) (ArTau (AtLabel "ю") ExRoot)
        it "walks every distinct part once in a call holding the level below it twice" $ do
          let deep :: Expression -> Expression
              deep leaf = iterate (\below -> called below below) leaf !! 60
          found <-
            timeout
              10000000
              ( evaluate
                  ( hashExpression
                      ( dubbed
                          (deep (called ExRoot ExTermination))
                          (deep (called (ExMeta "n·8") ExTermination))
                          (deep (called ExRoot (ExMeta "n·⊥3")))
                      )
                  )
              )
          found `shouldBe` Just (hashExpression (deep (called (ExMeta "n·8") (ExMeta "n·⊥3"))))
      describe "faded" $ do
        it "tells of a name gone from a formation listing its bindings in another order" $
          faded
            (ExFormation [BiTau (AtLabel "ящ") (ExMeta "n·⊥4"), BiTau (AtLabel "ль") hollow])
            (ExFormation [BiTau (AtLabel "ль") hollow, BiTau (AtLabel "ящ") (ExMeta "n·⊥")])
            `shouldBe` True
        it "tells of no name gone from a formation that only lists its bindings in another order" $
          faded
            (ExFormation [BiTau (AtLabel "ящ") (ExMeta "n·⊥4"), BiTau (AtLabel "ль") hollow])
            (ExFormation [BiTau (AtLabel "ль") hollow, BiTau (AtLabel "ящ") (ExMeta "n·⊥4")])
            `shouldBe` False
        it "tells of nothing gone where the terminator was bare before" $
          faded (taken (ExMeta "n·⊥")) (taken (ExMeta "n·⊥9")) `shouldBe` False
        it "walks every distinct part once in a term handing one value to two arguments" $ do
          let deep :: Expression -> Expression
              deep leaf =
                iterate
                  ( \below ->
                      ExApplication
                        (ExApplication (ExDispatch ExRoot (AtLabel "ю")) (ArTau (AtLabel "l") below))
                        (ArTau (AtLabel "r") below)
                  )
                  (taken leaf)
                  !! 60
          timeout 2000000 (evaluate (faded (deep (ExMeta "n·⊥")) (deep (ExMeta "n·⊥2"))))
            >>= (`shouldBe` Just False)
    visibleVoids = do
      describe "disclosed" $
        it "reports only surviving reads in their original order" $ do
          store <- voids
          let quiet = silent store
              name = ExMeta "n·5"
              source attr = ExDispatch (ExFormation [BiVoid attr]) attr
              readVoid attr = fst <$> vacated quiet marks [source attr] (source attr)
              one = AtLabel "first"
              two = AtLabel "second"
          first <- readVoid one
          _ <- readVoid (AtLabel "discarded")
          second <- readVoid two
          let result = ExFormation [BiTau two second, BiTau one first]
          concealed quiet name (bottomed result) (Just result)
          report <- disclosed store name
          fmap (map snd . snd) report `shouldBe` Just [source one, source two]
      describe "legible" $ do
        it "leaves bare a terminator of a void read in silence" $ do
          store <- voids
          (made, _) <-
            vacated
              (silent store)
              marks
              [ExDispatch hollow (AtLabel "ёж")]
              (taken (ExDispatch hollow (AtLabel "ёж")))
          legible store made >>= (`shouldBe` taken (ExMeta "n·⊥"))
        it "keeps the name of a void read aloud after silence" $ do
          store <- voids
          _ <-
            vacated
              (silent store)
              marks
              [ExDispatch hollow (AtLabel "уж")]
              (taken (ExDispatch hollow (AtLabel "уж")))
          (made, _) <-
            vacated store marks [ExDispatch hollow (AtLabel "уж")] (taken (ExDispatch hollow (AtLabel "уж")))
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
    revivedVoids =
      describe "revived" $ do
        it "puts the name of a call back into it" $ do
          store <- voids
          (made, _) <-
            vacated store marks [ExDispatch hollow (AtLabel "уж")] (taken (ExDispatch hollow (AtLabel "уж")))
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
              doubled inner =
                ExApplication
                  (ExApplication (ExDispatch ExRoot (AtLabel "ы")) (ArTau (AtLabel "l") inner))
                  (ArTau (AtLabel "r") inner)
              deep :: Expression
              deep = iterate doubled (taken ExTermination) !! 60
          timeout 2000000 (isJust <$> revived store id deep) >>= (`shouldBe` Just True)
        it "tells of a terminator nobody named in a call of a formation" $ do
          store <- voids
          _ <- kept store (taken ExTermination) (taken (ExMeta "n·⊥5"))
          let nesting :: Expression -> Expression
              nesting body =
                ExFormation
                  [ BiTau
                      (AtLabel "ящ")
                      ( ExFormation
                          [BiTau (AtLabel "ї") (ExApplication (ExDispatch ExRoot (AtLabel "эх")) (ArTau (AtLabel "q") body))]
                      )
                  ]
          revived store id (nesting ExTermination) >>= (`shouldBe` Just (nesting (ExMeta "n·⊥")))
        it "puts the name of a call back into a formation nested in another one" $ do
          store <- voids
          _ <- kept store (taken ExTermination) (taken (ExMeta "n·⊥5"))
          let nesting :: Expression -> Expression
              nesting body =
                ExFormation
                  [BiVoid (AtLabel "ль"), BiTau (AtLabel "ящ") (ExFormation [BiTau (AtLabel "ї") (taken body)])]
          revived store id (nesting ExTermination) >>= (`shouldBe` Just (nesting (ExMeta "n·⊥5")))
        it "walks every distinct part once in a formation holding one value under two attributes" $ do
          store <- voids
          _ <- kept store (taken ExXi) (taken (ExMeta "n·⊥3"))
          let doubled :: Expression -> Expression
              doubled inner = ExFormation [BiTau (AtLabel "лев") inner, BiTau (AtLabel "ñ") (ExDispatch inner (AtLabel "ы"))]
              deep :: Expression
              deep = iterate doubled (taken ExTermination) !! 60
          timeout 2000000 (isJust <$> revived store id deep) >>= (`shouldBe` Just True)
    imprintOverlays = do
      describe "imprinted" $ do
        it "keeps the terminators of the world with no name" $ do
          store <- voids
          _ <- kept store (hollowed ExTermination) (hollowed (ExMeta "n·⊥1"))
          imprinted store (hollowed (taken ExTermination))
          revived store id (hollowed (taken ExTermination))
            >>= (`shouldBe` Just (hollowed (taken (ExMeta "n·⊥"))))
        it "leaves the parts of the world out of what a shadow holds" $ do
          store <- voids
          imprinted store (hollowed (taken ExTermination))
          unprinted store (hollowed (taken (ExMeta "n·⊥"))) >>= (`shouldBe` [])
        it "tells of a named terminator beside a part of the world" $ do
          store <- voids
          imprinted store (hollowed ExTermination)
          unprinted store (ExApplication (hollowed (ExMeta "n·⊥")) (ArTau (AtLabel "ґ") (ExMeta "n·⊥2")))
            >>= ( `shouldBe`
                    [
                      ( ExApplication (hollowed ExTermination) (ArTau (AtLabel "ґ") ExTermination)
                      , ExApplication (hollowed ExTermination) (ArTau (AtLabel "ґ") (ExMeta "n·⊥2"))
                      )
                    ]
                )
      describe "overlaid" $ do
        let copied :: Attribute -> Expression -> Expression
            copied attr body = ExFormation [BiTau (AtLabel "щ") body, BiTau attr ExRoot]
            named :: [Attribute] -> IO Voids
            named attrs = do
              store <- voids
              mapM_
                (\(attr, name) -> kept store (copied attr ExTermination) (copied attr (ExMeta name)))
                (zip attrs ["n·⊥4", "n·⊥9"])
              pure store
            fresh :: Expression -> Expression
            fresh body = ExFormation [BiTau (AtLabel "ю") ExXi, BiTau (AtLabel "щ") body]
        it "puts the name of a terminator into another term at the same place" $ do
          store <- named [AtLabel "ф"]
          overlaid store id [copied (AtLabel "ф") ExTermination] (fresh ExTermination)
            >>= (`shouldBe` fresh (ExMeta "n·⊥4"))
        it "puts the name of a call argument into a call of another target" $ do
          store <- voids
          _ <- kept store (taken ExTermination) (taken (ExMeta "n·⊥2"))
          let other :: Expression -> Expression
              other body = ExApplication (ExDispatch ExRoot (AtLabel "ять")) (ArTau (AtLabel "z") body)
          overlaid store id [taken ExTermination] (other ExTermination) >>= (`shouldBe` other (ExMeta "n·⊥2"))
        it "leaves bare a terminator two terms name differently" $ do
          store <- named [AtLabel "ф", AtLabel "ъ"]
          overlaid
            store
            id
            [copied (AtLabel "ф") ExTermination, copied (AtLabel "ъ") ExTermination]
            (fresh ExTermination)
            >>= (`shouldBe` [(fresh ExTermination, fresh ExTermination)]) . holders
        it "leaves bare a terminator standing at another place" $ do
          store <- named [AtLabel "ф"]
          overlaid
            store
            id
            [ExFormation [BiTau (AtLabel "ы") (copied (AtLabel "ф") ExTermination)]]
            (fresh ExTermination)
            >>= (`shouldBe` [(fresh ExTermination, fresh ExTermination)]) . holders
        it "walks every distinct part once in two terms handing one value to two arguments" $ do
          store <- named [AtLabel "ф"]
          let doubled :: Expression -> Expression
              doubled inner =
                ExApplication
                  (ExApplication (ExDispatch ExRoot (AtLabel "ы")) (ArTau (AtLabel "l") inner))
                  (ArTau (AtLabel "r") inner)
              deep :: Expression -> Expression
              deep bottom = iterate doubled bottom !! 60
          timeout
            2000000
            ( overlaid store id [deep (copied (AtLabel "ф") ExTermination)] (deep (fresh ExTermination))
                >>= evaluate . length . holders
            )
            >>= (`shouldBe` Just 1)
    newVoids = do
      describe "novel" $ do
        let named :: IO Voids
            named = do
              store <- voids
              store <$ kept store (taken ExTermination) (taken (ExMeta "n·⊥6"))
            coupled :: Expression -> Expression -> Expression
            coupled left right = ExFormation [BiTau (AtLabel "лес") left, BiTau (AtLabel "ñ") right]
        it "tells of a terminator in a part no source holds" $ do
          store <- named
          novel
            store
            [coupled (taken ExTermination) ExXi]
            (coupled (taken ExTermination) (taken ExTermination))
            >>= (`shouldBe` True)
        it "tells of no terminator in a part a source holds at the same place" $ do
          store <- named
          novel store [coupled (taken ExTermination) ExXi] (coupled (taken ExTermination) ExRoot)
            >>= (`shouldBe` False)
        it "tells of nothing before any void was named" $ do
          store <- voids
          novel store [ExXi] (taken ExTermination) >>= (`shouldBe` False)
      describe "doubtful" $ do
        it "trusts a term holding one named terminator under two attributes" $ do
          store <- voids
          _ <-
            kept
              store
              (ExFormation [BiTau (AtLabel "ё") ExTermination, BiTau (AtLabel "ł") ExTermination])
              (ExFormation [BiTau (AtLabel "ё") (ExMeta "n·⊥8"), BiTau (AtLabel "ł") (ExMeta "n·⊥8")])
          doubtful store [ExFormation [BiTau (AtLabel "ё") ExTermination, BiTau (AtLabel "ł") ExTermination]]
            >>= (`shouldBe` False)
        it "doubts a term holding a terminator nobody named" $ do
          store <- voids
          doubtful store [taken hollow, taken ExTermination] >>= (`shouldBe` True)
