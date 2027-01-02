{-# LANGUAGE OverloadedStrings #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module DepsSpec where

import AST
  ( Argument (ArTau)
  , Attribute (AtDelta, AtLabel, AtLambda, AtPhi, AtRho)
  , Binding (BiDelta, BiLambda, BiTau, BiVoid)
  , Bytes (BtMany, BtOne)
  , Expression (ExApplication, ExBytes, ExDispatch, ExFormation, ExMeta, ExRoot, ExTermination, ExXi)
  , Function (FnSymbol, Function)
  , hashExpression
  )
import Abridge (abridged)
import Control.Exception (bracket, evaluate)
import Control.Monad (replicateM_, when)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Time
  ( LocalTime (LocalTime)
  , TimeOfDay (TimeOfDay)
  , ZonedTime (ZonedTime)
  , fromGregorian
  , hoursToTimeZone
  )
import Data.Time.Clock.POSIX (getPOSIXTime)
import Deps
  ( Evaluation
      ( EvAnswer
      , EvApplied
      , EvAssumed
      , EvBound
      , EvBoxed
      , EvBuilt
      , EvCast
      , EvData
      , EvDeferred
      , EvDelta
      , EvDispatched
      , EvDiverged
      , EvEmptied
      , EvEvaluated
      , EvFabricated
      , EvFed
      , EvFiring
      , EvGuarded
      , EvHeader
      , EvHeld
      , EvJoined
      , EvLooped
      , EvManufactured
      , EvMemoized
      , EvMorphed
      , EvNormalized
      , EvOpaque
      , EvOpaqued
      , EvParented
      , EvPassed
      , EvRecalled
      , EvRemembered
      , EvRenamed
      , EvReshaped
      , EvRun
      , EvShared
      , EvStarted
      , EvStuck
      , EvStuckOn
      , EvSymbolized
      , EvTaken
      , EvTerm
      , EvUndressed
      , EvUnripe
      , EvWorld
      )
  , Header (Header)
  , Judgment (Dataization, Evaluation, Morphing)
  , Nesting (..)
  , Protocol (..)
  , World (World)
  , abbreviated
  , dontSaveEval
  , dontSaveStep
  , emptyNesting
  , emptyProgress
  , emptyProtocol
  , endEval
  , endEvalXml
  , lettered
  , namedInsert
  , perSecond
  , progressed
  , resited
  , saveStep
  )
import Encoding (Encoding (UNICODE))
import Fixtures (readUtf8, recorded, recordedWhole, recordedXml, recordedXmlWith)
import Forks (Refusal (..), Side (..))
import GHC.Clock (getMonotonicTime)
import Lining (LineFormat (SINGLELINE))
import Logger (LogLevel (DEBUG, ERROR, INFO), setLogConfig)
import Printer (printExpressionWith)
import Sugar (SugarType (SALTY, SWEET))
import System.Directory
  ( createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , getTemporaryDirectory
  , removeDirectoryRecursive
  )
import System.FilePath ((</>))
import System.IO (IOMode (WriteMode), stderr, withFile)
import System.IO.Silently (hCapture_, hSilence)
import System.Timeout (timeout)
import Test.Hspec
  ( Spec
  , after_
  , describe
  , expectationFailure
  , it
  , shouldBe
  , shouldContain
  , shouldEndWith
  , shouldNotContain
  , shouldReturn
  , shouldSatisfy
  )

withScratchDir :: (FilePath -> IO a) -> IO a
withScratchDir =
  bracket
    ( do
        tmp <- getTemporaryDirectory
        stamp <- getPOSIXTime
        pure (tmp </> ("phino-deps-spec-" ++ show (floor (stamp * 1000000) :: Integer)))
    )
    ( \dir -> do
        exists <- doesDirectoryExist dir
        when exists (removeDirectoryRecursive dir)
    )

dated :: Int -> ZonedTime
dated hours = ZonedTime (LocalTime (fromGregorian 2026 10 27) (TimeOfDay 9 41 12)) (hoursToTimeZone hours)

statistics :: String -> [String]
statistics = takeWhile (/= "  </statistics>") . drop 1 . dropWhile (/= "  <statistics>") . lines

spec :: Spec
spec = do
  describe "dontSaveStep" $
    it "is a no-op that never touches the filesystem" $
      withScratchDir $ \dir -> do
        dontSaveStep ExRoot
        exists <- doesDirectoryExist dir
        exists `shouldBe` False

  describe "saveStep" $ do
    it "creates the directory if missing, writes the rendered step and logs it" $ withScratchDir $ \dir -> do
      setLogConfig DEBUG 25
      hSilence [stderr] (saveStep (Just dir) "phi" (pure . show) 3 ExRoot)
      setLogConfig ERROR 25
      let path = dir </> "00003.phi"
      exists <- doesFileExist path
      exists `shouldBe` True
      content <- readFile path
      content `shouldBe` show ExRoot

    it "numbers the file after the given step, zero padded to five digits" $ withScratchDir $ \dir -> do
      saveStep (Just dir) "txt" (pure . show) 42 ExRoot
      exists <- doesFileExist (dir </> "00042.txt")
      exists `shouldBe` True

  describe "progressed" $ after_ (setLogConfig ERROR 25) $ do
    it "passes every record on to the recording function it wraps" $ do
      cursor <- newIORef (emptyProgress 0)
      seen <- newIORef (0 :: Int)
      hSilence
        [stderr]
        ( mapM_
            (progressed cursor 3600 (const (pure "Φ.q")) (const (modifyIORef' seen (+ 1))))
            [EvRun Morphing "Φ", EvFiring 1 "L_x" Morphing ExXi, EvStarted 2 Dataization ExXi]
        )
      count <- readIORef seen
      count `shouldBe` 3

    it "counts the firings when the interval has passed" $ do
      setLogConfig INFO 25
      cursor <- newIORef (emptyProgress 0)
      captured <-
        hCapture_
          [stderr]
          ( replicateM_
              7
              (progressed cursor 0 (const (pure "Φ.q")) dontSaveEval (EvFiring 1 "L_y" Morphing ExXi))
          )
      last (lines captured) `shouldSatisfy` isInfixOf "fired 7 λ functions"

    it "counts the dataizations started when the interval has passed" $ do
      setLogConfig INFO 25
      cursor <- newIORef (emptyProgress 0)
      captured <-
        hCapture_
          [stderr]
          (replicateM_ 4 (progressed cursor 0 (const (pure "Φ.q")) dontSaveEval (EvStarted 3 Dataization ExXi)))
      last (lines captured) `shouldSatisfy` isInfixOf "Started 4 dataizations"
    it "does not count a morphing as a dataization started" $ do
      setLogConfig INFO 25
      cursor <- newIORef (emptyProgress 0)
      captured <-
        hCapture_
          [stderr]
          ( mapM_
              (progressed cursor 0 (const (pure "Φ.q")) dontSaveEval)
              [EvStarted 3 Morphing ExXi, EvStarted 2 Dataization ExXi]
          )
      last (lines captured) `shouldSatisfy` isInfixOf "Started 1 dataizations"

    it "names the site of the latest record" $ do
      setLogConfig INFO 25
      cursor <- newIORef (emptyProgress 0)
      captured <-
        hCapture_
          [stderr]
          (progressed cursor 0 (const (pure "Φ.org.ёж")) dontSaveEval (EvFiring 2 "L_z" Morphing ExXi))
      captured `shouldSatisfy` isInfixOf "now at Φ.org.ёж"

    it "stays silent on a record that comes before the interval has passed" $ do
      setLogConfig INFO 25
      cursor <- newIORef (emptyProgress 0)
      captured <-
        hCapture_
          [stderr]
          ( replicateM_
              5
              (progressed cursor 3600 (const (pure "Φ.q")) dontSaveEval (EvFiring 1 "L_w" Morphing ExXi))
          )
      length (lines captured) `shouldBe` 1

    it "says nothing about a record that carries no site" $ do
      setLogConfig INFO 25
      cursor <- newIORef (emptyProgress 0)
      captured <-
        hCapture_ [stderr] (progressed cursor 0 (const (pure "Φ.q")) dontSaveEval (EvRun Morphing "Φ.k"))
      captured `shouldBe` ""

  describe "abbreviated"
    $ it
      "names every place a named formation stands in a term holding the level below it twice without walking it as a tree"
    $ do
      let doubled :: Expression -> Expression
          doubled half =
            ExApplication
              (ExDispatch ExRoot (AtLabel "ву"))
              (ArTau (AtLabel "жо") (ExFormation [BiTau (AtLabel "ак") half, BiTau (AtLabel "ип") half]))
          names = namedInsert (ExFormation [BiTau (AtLabel "эм") ExRoot]) (ExMeta "n·3·7") Map.empty
      timeout
        10000000
        ( evaluate
            ( abbreviated names (iterate doubled (ExFormation [BiTau (AtLabel "эм") ExRoot]) !! 60)
                == iterate doubled (ExMeta "n·3·7") !! 60
            )
        )
        `shouldReturn` Just True
  describe "lettered"
    $ it
      "names the top of a wide term as far as an abridged printer reads it, never walking the parts below"
    $ do
      let nested :: Int -> Expression
          nested depth =
            foldr
              ( \idx inner ->
                  ExFormation
                    [BiTau (AtLabel "жи") inner, BiTau (AtLabel "ша") (ExDispatch ExRoot (AtLabel (T.pack (show idx))))]
              )
              ExRoot
              [1 .. depth]
          names = namedInsert (ExDispatch ExRoot (AtLabel "юр")) (ExMeta "n·4·1") Map.empty
          forced :: String -> String
          forced text = length text `seq` text
      term <-
        evaluate
          (ExFormation [BiTau AtPhi (ExDispatch ExRoot (AtLabel "юр")), BiTau (AtLabel "жи") (nested 300000)])
      _ <- evaluate (hashExpression term)
      timeout
        300000
        ( evaluate
            ( forced
                ( printExpressionWith
                    (const (abridged True 40))
                    (lettered names Map.empty term)
                    (SWEET, UNICODE, SINGLELINE, 80)
                )
            )
        )
        `shouldReturn` Just "⟦ φ ↦ 𝑛·4·1, +1 ⟧"
  describe "resited" $ do
    it "moves an application made at one site to another" $
      case resited
        (ExDispatch ExRoot (AtLabel "ёж"))
        ExXi
        (EvApplied 2 Morphing (ExFormation []) (ExFormation []) (ExDispatch ExRoot (AtLabel "ёж"))) of
        EvApplied _ _ _ _ site -> site `shouldBe` ExXi
        _ -> expectationFailure "The record did not stay the record it was"
    it "moves a firing asked for at one site to another" $
      case resited ExRoot ExXi (EvFiring 2 "L_ц" Morphing ExRoot) of
        EvFiring _ _ _ site -> site `shouldBe` ExXi
        _ -> expectationFailure "The record did not stay the record it was"
    it "moves a judgment started at one site to another" $
      case resited ExRoot ExXi (EvStarted 2 Morphing ExRoot) of
        EvStarted _ _ site -> site `shouldBe` ExXi
        _ -> expectationFailure "The record did not stay the record it was"
    it "leaves a record made at another site where it was" $
      case resited
        ExRoot
        ExXi
        (EvApplied 2 Morphing (ExFormation []) (ExFormation []) (ExDispatch ExRoot (AtLabel "щ"))) of
        EvApplied _ _ _ _ site -> site `shouldBe` ExDispatch ExRoot (AtLabel "щ")
        _ -> expectationFailure "The record did not stay the record it was"

  describe "saveEval" $ do
    it "writes nothing for the world it is told" $ do
      (_, written) <-
        recorded
          ( \record -> mapM_ record [EvRun Morphing "Φ", EvWorld (ExFormation [BiTau (AtLabel "ёж") (ExFormation [])])]
          )
      filter (isInfixOf "ёж") (lines written) `shouldBe` []
    it "writes an application as a line binding its call to a fresh 𝑛" $ do
      (_, written) <-
        recorded
          ( \record ->
              record
                ( EvApplied
                    1
                    Morphing
                    (ExApplication (ExDispatch ExRoot (AtLabel "ёж")) (ArTau (AtLabel "q") (ExFormation [])))
                    (ExFormation [BiTau (AtLabel "q") (ExFormation [])])
                    (ExDispatch ExRoot (AtLabel "w"))
                )
          )
      take 1 (lines written) `shouldBe` ["  𝑛·0·1 ≔ Φ.ёж( q ↦ ⟦⟧ )  # 𝕄(Φ.w)"]
    it "writes a symbol nothing can fire as opaque, with the attribute taken off it" $ do
      (_, written) <-
        recorded
          ( \record -> record (EvOpaque 1 7 Morphing (ExDispatch (ExFormation [BiLambda (FnSymbol 7)]) (AtLabel "ёж")))
          )
      lines written `shouldBe` ["  opaque 𝜎7  # 𝕄(𝜎7:λ.ёж)"]
    it "writes no emptied record for a terminator nobody named above" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvEmptied 1 (ExMeta "n·⊥9") (ExApplication (ExMeta "n·⊥8") (ArTau (AtLabel "ю") ExRoot))
                ]
          )
      written `shouldNotContain` "emptied"
    it "writes no emptied element for a terminator nobody named above" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvEmptied 1 (ExMeta "n·⊥6") (ExApplication (ExMeta "n·⊥5") (ArTau (AtLabel "я") ExRoot))
                ]
          )
      written `shouldNotContain` "<emptied"
    it "leaves bare a terminator whose name no emptied record gave" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvEmptied 1 (ExMeta "n·⊥4") (ExDispatch (ExFormation [BiVoid (AtLabel "ёж")]) (AtLabel "ёж"))
                , EvHeld
                    (ExApplication (ExDispatch ExRoot (AtLabel "щ")) (ArTau (AtLabel "q") ExTermination))
                    (ExApplication (ExDispatch ExRoot (AtLabel "щ")) (ArTau (AtLabel "q") (ExMeta "n·⊥5")))
                , EvBoxed 1 (ExApplication (ExDispatch ExRoot (AtLabel "щ")) (ArTau (AtLabel "q") ExTermination))
                ]
          )
      last (lines written) `shouldBe` "  boxed 𝑛·0·2 ≔ Φ.щ( q ↦ ⊥ )"
    it "writes the symbol a dispatch off a bare symbol gave" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvStarted 1 Morphing ExRoot
                , EvOpaqued 1 8 (ExDispatch (ExFormation [BiLambda (FnSymbol 7)]) (AtLabel "ёж"))
                ]
          )
      last (lines written) `shouldBe` "  opaque 𝜎8:λ ≔ 𝜎7:λ.ёж"
    it "writes a λ function no entry answers as unanswered, with the attribute taken off it" $ do
      (_, written) <-
        recorded
          ( \record ->
              record
                (EvStuck 1 "L_ёж" Morphing (ExDispatch (ExFormation [BiLambda (Function "L_ёж")]) (AtLabel "уж")))
          )
      lines written `shouldBe` ["  unanswered L_ёж  # 𝕄(L_ёж:λ.уж)"]
    it "writes the formation an application made on a line of its own after the line of the application" $ do
      (_, written) <-
        recorded
          ( \record ->
              record
                ( EvApplied
                    1
                    Morphing
                    (ExApplication (ExDispatch ExRoot (AtLabel "сом")) (ArTau (AtLabel "ус") (ExFormation [])))
                    (ExFormation [BiTau (AtLabel "ус") (ExFormation []), BiTau (AtLabel "хвост") (ExFormation [])])
                    (ExDispatch ExRoot (AtLabel "пруд"))
                )
          )
      last (lines written) `shouldBe` "  𝑛·0·2 ≔ ⟦ ус ↦ ⟦⟧, хвост ↦ ⟦⟧ ⟧"
    it "spells an object an application made by its name on a later line" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvFiring 1 "L_щ" Morphing ExRoot
                , EvApplied
                    2
                    Morphing
                    (ExApplication (ExDispatch ExRoot (AtLabel "ёж")) (ArTau (AtLabel "q") (ExFormation [])))
                    (ExFormation [BiTau (AtLabel "q") (ExFormation [])])
                    ExRoot
                , EvTerm
                    2
                    "𝑛1"
                    Morphing
                    (ExDispatch ExXi (AtLabel "z"))
                    ( ExFormation
                        [ BiTau (AtLabel "z") (ExFormation [BiTau (AtLabel "q") (ExFormation [])])
                        , BiTau (AtLabel "у") (ExFormation [])
                        ]
                    )
                ]
          )
      last (lines written) `shouldBe` "    𝑛1·1 ≔ ⟦ z ↦ 𝑛·1·2, у ↦ ⟦⟧ ⟧  # 𝕄(ξ.z)"
    it "numbers the answer of a firing past the objects applications made inside it" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvFiring 1 "L_ю" Morphing ExRoot
                , EvBuilt 2 (ExApplication (ExDispatch ExRoot (AtLabel "ёж")) (ArTau (AtLabel "q") (ExFormation [])))
                , EvApplied
                    2
                    Morphing
                    (ExApplication (ExDispatch ExRoot (AtLabel "ёж")) (ArTau (AtLabel "q") (ExFormation [])))
                    (ExFormation [BiTau (AtLabel "q") (ExFormation [])])
                    ExRoot
                , EvAnswer 2 (ExFormation [BiTau (AtLabel "q") (ExFormation [])])
                ]
          )
      last (lines written) `shouldBe` "    𝑛·1·4 ≔ 𝑛·1·3  # 𝕄(𝑛·1·1)"
    it "spells an application an earlier line wrote by its name in the argument of a later one" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvApplied
                    1
                    Morphing
                    (ExApplication (ExDispatch ExRoot (AtLabel "ёж")) (ArTau (AtLabel "q") (ExFormation [])))
                    (ExFormation [BiTau (AtLabel "q") (ExFormation [])])
                    ExRoot
                , EvApplied
                    1
                    Morphing
                    ( ExApplication
                        (ExDispatch ExRoot (AtLabel "жук"))
                        ( ArTau
                            (AtLabel "w")
                            (ExApplication (ExDispatch ExRoot (AtLabel "ёж")) (ArTau (AtLabel "q") (ExFormation [])))
                        )
                    )
                    ( ExFormation
                        [ BiTau
                            (AtLabel "w")
                            (ExApplication (ExDispatch ExRoot (AtLabel "ёж")) (ArTau (AtLabel "q") (ExFormation [])))
                        ]
                    )
                    ExRoot
                ]
          )
      lines written `shouldContain` ["  𝑛·0·3 ≔ Φ.жук( w ↦ 𝑛·0·1 )  # 𝕄(Φ)"]
    it
      "spells an application made again by its head and argument rather than by the name of the first one"
      $ do
        (_, written) <-
          recorded
            ( \record ->
                replicateM_
                  2
                  ( record
                      ( EvApplied
                          1
                          Morphing
                          (ExApplication (ExDispatch ExRoot (AtLabel "ёж")) (ArTau (AtLabel "q") (ExFormation [])))
                          (ExFormation [BiTau (AtLabel "q") (ExFormation [])])
                          ExRoot
                      )
                  )
            )
        lines written `shouldContain` ["  𝑛·0·3 ≔ Φ.ёж( q ↦ ⟦⟧ )  # 𝕄(Φ)"]
    it "spells the formation an application made again in full rather than by the name of the first one" $ do
      (_, written) <-
        recorded
          ( \record ->
              replicateM_
                2
                ( record
                    ( EvApplied
                        1
                        Morphing
                        (ExApplication (ExDispatch ExRoot (AtLabel "карп")) (ArTau (AtLabel "плавник") (ExFormation [])))
                        (ExFormation [BiTau (AtLabel "плавник") (ExFormation []), BiTau (AtLabel "чешуя") (ExFormation [])])
                        ExRoot
                    )
                )
          )
      last (lines written) `shouldBe` "  𝑛·0·4 ≔ ⟦ плавник ↦ ⟦⟧, чешуя ↦ ⟦⟧ ⟧"
    it "writes the datum the delta rule found under a name of its own" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [EvFiring 1 "L_ж" Dataization ExRoot, EvDelta 2 (BtMany ["1F", "E0"]), EvDelta 2 (BtOne "33")]
          )
      last (lines written) `shouldBe` "    𝛿·1·2 ≔ 33-"
    it "comments a datum of eight bytes with the whole number it holds as a double" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvFiring 1 "L_ж" Dataization ExRoot
                , EvDelta 2 (BtMany ["40", "45", "00", "00", "00", "00", "00", "00"])
                ]
          )
      last (lines written) `shouldBe` "    𝛿·1·1 ≔ 40-45-00-00-00-00-00-00  # 42.0"
    it "comments a datum of eight bytes with the fraction it holds" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvFiring 1 "L_ж" Dataization ExRoot
                , EvDelta 2 (BtMany ["C0", "09", "1E", "B8", "51", "EB", "85", "1F"])
                ]
          )
      last (lines written) `shouldBe` "    𝛿·1·1 ≔ C0-09-1E-B8-51-EB-85-1F  # -3.14"
    it "spells the datum of an operand by the name the delta rule just gave it" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvFiring 1 "L_ж" Dataization ExRoot
                , EvDelta 3 (BtOne "7F")
                , EvData 2 "𝛿1" (ExDispatch ExXi (AtLabel "щ")) (Right (BtOne "7F"))
                ]
          )
      last (lines written) `shouldBe` "    𝛿1·1 ≔ 𝛿·1·1  # 𝔻(ξ.щ)"
    it "writes the symbol a dataization came down to under a name of its own" $ do
      (_, written) <- recorded (\record -> mapM_ record [EvRun Dataization "Φ", EvManufactured 1 12])
      lines written `shouldBe` ["𝔻(Φ):", "  𝛿·0·1 ≔ 𝔻(𝜎12:λ)"]
    it "counts the symbols a dataization came down to with the data the delta rule found" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvFiring 1 "L_ж" Dataization ExRoot
                , EvDelta 3 (BtOne "7F")
                , EvManufactured 3 32
                ]
          )
      last (lines written) `shouldBe` "      𝛿·1·2 ≔ 𝔻(𝜎32:λ)"
    it "spells the symbol of an operand by the name the dataization just gave it" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvFiring 1 "L_ж" Dataization ExRoot
                , EvManufactured 3 32
                , EvData 2 "𝛿1" (ExDispatch ExXi (AtLabel "щ")) (Left 32)
                ]
          )
      last (lines written) `shouldBe` "    𝛿1·1 ≔ 𝛿·1·1  # 𝔻(ξ.щ)"
    it "spells the symbol of an operand in full when the line before it named another symbol" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvFiring 1 "L_ж" Dataization ExRoot
                , EvManufactured 3 31
                , EvData 2 "𝛿1" (ExDispatch ExXi (AtLabel "щ")) (Left 32)
                ]
          )
      last (lines written) `shouldBe` "    𝛿1·1 ≔ 𝔻(𝜎32:λ)  # 𝔻(ξ.щ)"
    it
      "writes the term a morphing came to as a line binding it to a fresh 𝑛 under the heading of the morphing"
      $ do
        (_, written) <-
          recorded
            ( \record ->
                mapM_
                  record
                  [ EvRun Morphing "Φ"
                  , EvStarted 1 Morphing (ExDispatch ExRoot (AtLabel "жук"))
                  , EvMorphed 2 (ExDispatch ExRoot (AtLabel "щука"))
                  ]
            )
        lines written `shouldBe` ["𝕄(Φ):", "  𝕄(Φ.жук):", "    morphed 𝑛·0·1 ≔ Φ.щука"]
    it "writes the term a meta was shared for as a line binding that meta" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvStarted 1 Morphing (ExDispatch ExRoot (AtLabel "сом"))
                , EvShared
                    2
                    (ExMeta "n·1")
                    ( ExApplication
                        (ExDispatch ExRoot (AtLabel "карп"))
                        (ArTau (AtLabel "икра") (ExDispatch ExRoot (AtLabel "линь")))
                    )
                ]
          )
      lines written `shouldBe` ["𝕄(Φ):", "  𝕄(Φ.сом):", "    shared 𝑛·1 ≔ Φ.карп( икра ↦ Φ.линь )"]
    it
      "writes the term a normalization came to as a line binding it to a fresh 𝑛 and naming what it came from"
      $ do
        (_, written) <-
          recorded
            ( \record ->
                mapM_
                  record
                  [ EvRun Morphing "Φ"
                  , EvStarted 1 Morphing (ExDispatch ExRoot (AtLabel "лось"))
                  , EvNormalized
                      2
                      (ExDispatch (ExDispatch ExRoot (AtLabel "кедр")) (AtLabel "шишка"))
                      (ExDispatch ExRoot (AtLabel "выпь"))
                  ]
            )
        lines written `shouldBe` ["𝕄(Φ):", "  𝕄(Φ.лось):", "    normalized 𝑛·0·1 ≔ Φ.выпь  # Φ.кедр.шишка"]
    it "names the term a normalization came from by the line that wrote it" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvStarted 1 Morphing (ExDispatch ExRoot (AtLabel "ива"))
                , EvMorphed 2 (ExFormation [BiTau (AtLabel "лист") (ExFormation [])])
                , EvNormalized
                    2
                    ( ExApplication
                        (ExFormation [BiTau (AtLabel "лист") (ExFormation [])])
                        (ArTau (AtLabel "сок") (ExDispatch ExRoot (AtLabel "клён")))
                    )
                    ExTermination
                ]
          )
      last (lines written) `shouldBe` "    normalized 𝑛·0·2 ≔ ⊥  # 𝑛·0·1( сок ↦ Φ.клён )"
    it "writes no line for a normalization that came to a term an earlier line named" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvStarted 1 Morphing (ExDispatch ExRoot (AtLabel "ель"))
                , EvMorphed 2 (ExFormation [BiTau (AtLabel "хвоя") (ExFormation [])])
                , EvNormalized
                    2
                    (ExApplication (ExFormation [BiTau (AtLabel "хвоя") (ExFormation [])]) (ArTau AtRho ExRoot))
                    (ExFormation [BiTau (AtLabel "хвоя") (ExFormation [])])
                ]
          )
      lines written `shouldBe` ["𝕄(Φ):", "  𝕄(Φ.ель):", "    morphed 𝑛·0·1 ≔ ⟦⟧:хвоя"]
    it "spells the term a morphing came to by the name of the formation an application made" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvStarted 1 Morphing (ExDispatch ExRoot (AtLabel "w"))
                , EvApplied
                    2
                    Morphing
                    (ExApplication (ExDispatch ExRoot (AtLabel "ёж")) (ArTau (AtLabel "q") (ExFormation [])))
                    (ExFormation [BiTau (AtLabel "q") (ExFormation [])])
                    (ExDispatch ExRoot (AtLabel "w"))
                , EvMorphed 2 (ExFormation [BiTau (AtLabel "q") (ExFormation [])])
                ]
          )
      last (lines written) `shouldBe` "    morphed 𝑛·0·3 ≔ 𝑛·0·2"
    it "numbers a box step past the term the morphing before it came to, as the markup does" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ.e"
                , EvStarted 1 Morphing (ExDispatch ExRoot (AtLabel "e"))
                , EvApplied
                    2
                    Morphing
                    ( ExApplication
                        (ExDispatch ExRoot (AtLabel "байт"))
                        (ArTau AtPhi (ExFormation [BiLambda (FnSymbol 1)]))
                    )
                    (ExFormation [BiTau AtPhi (ExFormation [BiLambda (FnSymbol 1)])])
                    (ExDispatch ExRoot (AtLabel "e"))
                , EvMorphed 2 (ExFormation [BiTau AtPhi (ExFormation [BiLambda (FnSymbol 1)])])
                , EvBoxed 1 (ExDispatch (ExFormation [BiTau AtPhi (ExFormation [BiLambda (FnSymbol 1)])]) AtPhi)
                ]
          )
      last (lines written) `shouldBe` "  boxed 𝑛·0·4 ≔ 𝑛·0·3.φ"
    it "names the term a morphing came to in the box after it" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvStarted 1 Morphing (ExDispatch ExRoot (AtLabel "жук"))
                , EvMorphed 2 (ExFormation [BiTau AtPhi (ExDispatch ExRoot (AtLabel "щука"))])
                , EvBoxed 1 (ExDispatch (ExFormation [BiTau AtPhi (ExDispatch ExRoot (AtLabel "щука"))]) AtPhi)
                ]
          )
      last (lines written) `shouldBe` "  boxed 𝑛·0·2 ≔ 𝑛·0·1.φ"
    it
      "names the term a morphing came to by its meta in the box after it, though an application named it before"
      $ do
        (_, written) <-
          recorded
            ( \record ->
                mapM_
                  record
                  [ EvRun Dataization "Φ.ю"
                  , EvStarted 1 Morphing (ExDispatch ExRoot (AtLabel "ю"))
                  , EvApplied
                      2
                      Morphing
                      (ExApplication (ExDispatch ExRoot (AtLabel "хорь")) (ArTau (AtLabel "ось") (ExFormation [])))
                      (ExFormation [BiTau (AtLabel "ось") (ExFormation []), BiTau AtPhi (ExDispatch ExXi (AtLabel "ось"))])
                      (ExDispatch ExRoot (AtLabel "ю"))
                  , EvMorphed
                      2
                      (ExFormation [BiTau (AtLabel "ось") (ExFormation []), BiTau AtPhi (ExDispatch ExXi (AtLabel "ось"))])
                  , EvBoxed
                      1
                      ( ExDispatch
                          (ExFormation [BiTau (AtLabel "ось") (ExFormation []), BiTau AtPhi (ExDispatch ExXi (AtLabel "ось"))])
                          AtPhi
                      )
                  ]
            )
        last (lines written) `shouldBe` "  boxed 𝑛·0·4 ≔ 𝑛·0·3.φ"
    it "writes a pass of an undress line as a line naming the φ it took off the term a morphing came to" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvMorphed 2 (ExFormation [BiTau AtPhi (ExDispatch ExRoot (AtLabel "щегол"))])
                , EvUndressed 2 (ExDispatch (ExFormation [BiTau AtPhi (ExDispatch ExRoot (AtLabel "щегол"))]) AtPhi)
                ]
          )
      last (lines written) `shouldBe` "    undressed 𝑛·1·2 ≔ 𝑛·1·1.φ"
    it "names the morphing after a pass of an undress line by the meta of that pass" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvMorphed 2 (ExFormation [BiTau AtPhi (ExDispatch ExRoot (AtLabel "сокол"))])
                , EvUndressed 2 (ExDispatch (ExFormation [BiTau AtPhi (ExDispatch ExRoot (AtLabel "сокол"))]) AtPhi)
                , EvStarted
                    2
                    Morphing
                    (ExDispatch (ExFormation [BiTau AtPhi (ExDispatch ExRoot (AtLabel "сокол"))]) AtPhi)
                , EvMorphed 3 (ExDispatch ExRoot (AtLabel "сокол"))
                ]
          )
      lines written `shouldContain` ["    𝕄(𝑛·1·2):", "      morphed 𝑛·1·3 ≔ Φ.сокол"]
    it "spells the datum of an operand in full when the line before it found no datum" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvFiring 1 "L_ж" Dataization ExRoot
                , EvDelta 3 (BtOne "7F")
                , EvFiring 2 "L_з" Dataization ExRoot
                , EvData 2 "𝛿1" (ExDispatch ExXi (AtLabel "щ")) (Right (BtOne "7F"))
                ]
          )
      last (lines written) `shouldBe` "    𝛿1·1 ≔ 7F-  # 𝔻(ξ.щ)"
    it "writes no heading for a judgment nothing stood under" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvStarted 1 Morphing (ExDispatch ExRoot (AtLabel "w"))
                , EvDelta 1 (BtOne "0A")
                ]
          )
      lines written `shouldBe` ["𝔻(Φ):", "  𝛿·0·1 ≔ 0A-"]
    it "writes the heading of a judgment above the first line under it and drops the comment naming it" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvStarted 1 Morphing (ExDispatch ExRoot (AtLabel "w"))
                , EvApplied
                    2
                    Morphing
                    (ExApplication (ExDispatch ExRoot (AtLabel "ёж")) (ArTau (AtLabel "q") (ExFormation [])))
                    (ExFormation [BiTau (AtLabel "q") (ExFormation [])])
                    (ExDispatch ExRoot (AtLabel "w"))
                ]
          )
      lines written `shouldBe` ["𝔻(Φ):", "  𝕄(Φ.w):", "    𝑛·0·1 ≔ Φ.ёж( q ↦ ⟦⟧ )", "    𝑛·0·2 ≔ ⟦⟧:q"]
    it "keeps the comment of a line made at a site other than the one of its block" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ.w"
                , EvApplied
                    1
                    Morphing
                    (ExApplication (ExDispatch ExRoot (AtLabel "ёж")) (ArTau (AtLabel "q") (ExFormation [])))
                    (ExFormation [BiTau (AtLabel "q") (ExFormation [])])
                    (ExDispatch ExRoot (AtLabel "е"))
                ]
          )
      lines written `shouldContain` ["  𝑛·0·1 ≔ Φ.ёж( q ↦ ⟦⟧ )  # 𝕄(Φ.е)"]
    it "keeps the comment of a line made by a judgment other than the one of its block" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ.w"
                , EvApplied
                    1
                    Morphing
                    (ExApplication (ExDispatch ExRoot (AtLabel "ёж")) (ArTau (AtLabel "q") (ExFormation [])))
                    (ExFormation [BiTau (AtLabel "q") (ExFormation [])])
                    (ExDispatch ExRoot (AtLabel "w"))
                ]
          )
      lines written `shouldContain` ["  𝑛·0·1 ≔ Φ.ёж( q ↦ ⟦⟧ )  # 𝕄(Φ.w)"]
    it "drops the comment of a firing the judgment of its block asked for at its site" $ do
      (_, written) <-
        recorded (\record -> mapM_ record [EvRun Dataization "Φ", EvFiring 1 "L_ш" Dataization ExRoot])
      last (lines written) `shouldBe` "  𝔼(L_ш):"
    it "keeps the comment of a line standing in a firing" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ш" Morphing ExRoot
                , EvApplied
                    2
                    Morphing
                    (ExApplication (ExDispatch ExRoot (AtLabel "ёж")) (ArTau (AtLabel "q") (ExFormation [])))
                    (ExFormation [BiTau (AtLabel "q") (ExFormation [])])
                    ExRoot
                ]
          )
      lines written `shouldContain` ["    𝑛·1·1 ≔ Φ.ёж( q ↦ ⟦⟧ )  # 𝕄(Φ)"]
    it "writes one heading for two blocks of one judgment at one site in a row" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvStarted 1 Morphing (ExDispatch ExRoot (AtLabel "w"))
                , EvApplied
                    2
                    Morphing
                    (ExApplication (ExDispatch ExRoot (AtLabel "ёж")) (ArTau (AtLabel "q") (ExFormation [])))
                    (ExFormation [BiTau (AtLabel "q") (ExFormation [])])
                    (ExDispatch ExRoot (AtLabel "w"))
                , EvStarted 1 Morphing (ExDispatch ExRoot (AtLabel "w"))
                , EvApplied
                    2
                    Morphing
                    (ExApplication (ExDispatch ExRoot (AtLabel "ёж")) (ArTau (AtLabel "q") (ExFormation [])))
                    (ExFormation [BiTau (AtLabel "q") (ExFormation [])])
                    (ExDispatch ExRoot (AtLabel "w"))
                ]
          )
      length (filter (== "  𝕄(Φ.w):") (lines written)) `shouldBe` 1
    it "writes the heading again for a block that follows a line beside it" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvStarted 1 Morphing (ExDispatch ExRoot (AtLabel "w"))
                , EvApplied
                    2
                    Morphing
                    (ExApplication (ExDispatch ExRoot (AtLabel "ёж")) (ArTau (AtLabel "q") (ExFormation [])))
                    (ExFormation [BiTau (AtLabel "q") (ExFormation [])])
                    (ExDispatch ExRoot (AtLabel "w"))
                , EvDelta 1 (BtOne "0B")
                , EvStarted 1 Morphing (ExDispatch ExRoot (AtLabel "w"))
                , EvApplied
                    2
                    Morphing
                    (ExApplication (ExDispatch ExRoot (AtLabel "ёж")) (ArTau (AtLabel "q") (ExFormation [])))
                    (ExFormation [BiTau (AtLabel "q") (ExFormation [])])
                    (ExDispatch ExRoot (AtLabel "w"))
                ]
          )
      length (filter (== "  𝕄(Φ.w):") (lines written)) `shouldBe` 2
    it "writes the box step of a dataization as a line naming the φ it took" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvStarted 1 Morphing (ExDispatch ExRoot (AtLabel "гнёт"))
                , EvApplied
                    2
                    Morphing
                    (ExApplication (ExDispatch ExRoot (AtLabel "щур")) (ArTau (AtLabel "ял") (ExFormation [])))
                    (ExFormation [BiTau (AtLabel "ял") (ExFormation []), BiTau AtPhi (ExDispatch ExXi (AtLabel "ял"))])
                    (ExDispatch ExRoot (AtLabel "гнёт"))
                , EvBoxed
                    1
                    ( ExDispatch
                        (ExFormation [BiTau (AtLabel "ял") (ExFormation []), BiTau AtPhi (ExDispatch ExXi (AtLabel "ял"))])
                        AtPhi
                    )
                ]
          )
      lines written
        `shouldBe` [ "𝔻(Φ):"
                   , "  𝕄(Φ.гнёт):"
                   , "    𝑛·0·1 ≔ Φ.щур( ял ↦ ⟦⟧ )"
                   , "    𝑛·0·2 ≔ ⟦ ял ↦ ⟦⟧, φ ↦ ял ⟧"
                   , "  boxed 𝑛·0·3 ≔ 𝑛·0·2.φ"
                   ]
    it "writes the heading again for a morphing that follows a box step" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvStarted 1 Morphing (ExDispatch ExRoot (AtLabel "гнёт"))
                , EvApplied
                    2
                    Morphing
                    (ExApplication (ExDispatch ExRoot (AtLabel "щур")) (ArTau (AtLabel "ял") (ExFormation [])))
                    (ExFormation [BiTau (AtLabel "ял") (ExFormation []), BiTau AtPhi (ExDispatch ExXi (AtLabel "ял"))])
                    (ExDispatch ExRoot (AtLabel "гнёт"))
                , EvBoxed
                    1
                    ( ExDispatch
                        (ExFormation [BiTau (AtLabel "ял") (ExFormation []), BiTau AtPhi (ExDispatch ExXi (AtLabel "ял"))])
                        AtPhi
                    )
                , EvStarted 1 Morphing (ExDispatch ExRoot (AtLabel "гнёт"))
                , EvApplied
                    2
                    Morphing
                    (ExApplication (ExDispatch ExRoot (AtLabel "щур")) (ArTau (AtLabel "ял") (ExBytes (BtOne "3C"))))
                    (ExFormation [BiTau (AtLabel "ял") (ExBytes (BtOne "3C"))])
                    (ExDispatch ExRoot (AtLabel "гнёт"))
                ]
          )
      length (filter (== "  𝕄(Φ.гнёт):") (lines written)) `shouldBe` 2
    it "names the world it is told by Φ in the line of a box step" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvWorld
                    ( ExFormation
                        [BiTau (AtLabel "вьюн") (ExFormation []), BiTau AtPhi (ExDispatch ExXi (AtLabel "вьюн"))]
                    )
                , EvBoxed
                    1
                    ( ExDispatch
                        ( ExFormation
                            [BiTau (AtLabel "вьюн") (ExFormation []), BiTau AtPhi (ExDispatch ExXi (AtLabel "вьюн"))]
                        )
                        AtPhi
                    )
                ]
          )
      last (lines written) `shouldBe` "  boxed 𝑛·0·1 ≔ Φ.φ"
    it "names a morphing that follows a box step by the meta the box step bound" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvWorld
                    ( ExFormation
                        [BiTau (AtLabel "кулик") (ExFormation []), BiTau AtPhi (ExDispatch ExXi (AtLabel "кулик"))]
                    )
                , EvBoxed
                    1
                    ( ExDispatch
                        ( ExFormation
                            [BiTau (AtLabel "кулик") (ExFormation []), BiTau AtPhi (ExDispatch ExXi (AtLabel "кулик"))]
                        )
                        AtPhi
                    )
                , EvStarted
                    1
                    Morphing
                    ( ExDispatch
                        ( ExFormation
                            [BiTau (AtLabel "кулик") (ExFormation []), BiTau AtPhi (ExDispatch ExXi (AtLabel "кулик"))]
                        )
                        AtPhi
                    )
                , EvApplied
                    2
                    Morphing
                    (ExApplication (ExDispatch ExRoot (AtLabel "чиж")) (ArTau (AtLabel "уж") (ExBytes (BtOne "5E"))))
                    (ExFormation [BiTau (AtLabel "уж") (ExBytes (BtOne "5E"))])
                    ( ExDispatch
                        ( ExFormation
                            [BiTau (AtLabel "кулик") (ExFormation []), BiTau AtPhi (ExDispatch ExXi (AtLabel "кулик"))]
                        )
                        AtPhi
                    )
                ]
          )
      lines written `shouldContain` ["  boxed 𝑛·0·1 ≔ Φ.φ", "  𝕄(𝑛·0·1):"]
    it "spells out again the φ a box step takes once more" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvWorld
                    ( ExFormation
                        [BiTau (AtLabel "лунь") (ExFormation []), BiTau AtPhi (ExDispatch ExXi (AtLabel "лунь"))]
                    )
                , EvBoxed
                    1
                    ( ExDispatch
                        ( ExFormation
                            [BiTau (AtLabel "лунь") (ExFormation []), BiTau AtPhi (ExDispatch ExXi (AtLabel "лунь"))]
                        )
                        AtPhi
                    )
                , EvBoxed
                    1
                    ( ExDispatch
                        ( ExFormation
                            [BiTau (AtLabel "лунь") (ExFormation []), BiTau AtPhi (ExDispatch ExXi (AtLabel "лунь"))]
                        )
                        AtPhi
                    )
                ]
          )
      last (lines written) `shouldBe` "  boxed 𝑛·0·2 ≔ Φ.φ"
    it "names the answer of a firing by its line in the box step that takes its φ" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvFiring 1 "L_дрозд" Dataization ExRoot
                , EvBuilt
                    2
                    ( ExFormation
                        [ BiTau
                            AtPhi
                            ( ExApplication
                                (ExDispatch ExRoot (AtLabel "сыч"))
                                (ArTau AtPhi (ExFormation [BiLambda (FnSymbol 4)]))
                            )
                        ]
                    )
                , EvAnswer
                    2
                    ( ExFormation
                        [ BiTau
                            AtPhi
                            ( ExApplication
                                (ExDispatch ExRoot (AtLabel "сыч"))
                                (ArTau AtPhi (ExFormation [BiLambda (FnSymbol 4)]))
                            )
                        ]
                    )
                , EvBoxed
                    1
                    ( ExDispatch
                        ( ExFormation
                            [ BiTau
                                AtPhi
                                ( ExApplication
                                    (ExDispatch ExRoot (AtLabel "сыч"))
                                    (ArTau AtPhi (ExFormation [BiLambda (FnSymbol 4)]))
                                )
                            ]
                        )
                        AtPhi
                    )
                ]
          )
      last (lines written) `shouldBe` "  boxed 𝑛·0·1 ≔ 𝑛·1·2.φ"
    it
      "names the answer of a firing by its line in the box step after it, though a morphing named it before"
      $ do
        (_, written) <-
          recorded
            ( \record ->
                mapM_
                  record
                  [ EvRun Dataization "Φ"
                  , EvFiring 1 "L_выдра" Dataization ExRoot
                  , EvBuilt
                      2
                      (ExFormation [BiTau (AtLabel "кот") (ExFormation []), BiTau AtPhi (ExDispatch ExXi (AtLabel "кот"))])
                  , EvMorphed
                      2
                      (ExFormation [BiTau (AtLabel "кот") (ExFormation []), BiTau AtPhi (ExDispatch ExXi (AtLabel "кот"))])
                  , EvAnswer
                      2
                      (ExFormation [BiTau (AtLabel "кот") (ExFormation []), BiTau AtPhi (ExDispatch ExXi (AtLabel "кот"))])
                  , EvBoxed
                      1
                      ( ExDispatch
                          (ExFormation [BiTau (AtLabel "кот") (ExFormation []), BiTau AtPhi (ExDispatch ExXi (AtLabel "кот"))])
                          AtPhi
                      )
                  ]
            )
        last (lines written) `shouldBe` "  boxed 𝑛·0·1 ≔ 𝑛·1·3.φ"
    it "names the answer of a join by its line in the box step that takes its φ" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvFiring 1 "L_клёст" Dataization ExRoot
                , EvTaken
                    2
                    ( ExFormation
                        [ BiTau (AtLabel "жук") (ExFormation [BiLambda (FnSymbol 7)])
                        , BiTau AtPhi (ExDispatch ExXi (AtLabel "жук"))
                        ]
                    )
                , EvBoxed
                    1
                    ( ExDispatch
                        ( ExFormation
                            [ BiTau (AtLabel "жук") (ExFormation [BiLambda (FnSymbol 7)])
                            , BiTau AtPhi (ExDispatch ExXi (AtLabel "жук"))
                            ]
                        )
                        AtPhi
                    )
                ]
          )
      last (lines written) `shouldBe` "  boxed 𝑛·0·1 ≔ 𝑛·1·1.φ"
    it "keeps the mode of a cut made at the site of its block" $ do
      (_, written) <-
        recorded
          (\record -> mapM_ record [EvRun Morphing "Φ", EvLooped 1 Morphing (ExFormation []) ExRoot Nothing])
      last (lines written) `shouldBe` "  looped ⟦⟧"
    it "writes a cut that answered a copy no fact names as the copy itself" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvLooped 1 Dataization (ExFormation []) ExRoot (Just (31, ExFormation [BiTau (AtLabel "ъ") ExRoot]))
                ]
          )
      last (lines written) `shouldBe` "  looped 𝜎31 ≔ Φ:ъ  # repeats ⟦⟧"
    it "writes a cut that answered a copy no fact names by the name a line gave the copy" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvMorphed 1 (ExFormation [BiTau (AtLabel "щука") ExRoot])
                , EvLooped
                    1
                    Dataization
                    (ExFormation [])
                    ExRoot
                    (Just (27, ExFormation [BiTau (AtLabel "щука") ExRoot]))
                ]
          )
      last (lines written) `shouldBe` "  looped 𝜎27 ≔ 𝑛·0·1  # repeats ⟦⟧"
    it
      "writes a cut that answered a dispatch off a copy no fact names as that dispatch off the name of the copy"
      $ do
        (_, written) <-
          recorded
            ( \record ->
                mapM_
                  record
                  [ EvRun Morphing "Φ"
                  , EvMorphed 1 (ExFormation [BiTau (AtLabel "язь") ExRoot])
                  , EvLooped
                      1
                      Morphing
                      (ExFormation [])
                      ExRoot
                      (Just (23, ExDispatch (ExFormation [BiTau (AtLabel "язь") ExRoot]) (AtLabel "хвост")))
                  ]
            )
        last (lines written) `shouldBe` "  looped 𝜎23 ≔ 𝑛·0·1.хвост  # repeats ⟦⟧"
    it "names the copy a path made in the fact it remembers" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvRemembered
                    1
                    (ExFormation [BiTau AtPhi (ExDispatch ExXi (AtLabel "ёж"))])
                    (ExDispatch ExRoot (AtLabel "клён"))
                ]
          )
      last (lines written) `shouldBe` "  remembered 𝑛·0·1 ≡ Φ.клён  # ёж:φ"
    it "writes a fact about a named copy by its name alone" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvApplied
                    1
                    Morphing
                    (ExApplication (ExDispatch ExRoot (AtLabel "ива")) (ArTau (AtLabel "у") ExRoot))
                    (ExFormation [BiTau AtPhi (ExDispatch ExXi (AtLabel "у"))])
                    ExRoot
                , EvRemembered
                    1
                    (ExFormation [BiTau AtPhi (ExDispatch ExXi (AtLabel "у"))])
                    (ExApplication (ExDispatch ExRoot (AtLabel "ива")) (ArTau (AtLabel "у") ExRoot))
                ]
          )
      last (lines written) `shouldBe` "  remembered 𝑛·0·2 ≡ 𝑛·0·1"
    it
      "recalls a fact by the names its remembered line gave both sides, after a morphed line renamed the term"
      $ do
        (_, written) <-
          recorded
            ( \record ->
                mapM_
                  record
                  [ EvRun Morphing "Φ"
                  , EvRemembered
                      1
                      (ExFormation [BiTau (AtLabel "ель") (ExFormation []), BiTau AtPhi (ExDispatch ExXi (AtLabel "ель"))])
                      (ExDispatch ExRoot (AtLabel "пихта"))
                  , EvMorphed
                      1
                      (ExFormation [BiTau (AtLabel "ель") (ExFormation []), BiTau AtPhi (ExDispatch ExXi (AtLabel "ель"))])
                  , EvRecalled
                      1
                      (ExFormation [BiTau (AtLabel "ель") (ExFormation []), BiTau AtPhi (ExDispatch ExXi (AtLabel "ель"))])
                      (ExDispatch ExRoot (AtLabel "пихта"))
                  ]
            )
        last (lines written) `shouldBe` "  recalled 𝑛·0·1 ⇒ Φ.пихта"
    it "keeps the name of a bottom a recalled line names for the copy it was remembered for" $ do
      let object = ExFormation [BiTau (AtLabel "g") ExTermination, BiTau AtPhi ExRoot]
          call =
            ExApplication
              (ExFormation [BiVoid (AtLabel "g"), BiTau AtPhi ExRoot])
              (ArTau (AtLabel "g") ExTermination)
          named =
            ExApplication
              (ExFormation [BiVoid (AtLabel "g"), BiTau AtPhi ExRoot])
              (ArTau (AtLabel "g") (ExMeta "n·⊥4"))
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvEmptied 1 (ExMeta "n·⊥4") (ExDispatch (ExFormation [BiVoid (AtLabel "cant")]) (AtLabel "cant"))
                , EvHeld call named
                , EvRemembered 1 object call
                , EvRecalled 1 object call
                ]
          )
      last (lines written) `shouldBe` "  recalled 𝑛·0·2 ⇒ ⟦ g ↦ ∅, φ ↦ Φ ⟧( g ↦ 𝑛·0·1 )"
    it "leaves bare a bottom a recalled line names after an equal copy from another void faded it" $ do
      let object = ExFormation [BiTau (AtLabel "g") ExTermination, BiTau AtPhi ExRoot]
          call =
            ExApplication
              (ExFormation [BiVoid (AtLabel "g"), BiTau AtPhi ExRoot])
              (ArTau (AtLabel "g") ExTermination)
          named =
            ExApplication
              (ExFormation [BiVoid (AtLabel "g"), BiTau AtPhi ExRoot])
              (ArTau (AtLabel "g") (ExMeta "n·⊥4"))
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvEmptied 1 (ExMeta "n·⊥4") (ExDispatch (ExFormation [BiVoid (AtLabel "cant")]) (AtLabel "cant"))
                , EvHeld call named
                , EvRemembered 1 object call
                , EvHeld call call
                , EvRecalled 1 object call
                ]
          )
      last (lines written) `shouldBe` "  recalled 𝑛·0·2 ⇒ ⟦ g ↦ ∅, φ ↦ Φ ⟧( g ↦ ⊥ )"
    it "writes the answer the memo keeps for a formation as a memoized line" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvFiring 1 "L_ёрш" Dataization ExRoot
                , EvMemoized 2 (ExDispatch ExRoot (AtLabel "налим")) (ExFormation [BiLambda (FnSymbol 8)])
                ]
          )
      last (lines written) `shouldBe` "    memoized 𝑛·1·1 ⇛ 𝜎8:λ  # Φ.налим"
    it "closes a firing that answered with an evaluated line naming the formation fired" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvFiring 1 "L_ёрш" Dataization ExRoot
                , EvEvaluated 2 (ExDispatch ExRoot (AtLabel "налим")) (ExFormation [BiLambda (FnSymbol 8)])
                ]
          )
      last (lines written) `shouldBe` "    evaluated 𝑛·1·1 ≔ 𝜎8:λ  # Φ.налим"
    it
      "writes an answer the memo renamed as a renamed line naming the formation it came from and every symbol it renamed"
      $ do
        (_, written) <-
          recorded
            ( \record ->
                mapM_
                  record
                  [ EvRun Dataization "Φ"
                  , EvFiring 1 "L_ёрш" Dataization ExRoot
                  , EvRenamed
                      2
                      (Just (ExDispatch ExRoot (AtLabel "налим")))
                      (ExFormation [BiLambda (FnSymbol 9)])
                      (Just (ExDispatch ExRoot (AtLabel "карп")))
                      [(3, 7), (4, 9)]
                  ]
            )
        last (lines written)
          `shouldBe` "    renamed 𝑛·1·1 ⇛ 𝜎9:λ  # Φ.налим, from Φ.карп, 𝜎3 as 𝜎7, 𝜎4 as 𝜎9"
    it "writes an answer renamed for a call nobody knows as a renamed line naming no formation" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvFiring 1 "L_ёрш" Dataization ExRoot
                , EvRenamed 2 Nothing (ExFormation [BiLambda (FnSymbol 9)]) Nothing [(4, 9)]
                ]
          )
      last (lines written) `shouldBe` "    renamed 𝜎9:λ  # 𝜎4 as 𝜎9"
    it "recalls an answer the memo kept as its remembered line spelled it" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvFiring 1 "L_ёрш" Dataization ExRoot
                , EvMemoized
                    2
                    (ExFormation [BiTau (AtLabel "лещ") (ExFormation [])])
                    (ExFormation [BiLambda (FnSymbol 8)])
                , EvMorphed 2 (ExFormation [BiTau (AtLabel "лещ") (ExFormation [])])
                , EvRecalled
                    2
                    (ExFormation [BiTau (AtLabel "лещ") (ExFormation [])])
                    (ExFormation [BiLambda (FnSymbol 8)])
                ]
          )
      last (lines written) `shouldBe` "    recalled 𝑛·1·1 ⇒ 𝜎8:λ"
    it "writes what the memo mapped a term to beside the term" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvFiring 1 "L_сом" Dataization ExRoot
                , EvRecalled 2 (ExDispatch ExRoot (AtLabel "окунь")) (ExDispatch ExRoot (AtLabel "щука"))
                ]
          )
      last (lines written) `shouldBe` "    recalled Φ.окунь ⇒ Φ.щука"
    it "writes a cut that answered a copy as the call of the object it repeats" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvLooped
                    1
                    Dataization
                    (ExFormation [])
                    ExRoot
                    ( Just
                        ( 14
                        , ExApplication
                            (ExDispatch ExRoot (AtLabel "клён"))
                            (ArTau (AtLabel "ось") (ExFormation [BiLambda (FnSymbol 3)]))
                        )
                    )
                ]
          )
      last (lines written) `shouldBe` "  looped 𝜎14 ≔ Φ.клён( ось ↦ 𝜎3:λ )  # repeats ⟦⟧"
    it
      "writes a copy handed back as it is under a name of its own and the call of the object it repeats"
      $ do
        (_, written) <-
          recorded
            ( \record ->
                mapM_
                  record
                  [ EvRun Dataization "Φ"
                  , EvPassed
                      1
                      Dataization
                      (ExFormation [])
                      ExRoot
                      (ExFormation [BiTau (AtLabel "ъ") ExRoot])
                      ( Just
                          ( ExApplication
                              (ExDispatch ExRoot (AtLabel "клён"))
                              (ArTau (AtLabel "ось") (ExFormation [BiLambda (FnSymbol 3)]))
                          )
                      )
                  ]
            )
        last (lines written) `shouldBe` "  passed 𝑛·0·1 ≔ Φ.клён( ось ↦ 𝜎3:λ )  # repeats ⟦⟧"
    it "writes a copy handed back as it is that no fact names by the copy itself" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvPassed 1 Dataization (ExFormation []) ExRoot (ExFormation [BiTau (AtLabel "ъ") ExRoot]) Nothing
                ]
          )
      last (lines written) `shouldBe` "  passed 𝑛·0·1 ≔ Φ:ъ  # repeats ⟦⟧"
    it "names a copy handed back as it is by its name from then on" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvPassed 1 Dataization (ExFormation []) ExRoot (ExFormation [BiTau (AtLabel "ъ") ExRoot]) Nothing
                , EvBoxed 1 (ExDispatch (ExFormation [BiTau (AtLabel "ъ") ExRoot]) AtPhi)
                ]
          )
      last (lines written) `shouldBe` "  boxed 𝑛·0·2 ≔ 𝑛·0·1.φ"
    it "names the block over an answer by the line that built it" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvFiring 1 "L_ф" Dataization ExRoot
                , EvBuilt 2 (ExDispatch ExRoot (AtLabel "ю"))
                , EvStarted 2 Morphing (ExDispatch ExRoot (AtLabel "ю"))
                , EvApplied
                    3
                    Morphing
                    (ExApplication (ExDispatch ExRoot (AtLabel "ёж")) (ArTau (AtLabel "q") (ExFormation [])))
                    (ExFormation [BiTau (AtLabel "q") (ExFormation [])])
                    (ExDispatch ExRoot (AtLabel "ю"))
                ]
          )
      lines written `shouldContain` ["    𝕄(𝑛·1·1):"]
    it "writes a deferred copy as the call of the object it was made of" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvDeferred
                    1
                    9
                    Morphing
                    ( ExFormation
                        [ BiTau (AtLabel "щ") (ExFormation [BiLambda (FnSymbol 4)])
                        , BiTau AtPhi (ExDispatch (ExDispatch ExXi (AtLabel "щ")) (AtLabel "й"))
                        ]
                    )
                    ( Just
                        ( ExApplication
                            (ExDispatch ExRoot (AtLabel "ёж"))
                            (ArTau (AtLabel "щ") (ExFormation [BiLambda (FnSymbol 4)]))
                        )
                    )
                    ExRoot
                ]
          )
      last (lines written) `shouldBe` "  deferred 𝜎9 ≔ Φ.ёж( щ ↦ 𝜎4:λ )"
    it "writes a deferred copy as it stands when no object of the world made it" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvDeferred
                    1
                    9
                    Morphing
                    ( ExFormation
                        [ BiTau (AtLabel "щ") (ExFormation [BiLambda (FnSymbol 4)])
                        , BiTau AtPhi (ExDispatch (ExDispatch ExXi (AtLabel "щ")) (AtLabel "й"))
                        ]
                    )
                    Nothing
                    ExRoot
                ]
          )
      last (lines written) `shouldBe` "  deferred 𝜎9 ≔ ⟦ щ ↦ 𝜎4:λ, φ ↦ щ.й ⟧"
    it "writes the term a join came to as the answer of its firing naming neither side" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvTaken 2 (ExFormation [BiLambda (FnSymbol 3)])
                ]
          )
      last (lines written) `shouldBe` "    𝑛·1·1 ≔ 𝜎3:λ"
    it "writes the term a stay line dropped a ρ from beside the stay of the meta it read" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvReshaped 2 "𝑛3" "stay" (ExMeta "n1") (ExFormation [BiLambda (FnSymbol 3)])
                ]
          )
      last (lines written) `shouldBe` "    𝑛3·1 ≔ 𝜎3:λ  # stay(𝑛1 of L_ф)"
    it
      "writes the term a symbolize line turned a datum of into a symbol beside the symbolize of the meta it read"
      $ do
        (_, written) <-
          recorded
            ( \record ->
                mapM_
                  record
                  [ EvRun Morphing "Φ"
                  , EvFiring 1 "L_ф" Morphing ExRoot
                  , EvReshaped 2 "𝑛4" "symbolize" (ExMeta "n2") (ExFormation [BiLambda (FnSymbol 6)])
                  ]
            )
        last (lines written) `shouldBe` "    𝑛4·1 ≔ 𝜎6:λ  # symbolize(𝑛2 of L_ф)"
    it "names the entry a meta belongs to beside the firing an evaluate line made of it" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_вилка" Morphing ExRoot
                , EvFiring 2 "L_плюс" Evaluation (ExMeta "n3")
                ]
          )
      last (lines written) `shouldBe` "    𝔼(L_плюс):  # 𝔼(𝑛3 of L_вилка)"
    it "names the entry beside the answer it built" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_зов" Morphing ExRoot
                , EvBuilt 2 (ExDispatch ExRoot (AtLabel "ю"))
                ]
          )
      last (lines written) `shouldBe` "    𝑛·1·1 ≔ Φ.ю  # 𝑛 of L_зов"
    it "leaves a meta numbered by its firing as it is" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvReshaped 2 "𝑛3" "stay" (ExMeta "n1·1") (ExFormation [BiLambda (FnSymbol 3)])
                ]
          )
      last (lines written) `shouldBe` "    𝑛3·1 ≔ 𝜎3:λ  # stay(𝑛1·1)"
    it "writes the symbol a symbolize line minted beside the datum it stands for" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_ record [EvRun Morphing "Φ", EvFiring 1 "L_ф" Morphing ExRoot, EvSymbolized 2 6 (BtOne "4A")]
          )
      last (lines written) `shouldBe` "    symbolized 𝜎6 ≔ 4A-"
    it "writes the double eight bytes hold beside the symbol a symbolize line minted for them" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvSymbolized 2 6 (BtMany ["C0", "09", "1E", "B8", "51", "EB", "85", "1F"])
                ]
          )
      last (lines written) `shouldBe` "    symbolized 𝜎6 ≔ C0-09-1E-B8-51-EB-85-1F  # -3.14"
    it "names the data line of the firing holding the datum a symbolize line minted a symbol for" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvFiring 1 "L_ж" Dataization ExRoot
                , EvDelta 3 (BtOne "E7")
                , EvData 2 "𝛿3" (ExDispatch ExXi (AtLabel "щ")) (Right (BtOne "E7"))
                , EvSymbolized 2 9 (BtOne "E7")
                ]
          )
      last (lines written) `shouldBe` "    symbolized 𝜎9 ≔ E7-  # 𝛿3·1"
    it
      "names the data line before the double eight bytes hold beside the symbol a symbolize line minted"
      $ do
        (_, written) <-
          recorded
            ( \record ->
                mapM_
                  record
                  [ EvRun Dataization "Φ"
                  , EvFiring 1 "L_ж" Dataization ExRoot
                  , EvDelta 3 (BtMany ["C0", "09", "1E", "B8", "51", "EB", "85", "1F"])
                  , EvData
                      2
                      "𝛿2"
                      (ExDispatch ExXi (AtLabel "ё"))
                      (Right (BtMany ["C0", "09", "1E", "B8", "51", "EB", "85", "1F"]))
                  , EvSymbolized 2 4 (BtMany ["C0", "09", "1E", "B8", "51", "EB", "85", "1F"])
                  ]
            )
        last (lines written) `shouldBe` "    symbolized 𝜎4 ≔ C0-09-1E-B8-51-EB-85-1F  # 𝛿2·1, -3.14"
    it "dont name a data line of another firing beside the symbol a symbolize line minted" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvFiring 1 "L_ж" Dataization ExRoot
                , EvDelta 3 (BtOne "5C")
                , EvData 2 "𝛿1" (ExDispatch ExXi (AtLabel "щ")) (Right (BtOne "5C"))
                , EvFiring 1 "L_з" Dataization ExRoot
                , EvSymbolized 2 7 (BtOne "5C")
                ]
          )
      last (lines written) `shouldBe` "    symbolized 𝜎7 ≔ 5C-"
    it "writes the meta a cast bound beside the meta it read and the meta whose shape it took" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvCast
                    2
                    "𝑛9"
                    (ExMeta "n2")
                    (ExMeta "n4")
                    ( ExFormation
                        [ BiTau AtPhi (ExFormation [BiLambda (FnSymbol 7)])
                        , BiTau (AtLabel "щ") (ExDispatch ExRoot (AtLabel "ёж"))
                        ]
                    )
                ]
          )
      last (lines written) `shouldBe` "    cast 𝑛9·1 ≔ ⟦ φ ↦ 𝜎7:λ, щ ↦ Φ.ёж ⟧  # 𝑛2·1 up to 𝑛4·1"
    it "writes no line for a meta a line bound to the term it read as it was" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvBound 2 (ExMeta "n3") (ExDispatch ExRoot (AtLabel "щука"))
                ]
          )
      lines written `shouldBe` ["𝕄(Φ):", "  𝔼(L_ф):"]
    it "names the term a meta that wrote no line holds where a cast read that meta" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvBound 2 (ExMeta "n2") (ExDispatch ExRoot (AtLabel "ёрш"))
                , EvCast
                    2
                    "𝑛9"
                    (ExMeta "n2")
                    (ExMeta "n4")
                    ( ExFormation
                        [ BiTau AtPhi (ExFormation [BiLambda (FnSymbol 7)])
                        , BiTau (AtLabel "щ") (ExDispatch ExRoot (AtLabel "ёж"))
                        ]
                    )
                ]
          )
      last (lines written) `shouldBe` "    cast 𝑛9·1 ≔ ⟦ φ ↦ 𝜎7:λ, щ ↦ Φ.ёж ⟧  # Φ.ёрш up to 𝑛4·1"
    it "names a meta a line of another firing left as it was by its own name" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvBound 2 (ExMeta "n2") (ExDispatch ExRoot (AtLabel "ёрш"))
                , EvFiring 1 "L_ц" Morphing ExRoot
                , EvCast
                    2
                    "𝑛9"
                    (ExMeta "n2")
                    (ExMeta "n4")
                    ( ExFormation
                        [ BiTau AtPhi (ExFormation [BiLambda (FnSymbol 7)])
                        , BiTau (AtLabel "щ") (ExDispatch ExRoot (AtLabel "ёж"))
                        ]
                    )
                ]
          )
      last (lines written) `shouldBe` "    cast 𝑛9·2 ≔ ⟦ φ ↦ 𝜎7:λ, щ ↦ Φ.ёж ⟧  # 𝑛2·2 up to 𝑛4·2"
    it "names the term a meta that wrote no line holds in the comment of a line that read that meta" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvBound 2 (ExMeta "n1") (ExDispatch ExRoot (AtLabel "щ"))
                , EvReshaped 2 "𝑛3" "stay" (ExMeta "n1") (ExFormation [BiLambda (FnSymbol 3)])
                ]
          )
      last (lines written) `shouldBe` "    𝑛3·1 ≔ 𝜎3:λ  # stay(Φ.щ)"
    it "names the term a meta that wrote no line holds at the site of a firing it was read for" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvBound 2 (ExMeta "n4") (ExDispatch ExRoot (AtLabel "щ"))
                , EvFiring 2 "L_ю" Evaluation (ExMeta "n4")
                ]
          )
      last (lines written) `shouldBe` "    𝔼(L_ю):  # 𝔼(Φ.щ)"
    it
      "names the term a meta that wrote no line holds where a join could not join the side that meta bound"
      $ do
        (_, written) <-
          recorded
            ( \record ->
                mapM_
                  record
                  [ EvRun Morphing "Φ"
                  , EvFiring 1 "L_ф" Morphing ExRoot
                  , EvBound 2 (ExMeta "n1") (ExDispatch ExRoot (AtLabel "ёж"))
                  , EvDiverged
                      2
                      (ExMeta "n1", ExDispatch ExRoot (AtLabel "ёж"))
                      (ExMeta "n2", ExDispatch ExRoot (AtLabel "щука"))
                      []
                      (Unformed Lefthand)
                  ]
            )
        last (lines written)
          `shouldBe` "    diverged Φ.ёж vs 𝑛2·1  # cannot join: the left side is Φ.ёж and the right side is Φ.щука; cannot fabricate: the left side is no formation"
    it
      "writes the symbol a join minted beside the meta its condition was bound to and the two it stands for"
      $ do
        (_, written) <-
          recorded
            ( \record ->
                mapM_
                  record
                  [ EvRun Morphing "Φ"
                  , EvFiring 1 "L_ф" Morphing ExRoot
                  , EvJoined 2 (Left "𝛿3") (Left 1) 12 (5, 9) Nothing Nothing
                  ]
            )
        last (lines written) `shouldBe` "    joined 𝜎12 ≔ 𝛿3·1 ? 𝜎5 : 𝜎9"
    it "writes the symbol a join minted beside the path its condition was read off" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvJoined 2 (Right (ExDispatch ExXi (AtLabel "щит"))) (Left 1) 12 (5, 9) Nothing Nothing
                ]
          )
      last (lines written) `shouldBe` "    joined 𝜎12 ≔ ξ.щит ? 𝜎5 : 𝜎9"
    it "writes the symbol standing for ⊥ in a join with a comment saying it is ⊥" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvJoined 2 (Left "𝛿1") (Left 1) 4 (2, 3) (Just 3) Nothing
                ]
          )
      last (lines written) `shouldBe` "    joined 𝜎4 ≔ 𝛿1·1 ? 𝜎2 : 𝜎3  # where 𝜎3 is ⊥"
    it "writes the object a side raises with beside the symbol standing for ⊥ in a join" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvApplied
                    2
                    Morphing
                    (ExApplication (ExDispatch ExRoot (AtLabel "бросок")) (ArTau (AtLabel "весть") (ExFormation [])))
                    (ExFormation [BiTau (AtLabel "весть") (ExFormation []), BiLambda (Function "L_бросок")])
                    ExRoot
                , EvJoined
                    2
                    (Left "𝛿1")
                    (Left 1)
                    4
                    (2, 3)
                    (Just 3)
                    (Just (ExFormation [BiTau (AtLabel "весть") (ExFormation []), BiLambda (Function "L_бросок")]))
                ]
          )
      last (lines written) `shouldBe` "    joined 𝜎4 ≔ 𝛿1·1 ? 𝜎2 : 𝜎3  # where 𝜎3 is ⊥ raised by 𝑛·1·2"
    it "writes a side a join kept since the other one is ⊥ beside the condition guarding it" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvGuarded
                    2
                    (Left "𝛿1")
                    (ExMeta "n1", ExDispatch ExRoot (AtLabel "ёж"))
                    (ExMeta "n2", ExTermination)
                    Righthand
                    Nothing
                ]
          )
      last (lines written) `shouldBe` "    guarded 𝛿1·1 ? 𝑛1·1 : 𝑛2·1  # where 𝑛2·1 is ⊥"
    it "writes a side a join took for the bare symbol facing it" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvAssumed
                    2
                    (ExMeta "n1", ExFormation [BiLambda (FnSymbol 7)])
                    (ExMeta "n2", ExDispatch ExRoot (AtLabel "ёж"))
                ]
          )
      last (lines written) `shouldBe` "    assumed 𝜎7:λ ≡ 𝑛2·1"
    it "writes the symbol an argument fed to a bare symbol gave" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvStarted 1 Morphing ExRoot
                , EvFed
                    1
                    8
                    ( ExApplication
                        (ExFormation [BiLambda (FnSymbol 7)])
                        (ArTau (AtLabel "ёж") (ExDispatch ExRoot (AtLabel "уж")))
                    )
                ]
          )
      last (lines written) `shouldBe` "  fed 𝜎8:λ ≔ 𝜎7:λ( ёж ↦ Φ.уж )"
    it "writes a side a join kept since the left one is ⊥ with the object it raises with" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvApplied
                    2
                    Morphing
                    (ExApplication (ExDispatch ExRoot (AtLabel "бросок")) (ArTau (AtLabel "весть") (ExFormation [])))
                    (ExFormation [BiTau (AtLabel "весть") (ExFormation []), BiLambda (Function "L_бросок")])
                    ExRoot
                , EvGuarded
                    2
                    (Right (ExDispatch ExXi (AtLabel "щит")))
                    (ExMeta "n3", ExTermination)
                    (ExMeta "n4", ExDispatch ExRoot (AtLabel "ёж"))
                    Lefthand
                    (Just (ExFormation [BiTau (AtLabel "весть") (ExFormation []), BiLambda (Function "L_бросок")]))
                ]
          )
      last (lines written) `shouldBe` "    guarded ξ.щит ? 𝑛3·1 : 𝑛4·1  # where 𝑛3·1 is ⊥ raised by 𝑛·1·2"
    it "writes two sides a join could not join by the formations applications made" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvApplied
                    2
                    Morphing
                    (ExApplication (ExDispatch ExRoot (AtLabel "ёж")) (ArTau (AtLabel "q") (ExFormation [])))
                    (ExFormation [BiTau (AtLabel "q") (ExFormation [])])
                    ExRoot
                , EvApplied
                    2
                    Morphing
                    (ExApplication (ExDispatch ExRoot (AtLabel "жук")) (ArTau (AtLabel "w") (ExFormation [])))
                    (ExFormation [BiTau (AtLabel "w") (ExFormation [])])
                    ExRoot
                , EvDiverged
                    2
                    (ExDispatch ExXi (AtLabel "then"), ExFormation [BiTau (AtLabel "q") (ExFormation [])])
                    (ExDispatch ExXi (AtLabel "else"), ExFormation [BiTau (AtLabel "w") (ExFormation [])])
                    [AtLabel "q"]
                    Unnamed
                ]
          )
      last (lines written)
        `shouldBe` "    diverged 𝑛·1·2 vs 𝑛·1·4  # cannot join: at .q the left side has q ↦ ⟦⟧ and the right side has no q; cannot fabricate: the join names no otherwise"
    it "writes two sides a join could not join by the metas of the lines that bound them" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvTerm
                    2
                    "𝑛1"
                    Morphing
                    (ExDispatch ExXi (AtLabel "a"))
                    (ExFormation [BiTau AtPhi (ExFormation [BiDelta (BtOne "1F")])])
                , EvTerm
                    2
                    "𝑛2"
                    Morphing
                    (ExDispatch ExXi (AtLabel "b"))
                    (ExFormation [BiTau AtPhi (ExFormation [BiDelta (BtOne "2E")])])
                , EvDiverged
                    2
                    (ExMeta "n1", ExFormation [BiTau AtPhi (ExFormation [BiDelta (BtOne "1F")])])
                    (ExMeta "n2", ExFormation [BiTau AtPhi (ExFormation [BiDelta (BtOne "2E")])])
                    [AtPhi, AtDelta]
                    Unnamed
                ]
          )
      last (lines written)
        `shouldBe` "    diverged 𝑛1·1 vs 𝑛2·1  # cannot join: at .φ.Δ the left side has Δ ⤍ 1F- and the right side has Δ ⤍ 2E-; cannot fabricate: the join names no otherwise"
    it "writes a side of a join no line named as the term it is" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvDiverged
                    2
                    (ExDispatch ExXi (AtLabel "a"), ExDispatch ExRoot (AtLabel "ёж"))
                    (ExDispatch ExXi (AtLabel "b"), ExDispatch ExRoot (AtLabel "щука"))
                    []
                    (Unformed Lefthand)
                ]
          )
      last (lines written)
        `shouldBe` "    diverged Φ.ёж vs Φ.щука  # cannot join: the left side is Φ.ёж and the right side is Φ.щука; cannot fabricate: the left side is no formation"
    it "writes a side of a join a defer line bound to a symbol as that symbol" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvDiverged
                    2
                    (ExMeta "n7", ExFormation [BiLambda (FnSymbol 4)])
                    (ExDispatch ExXi (AtLabel "b"), ExDispatch ExRoot (AtLabel "щука"))
                    []
                    (Holding Lefthand AtLambda)
                ]
          )
      last (lines written)
        `shouldBe` "    diverged 𝜎4:λ vs Φ.щука  # cannot join: the left side is 𝜎4:λ and the right side is Φ.щука; cannot fabricate: the left side is an atom"
    it "writes where the two sides of a join differ beside why no formation was fabricated of them" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvDiverged
                    2
                    ( ExMeta "n2"
                    , ExFormation [BiTau AtPhi (ExFormation [BiTau (AtLabel "ко") (ExDispatch ExRoot (AtLabel "уж"))])]
                    )
                    ( ExMeta "n9"
                    , ExFormation
                        [ BiTau AtPhi (ExFormation [BiTau (AtLabel "ко") (ExDispatch ExRoot (AtLabel "ёрш"))])
                        , BiDelta (BtOne "3C")
                        ]
                    )
                    [AtPhi, AtLabel "ко"]
                    (Holding Righthand AtDelta)
                ]
          )
      last (lines written)
        `shouldBe` "    diverged 𝑛2·1 vs 𝑛9·1  # cannot join: at .φ.ко the left side has ко ↦ Φ.уж and the right side has ко ↦ Φ.ёрш; cannot fabricate: the right side is a datum"
    it "writes that a side of a join binds nothing where the other one binds a λ" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvDiverged
                    2
                    (ExMeta "n5", ExFormation [BiLambda (FnSymbol 8)])
                    (ExMeta "n6", ExFormation [BiTau AtPhi (ExDispatch ExRoot (AtLabel "ёрш"))])
                    [AtLambda]
                    (Holding Lefthand AtLambda)
                ]
          )
      last (lines written)
        `shouldBe` "    diverged 𝜎8:λ vs 𝑛6·1  # cannot join: at .λ the left side has λ ⤍ 𝜎8 and the right side has no λ; cannot fabricate: the left side is an atom"
    it "writes that one side of a join both leaves an attribute void and binds it" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvDiverged
                    2
                    (ExMeta "n8", ExFormation [BiTau AtPhi (ExDispatch ExRoot (AtLabel "сом"))])
                    (ExMeta "n3", ExFormation [BiTau AtPhi (ExDispatch ExRoot (AtLabel "язь"))])
                    []
                    (Torn Lefthand [AtLabel "ус", AtLabel "ил"])
                ]
          )
      last (lines written)
        `shouldEndWith` "; cannot fabricate: ус.ил is both void and attached on the left"
    it "writes the void a side of a join leaves where the two sides differ" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvDiverged
                    2
                    (ExMeta "n3", ExFormation [BiVoid (AtLabel "щи")])
                    (ExMeta "n4", ExFormation [BiTau (AtLabel "щи") (ExDispatch ExRoot (AtLabel "ёж"))])
                    [AtLabel "щи"]
                    Unnamed
                ]
          )
      last (lines written)
        `shouldBe` "    diverged 𝑛3·1 vs 𝑛4·1  # cannot join: at .щи the left side has щи ↦ ∅ and the right side has щи ↦ Φ.ёж; cannot fabricate: the join names no otherwise"
    it "writes two sides a join could not join for an attribute the left one leaves void as unripe" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvUnripe
                    2
                    (ExMeta "n1", ExFormation [BiVoid (AtLabel "кот")])
                    (ExMeta "n2", ExFormation [BiTau (AtLabel "кот") (ExDispatch ExRoot (AtLabel "ёж"))])
                    Lefthand
                    [AtLabel "кот"]
                ]
          )
      last (lines written)
        `shouldBe` "    unripe 𝑛1·1 vs 𝑛2·1  # кот is void on the left and attached on the right"
    it "writes the path of an attribute deep in the left side that it leaves void" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvUnripe
                    2
                    (ExDispatch ExXi (AtLabel "z"), ExDispatch ExRoot (AtLabel "рысь"))
                    (ExDispatch ExXi (AtLabel "y"), ExDispatch ExRoot (AtLabel "ёрш"))
                    Lefthand
                    [AtLabel "нос", AtLabel "ус"]
                ]
          )
      last (lines written)
        `shouldBe` "    unripe Φ.рысь vs Φ.ёрш  # нос.ус is void on the left and attached on the right"
    it "writes two sides a join could not join for an attribute the right one leaves void as unripe" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvUnripe
                    2
                    (ExDispatch ExXi (AtLabel "a"), ExDispatch ExRoot (AtLabel "уж"))
                    (ExMeta "n5", ExFormation [BiVoid (AtLabel "лис")])
                    Righthand
                    [AtLabel "лис"]
                ]
          )
      last (lines written)
        `shouldBe` "    unripe Φ.уж vs 𝑛5·1  # лис is void on the right and attached on the left"
    it "writes the formation a join fabricated beside the metas of the lines that bound its sides" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvFabricated
                    2
                    (ExMeta "n1", ExFormation [BiTau AtPhi (ExDispatch ExRoot (AtLabel "ёж"))])
                    (ExMeta "n2", ExFormation [BiTau (AtLabel "к") (ExDispatch ExRoot (AtLabel "щука"))])
                    []
                    ( ExFormation
                        [ BiTau
                            AtPhi
                            ( ExFormation
                                [ BiLambda (Function "L_ж")
                                , BiTau (AtLabel "on") (ExFormation [BiDelta (BtOne "05")])
                                , BiTau
                                    (AtLabel "left")
                                    (ExDispatch (ExFormation [BiTau AtPhi (ExDispatch ExRoot (AtLabel "ёж"))]) AtPhi)
                                , BiTau
                                    (AtLabel "right")
                                    (ExDispatch (ExFormation [BiTau (AtLabel "к") (ExDispatch ExRoot (AtLabel "щука"))]) AtPhi)
                                ]
                            )
                        , BiTau
                            (AtLabel "к")
                            ( ExFormation
                                [ BiLambda (Function "L_ж")
                                , BiTau (AtLabel "on") (ExFormation [BiDelta (BtOne "05")])
                                , BiTau
                                    (AtLabel "left")
                                    (ExDispatch (ExFormation [BiTau AtPhi (ExDispatch ExRoot (AtLabel "ёж"))]) (AtLabel "к"))
                                , BiTau
                                    (AtLabel "right")
                                    (ExDispatch (ExFormation [BiTau (AtLabel "к") (ExDispatch ExRoot (AtLabel "щука"))]) (AtLabel "к"))
                                ]
                            )
                        ]
                    )
                ]
          )
      last (lines written) `shouldSatisfy` isPrefixOf "    fabricated 𝑛·1·1 ≔ 𝑛1·1 and 𝑛2·1  # "
    it "writes the formation a join fabricated in the comment of its line" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvFabricated
                    2
                    (ExMeta "n1", ExFormation [BiTau (AtLabel "к") (ExDispatch ExRoot (AtLabel "ёж"))])
                    (ExMeta "n2", ExFormation [BiTau (AtLabel "к") (ExDispatch ExRoot (AtLabel "щука"))])
                    []
                    ( ExFormation
                        [ BiTau
                            (AtLabel "к")
                            ( ExFormation
                                [ BiLambda (Function "L_ж")
                                , BiTau (AtLabel "on") (ExFormation [BiDelta (BtOne "05")])
                                , BiTau
                                    (AtLabel "left")
                                    (ExDispatch (ExFormation [BiTau (AtLabel "к") (ExDispatch ExRoot (AtLabel "ёж"))]) (AtLabel "к"))
                                , BiTau
                                    (AtLabel "right")
                                    (ExDispatch (ExFormation [BiTau (AtLabel "к") (ExDispatch ExRoot (AtLabel "щука"))]) (AtLabel "к"))
                                ]
                            )
                        ]
                    )
                ]
          )
      last (lines written)
        `shouldBe` "    fabricated 𝑛·1·1 ≔ 𝑛1·1 and 𝑛2·1  # ⟦ λ ⤍ L_ж, on ↦ 05-:Δ, left ↦ Φ.ёж:к.к, right ↦ Φ.щука:к.к ⟧:к"
    it "spells out in the comment of its line a formation a join fabricated once more" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                ( EvRun Morphing "Φ"
                    : EvFiring 1 "L_ф" Morphing ExRoot
                    : replicate
                      2
                      ( EvFabricated
                          2
                          (ExMeta "n1", ExFormation [BiTau (AtLabel "ю") (ExDispatch ExRoot (AtLabel "ёж"))])
                          (ExMeta "n2", ExFormation [BiTau (AtLabel "ю") (ExDispatch ExRoot (AtLabel "щука"))])
                          []
                          ( ExFormation
                              [ BiTau
                                  (AtLabel "ю")
                                  ( ExFormation
                                      [ BiLambda (Function "L_ж")
                                      , BiTau (AtLabel "on") (ExFormation [BiDelta (BtOne "3F")])
                                      , BiTau (AtLabel "left") (ExDispatch ExRoot (AtLabel "ёж"))
                                      , BiTau (AtLabel "right") (ExDispatch ExRoot (AtLabel "щука"))
                                      ]
                                  )
                              ]
                          )
                      )
                )
          )
      last (lines written)
        `shouldBe` "    fabricated 𝑛·1·2 ≔ 𝑛1·1 and 𝑛2·1  # ⟦ λ ⤍ L_ж, on ↦ 3F-:Δ, left ↦ Φ.ёж, right ↦ Φ.щука ⟧:ю"
    it "writes the formation a join fabricated by its name in a later line" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvFabricated
                    2
                    (ExMeta "n1", ExFormation [BiTau AtPhi (ExDispatch ExRoot (AtLabel "ёж"))])
                    (ExMeta "n2", ExFormation [BiTau (AtLabel "к") (ExDispatch ExRoot (AtLabel "щука"))])
                    []
                    ( ExFormation
                        [ BiTau
                            AtPhi
                            ( ExFormation
                                [ BiLambda (Function "L_ж")
                                , BiTau (AtLabel "on") (ExFormation [BiDelta (BtOne "05")])
                                , BiTau
                                    (AtLabel "left")
                                    (ExDispatch (ExFormation [BiTau AtPhi (ExDispatch ExRoot (AtLabel "ёж"))]) AtPhi)
                                , BiTau
                                    (AtLabel "right")
                                    (ExDispatch (ExFormation [BiTau (AtLabel "к") (ExDispatch ExRoot (AtLabel "щука"))]) AtPhi)
                                ]
                            )
                        , BiTau
                            (AtLabel "к")
                            ( ExFormation
                                [ BiLambda (Function "L_ж")
                                , BiTau (AtLabel "on") (ExFormation [BiDelta (BtOne "05")])
                                , BiTau
                                    (AtLabel "left")
                                    (ExDispatch (ExFormation [BiTau AtPhi (ExDispatch ExRoot (AtLabel "ёж"))]) (AtLabel "к"))
                                , BiTau
                                    (AtLabel "right")
                                    (ExDispatch (ExFormation [BiTau (AtLabel "к") (ExDispatch ExRoot (AtLabel "щука"))]) (AtLabel "к"))
                                ]
                            )
                        ]
                    )
                , EvTaken
                    2
                    ( ExFormation
                        [ BiTau
                            AtPhi
                            ( ExFormation
                                [ BiLambda (Function "L_ж")
                                , BiTau (AtLabel "on") (ExFormation [BiDelta (BtOne "05")])
                                , BiTau
                                    (AtLabel "left")
                                    (ExDispatch (ExFormation [BiTau AtPhi (ExDispatch ExRoot (AtLabel "ёж"))]) AtPhi)
                                , BiTau
                                    (AtLabel "right")
                                    (ExDispatch (ExFormation [BiTau (AtLabel "к") (ExDispatch ExRoot (AtLabel "щука"))]) AtPhi)
                                ]
                            )
                        , BiTau
                            (AtLabel "к")
                            ( ExFormation
                                [ BiLambda (Function "L_ж")
                                , BiTau (AtLabel "on") (ExFormation [BiDelta (BtOne "05")])
                                , BiTau
                                    (AtLabel "left")
                                    (ExDispatch (ExFormation [BiTau AtPhi (ExDispatch ExRoot (AtLabel "ёж"))]) (AtLabel "к"))
                                , BiTau
                                    (AtLabel "right")
                                    (ExDispatch (ExFormation [BiTau (AtLabel "к") (ExDispatch ExRoot (AtLabel "щука"))]) (AtLabel "к"))
                                ]
                            )
                        ]
                    )
                ]
          )
      last (lines written) `shouldBe` "    𝑛·1·2 ≔ 𝑛·1·1"
    it "opens a heading of its own for every run of the protocol" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [EvRun Morphing "Φ", EvDelta 1 (BtOne "0C"), EvRun Morphing "Φ", EvDelta 1 (BtOne "0D")]
          )
      lines written `shouldBe` ["𝕄(Φ):", "  𝛿·0·1 ≔ 0C-", "𝕄(Φ):", "  𝛿·0·2 ≔ 0D-"]
    it "opens the header with the version and the revision of phino and the date the run began" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvHeader
                    (Header "0.0.156" (Just "9be96d8") (dated 3) ["dataize"] (World (Just "мир.phi") 3 120 2 7) Nothing)
                    ExRoot
                    ExRoot
                , EvRun Dataization "Φ"
                ]
          )
      take 1 (lines written)
        `shouldBe` ["# Written by phino 0.0.156 (9be96d8) on 2026-10-27 09:41:12 +03:00"]
    it "leaves the revision out of the header when phino was built with none" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvHeader
                    (Header "0.0.157" Nothing (dated (-5)) ["dataize"] (World (Just "мир.phi") 3 120 2 7) Nothing)
                    ExRoot
                    ExRoot
                , EvRun Dataization "Φ"
                ]
          )
      take 1 (lines written) `shouldBe` ["# Written by phino 0.0.157 on 2026-10-27 09:41:12 -05:00"]
    it "writes the command of the run into the header, quoting an argument a shell would split" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvHeader
                    ( Header
                        "0.0.156"
                        (Just "9be96d8")
                        (dated 3)
                        ["morph", "--inside=⟦ ёж ↦ ∅ ⟧", "--sweet"]
                        (World (Just "мир.phi") 3 120 2 7)
                        Nothing
                    )
                    ExRoot
                    ExRoot
                , EvRun Morphing "Φ"
                ]
          )
      lines written `shouldContain` ["# Command: phino morph '--inside=⟦ ёж ↦ ∅ ⟧' --sweet"]
    it "writes the size of the world into the header" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvHeader
                    ( Header
                        "0.0.156"
                        (Just "9be96d8")
                        (dated 3)
                        ["dataize"]
                        (World (Just "лес/мир.phi") 8125 295805 51 6454)
                        Nothing
                    )
                    ExRoot
                    ExRoot
                , EvRun Dataization "Φ"
                ]
          )
      lines written
        `shouldContain` ["# World: лес/мир.phi, 8125 lines, 295805 bytes, 51 objects at the top, 6454 bindings"]
    it "names a world read from the standard input stdin in the header" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvHeader
                    (Header "0.0.156" (Just "9be96d8") (dated 3) ["dataize"] (World Nothing 4 77 0 9) Nothing)
                    ExRoot
                    ExRoot
                , EvRun Dataization "Φ"
                ]
          )
      lines written
        `shouldContain` ["# World: stdin, 4 lines, 77 bytes, 0 objects at the top, 9 bindings"]
    it "writes one of a kind in the world of the header in the singular" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvHeader
                    (Header "0.0.156" (Just "9be96d8") (dated 3) ["dataize"] (World (Just "ёж.phi") 1 1 1 1) Nothing)
                    ExRoot
                    ExRoot
                , EvRun Dataization "Φ"
                ]
          )
      lines written `shouldContain` ["# World: ёж.phi, 1 line, 1 byte, 1 object at the top, 1 binding"]
    it "writes the λ functions of the run and the count of their entries into the header" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvHeader
                    ( Header
                        "0.0.156"
                        (Just "9be96d8")
                        (dated 3)
                        ["dataize"]
                        (World (Just "мир.phi") 3 120 2 7)
                        (Just ("ёж.yaml", 10))
                    )
                    ExRoot
                    ExRoot
                , EvRun Dataization "Φ"
                ]
          )
      lines written `shouldContain` ["# Symbolic: ёж.yaml, 10 entries"]
    it "writes one entry of the λ functions in the header in the singular" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvHeader
                    ( Header
                        "0.0.156"
                        (Just "9be96d8")
                        (dated 3)
                        ["dataize"]
                        (World (Just "мир.phi") 3 120 2 7)
                        (Just ("ёж.yaml", 1))
                    )
                    ExRoot
                    ExRoot
                , EvRun Dataization "Φ"
                ]
          )
      lines written `shouldContain` ["# Symbolic: ёж.yaml, 1 entry"]
    it "writes no λ functions into the header of a run with none" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvHeader
                    (Header "0.0.156" (Just "9be96d8") (dated 3) ["dataize"] (World (Just "мир.phi") 3 120 2 7) Nothing)
                    ExRoot
                    ExRoot
                , EvRun Dataization "Φ"
                ]
          )
      filter (isPrefixOf "# Symbolic") (lines written) `shouldBe` []
    it "writes the locator of the run into the header" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvHeader
                    (Header "0.0.156" (Just "9be96d8") (dated 3) ["dataize"] (World (Just "мир.phi") 3 120 2 7) Nothing)
                    (ExDispatch (ExDispatch ExRoot (AtLabel "лес")) (AtLabel "ёж"))
                    (ExFormation [])
                , EvRun Dataization "Φ.лес.ёж"
                ]
          )
      lines written `shouldContain` ["# Locator: Φ.лес.ёж"]
    it "writes the expression the locator points at into the header" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvHeader
                    (Header "0.0.156" (Just "9be96d8") (dated 3) ["dataize"] (World (Just "мир.phi") 3 120 2 7) Nothing)
                    (ExDispatch ExRoot (AtLabel "ёж"))
                    (ExDispatch ExRoot (AtLabel "щука"))
                , EvRun Dataization "Φ.ёж"
                ]
          )
      lines written `shouldContain` ["# Expression: Φ.щука"]
    it "parts the header from the heading of the run with an empty line" $ do
      (_, written) <-
        recorded
          ( \record ->
              mapM_
                record
                [ EvHeader
                    (Header "0.0.156" (Just "9be96d8") (dated 3) ["dataize"] (World (Just "мир.phi") 3 120 2 7) Nothing)
                    (ExDispatch ExRoot (AtLabel "ёж"))
                    (ExFormation [])
                , EvRun Dataization "Φ.ёж"
                ]
          )
      lines written `shouldContain` ["# Expression: ⟦⟧", "", "𝔻(Φ.ёж):"]
  describe "saveEvalXml" $ do
    it "opens the root with the version and the revision of phino and the date the run began" $ do
      (_, written) <-
        recordedWhole
          ( \record ->
              mapM_
                record
                [ EvHeader
                    (Header "0.0.156" (Just "9be96d8") (dated 3) ["dataize"] (World (Just "мир.phi") 3 120 2 7) Nothing)
                    ExRoot
                    ExRoot
                , EvRun Dataization "Φ"
                ]
          )
      take 3 (lines written)
        `shouldBe` [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                   , "<protocol>"
                   , "  <written by=\"phino\" version=\"0.0.156\" revision=\"9be96d8\" on=\"2026-10-27T09:41:12+03:00\"/>"
                   ]
    it "leaves the revision out of the markup when phino was built with none" $ do
      (_, written) <-
        recordedWhole
          ( \record ->
              mapM_
                record
                [ EvHeader
                    (Header "0.0.157" Nothing (dated (-5)) ["dataize"] (World (Just "мир.phi") 3 120 2 7) Nothing)
                    ExRoot
                    ExRoot
                , EvRun Dataization "Φ"
                ]
          )
      lines written
        `shouldContain` ["  <written by=\"phino\" version=\"0.0.157\" on=\"2026-10-27T09:41:12-05:00\"/>"]
    it "writes the command of the run into the markup" $ do
      (_, written) <-
        recordedWhole
          ( \record ->
              mapM_
                record
                [ EvHeader
                    ( Header
                        "0.0.156"
                        (Just "9be96d8")
                        (dated 3)
                        ["morph", "--inside=⟦ ёж ↦ ∅ ⟧", "--x=<b>"]
                        (World (Just "мир.phi") 3 120 2 7)
                        Nothing
                    )
                    ExRoot
                    ExRoot
                , EvRun Morphing "Φ"
                ]
          )
      lines written
        `shouldContain` ["  <command>phino morph '--inside=⟦ ёж ↦ ∅ ⟧' '--x=&lt;b&gt;'</command>"]
    it "writes the size of the world into the markup" $ do
      (_, written) <-
        recordedWhole
          ( \record ->
              mapM_
                record
                [ EvHeader
                    ( Header
                        "0.0.156"
                        (Just "9be96d8")
                        (dated 3)
                        ["dataize"]
                        (World (Just "лес/мир.phi") 8125 295805 51 6454)
                        Nothing
                    )
                    ExRoot
                    ExRoot
                , EvRun Dataization "Φ"
                ]
          )
      lines written
        `shouldContain` ["  <world file=\"лес/мир.phi\" lines=\"8125\" bytes=\"295805\" objects=\"51\" bindings=\"6454\"/>"]
    it "writes a world read from the standard input into the markup with no file" $ do
      (_, written) <-
        recordedWhole
          ( \record ->
              mapM_
                record
                [ EvHeader
                    (Header "0.0.156" (Just "9be96d8") (dated 3) ["dataize"] (World Nothing 4 77 0 9) Nothing)
                    ExRoot
                    ExRoot
                , EvRun Dataization "Φ"
                ]
          )
      lines written `shouldContain` ["  <world lines=\"4\" bytes=\"77\" objects=\"0\" bindings=\"9\"/>"]
    it "writes the λ functions of the run into the markup" $ do
      (_, written) <-
        recordedWhole
          ( \record ->
              mapM_
                record
                [ EvHeader
                    ( Header
                        "0.0.156"
                        (Just "9be96d8")
                        (dated 3)
                        ["dataize"]
                        (World (Just "мир.phi") 3 120 2 7)
                        (Just ("ёж.yaml", 10))
                    )
                    ExRoot
                    ExRoot
                , EvRun Dataization "Φ"
                ]
          )
      lines written `shouldContain` ["  <symbolic file=\"ёж.yaml\" entries=\"10\"/>"]
    it "writes no λ functions into the markup of a run with none" $ do
      (_, written) <-
        recordedWhole
          ( \record ->
              mapM_
                record
                [ EvHeader
                    (Header "0.0.156" (Just "9be96d8") (dated 3) ["dataize"] (World (Just "мир.phi") 3 120 2 7) Nothing)
                    ExRoot
                    ExRoot
                , EvRun Dataization "Φ"
                ]
          )
      filter (isInfixOf "<symbolic") (lines written) `shouldBe` []
    it "writes the locator of the run into the markup" $ do
      (_, written) <-
        recordedWhole
          ( \record ->
              mapM_
                record
                [ EvHeader
                    (Header "0.0.156" (Just "9be96d8") (dated 3) ["dataize"] (World (Just "мир.phi") 3 120 2 7) Nothing)
                    (ExDispatch (ExDispatch ExRoot (AtLabel "лес")) (AtLabel "ёж"))
                    (ExFormation [])
                , EvRun Dataization "Φ.лес.ёж"
                ]
          )
      lines written `shouldContain` ["  <locator>Φ.лес.ёж</locator>"]
    it "writes no expression into the markup, since the markup writes no term" $ do
      (_, written) <-
        recordedWhole
          ( \record ->
              mapM_
                record
                [ EvHeader
                    (Header "0.0.156" (Just "9be96d8") (dated 3) ["dataize"] (World (Just "мир.phi") 3 120 2 7) Nothing)
                    (ExDispatch ExRoot (AtLabel "ёж"))
                    (ExFormation [BiTau (AtLabel "q") (ExDispatch ExRoot (AtLabel "щука"))])
                , EvRun Dataization "Φ.ёж"
                ]
          )
      filter (isInfixOf "щука") (lines written) `shouldBe` []
    it "opens the root once for the header and the run after it" $ do
      (_, written) <-
        recordedWhole
          ( \record ->
              mapM_
                record
                [ EvHeader
                    (Header "0.0.156" (Just "9be96d8") (dated 3) ["dataize"] (World (Just "мир.phi") 3 120 2 7) Nothing)
                    ExRoot
                    ExRoot
                , EvRun Dataization "Φ"
                ]
          )
      filter (== "<protocol>") (lines written) `shouldBe` ["<protocol>"]
    it "writes an application as an element naming its head and holding its argument" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ.w"
                , EvApplied
                    1
                    Morphing
                    ( ExApplication
                        (ExDispatch ExRoot (AtLabel "ёж"))
                        (ArTau (AtLabel "q") (ExDispatch ExRoot (AtLabel "ю")))
                    )
                    (ExFormation [BiTau (AtLabel "q") (ExDispatch ExRoot (AtLabel "ю"))])
                    (ExDispatch ExRoot (AtLabel "w"))
                ]
          )
      lines written
        `shouldContain` [ "  <applied meta=\"𝑛·0·1\" by=\"morph\" at=\"Φ.w\" of=\"Φ.ёж\"><ref attr=\"q\">Φ.ю</ref></applied>"
                        ]
    it "spells an argument an earlier application made by its name" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvApplied
                    1
                    Morphing
                    ( ExApplication
                        (ExDispatch ExRoot (AtLabel "ёж"))
                        (ArTau (AtLabel "q") (ExDispatch ExRoot (AtLabel "ю")))
                    )
                    (ExFormation [BiTau (AtLabel "q") (ExDispatch ExRoot (AtLabel "ю"))])
                    ExRoot
                , EvApplied
                    1
                    Morphing
                    ( ExApplication
                        (ExDispatch ExRoot (AtLabel "жук"))
                        ( ArTau
                            (AtLabel "w")
                            ( ExApplication
                                (ExDispatch ExRoot (AtLabel "ёж"))
                                (ArTau (AtLabel "q") (ExDispatch ExRoot (AtLabel "ю")))
                            )
                        )
                    )
                    ( ExFormation
                        [ BiTau
                            (AtLabel "w")
                            ( ExApplication
                                (ExDispatch ExRoot (AtLabel "ёж"))
                                (ArTau (AtLabel "q") (ExDispatch ExRoot (AtLabel "ю")))
                            )
                        ]
                    )
                    ExRoot
                ]
          )
      lines written
        `shouldContain` [ "  <applied meta=\"𝑛·0·3\" by=\"morph\" at=\"Φ\" of=\"Φ.жук\"><meta attr=\"w\">𝑛·0·1</meta></applied>"
                        ]
    it "spells an argument that is a bare symbol as that symbol" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvApplied
                    1
                    Morphing
                    ( ExApplication
                        (ExDispatch ExRoot (AtLabel "цапля"))
                        (ArTau AtPhi (ExFormation [BiLambda (FnSymbol 7)]))
                    )
                    (ExFormation [BiTau AtPhi (ExFormation [BiLambda (FnSymbol 7)])])
                    ExRoot
                ]
          )
      lines written
        `shouldContain` [ "  <applied meta=\"𝑛·0·1\" by=\"morph\" at=\"Φ\" of=\"Φ.цапля\"><symbol attr=\"φ\">𝜎7</symbol></applied>"
                        ]
    it "spells a datum an application holds with no tag" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvApplied
                    1
                    Morphing
                    ( ExApplication
                        (ExDispatch ExRoot (AtLabel "байты"))
                        (ArTau AtPhi (ExFormation [BiDelta (BtOne "0C")]))
                    )
                    (ExFormation [BiTau AtPhi (ExFormation [BiDelta (BtOne "0C")])])
                    ExRoot
                ]
          )
      lines written
        `shouldContain` [ "  <applied meta=\"𝑛·0·1\" by=\"morph\" at=\"Φ\" of=\"Φ.байты\"><datum attr=\"φ\">0C-</datum></applied>"
                        ]
    it "spells bytes an application holds as a datum" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvApplied
                    1
                    Morphing
                    ( ExApplication
                        (ExDispatch ExRoot (AtLabel "щука"))
                        (ArTau (AtLabel "ё") (ExBytes (BtMany ["7E", "A1"])))
                    )
                    (ExFormation [BiTau (AtLabel "ё") (ExBytes (BtMany ["7E", "A1"]))])
                    ExRoot
                ]
          )
      lines written
        `shouldContain` [ "  <applied meta=\"𝑛·0·1\" by=\"morph\" at=\"Φ\" of=\"Φ.щука\"><datum attr=\"ё\">7E-A1</datum></applied>"
                        ]
    it "writes an argument that is a termination as an empty element of its own" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvApplied
                    1
                    Morphing
                    (ExApplication (ExDispatch ExRoot (AtLabel "ёрш")) (ArTau (AtLabel "ц") ExTermination))
                    (ExFormation [BiTau (AtLabel "ц") ExTermination])
                    ExRoot
                ]
          )
      lines written
        `shouldContain` ["  <applied meta=\"𝑛·0·1\" by=\"morph\" at=\"Φ\" of=\"Φ.ёрш\"><bottom attr=\"ц\"/></applied>"]
    it "spells an argument dispatched from a named application as a reference, not a meta" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvApplied
                    1
                    Morphing
                    ( ExApplication
                        (ExDispatch ExRoot (AtLabel "жаба"))
                        ( ArTau
                            (AtLabel "у")
                            ( ExDispatch
                                ( ExApplication
                                    (ExDispatch ExRoot (AtLabel "ил"))
                                    (ArTau (AtLabel "в") (ExFormation [BiLambda (FnSymbol 6)]))
                                )
                                (AtLabel "дно")
                            )
                        )
                    )
                    (ExFormation [])
                    ExRoot
                ]
          )
      lines written
        `shouldContain` [ "  <applied meta=\"𝑛·0·1\" by=\"morph\" at=\"Φ\" of=\"Φ.жаба\"><ref attr=\"у\">𝑒·0·1.дно</ref></applied>"
                        ]
    it "names an argument that is an application by an element of its own with an expression meta" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvApplied
                    1
                    Morphing
                    ( ExApplication
                        (ExDispatch ExRoot (AtLabel "цапля"))
                        ( ArTau
                            AtPhi
                            ( ExApplication
                                (ExDispatch ExRoot (AtLabel "байты"))
                                (ArTau AtPhi (ExFormation [BiDelta (BtOne "0C")]))
                            )
                        )
                    )
                    (ExFormation [BiTau AtPhi (ExFormation [BiDelta (BtOne "0C")])])
                    ExRoot
                ]
          )
      lines written
        `shouldContain` ["  <applied meta=\"𝑒·0·1\" of=\"Φ.байты\"><datum attr=\"φ\">0C-</datum></applied>"]
    it "gives an application the 𝑛 the text gives it, whatever applications its argument holds" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvApplied
                    1
                    Morphing
                    ( ExApplication
                        (ExDispatch ExRoot (AtLabel "цапля"))
                        ( ArTau
                            AtPhi
                            ( ExApplication
                                (ExDispatch ExRoot (AtLabel "байты"))
                                (ArTau AtPhi (ExFormation [BiDelta (BtOne "0C")]))
                            )
                        )
                    )
                    (ExFormation [BiTau AtPhi (ExFormation [BiDelta (BtOne "0C")])])
                    ExRoot
                ]
          )
      lines written
        `shouldContain` [ "  <applied meta=\"𝑛·0·1\" by=\"morph\" at=\"Φ\" of=\"Φ.цапля\"><meta attr=\"φ\">𝑒·0·1</meta></applied>"
                        ]
    it "gives an answer the 𝑛 the text gives it, whatever formation it holds" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvAnswer
                    1
                    ( ExFormation
                        [ BiLambda (Function "L_вилка")
                        , BiVoid (AtLabel "лево")
                        , BiTau AtPhi (ExFormation [BiLambda (FnSymbol 5)])
                        ]
                    )
                ]
          )
      lines written `shouldContain` ["  <answered meta=\"𝑛·0·1\">𝑒·0·1</answered>"]
    it "writes an application of two arguments nothing reduced as one element" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvAnswer
                    1
                    ( ExApplication
                        ( ExApplication
                            (ExDispatch ExRoot (AtLabel "ёж"))
                            (ArTau (AtLabel "а") (ExFormation [BiLambda (FnSymbol 1)]))
                        )
                        (ArTau (AtLabel "б") (ExFormation [BiLambda (FnSymbol 2)]))
                    )
                ]
          )
      lines written
        `shouldContain` [ "  <applied meta=\"𝑒·0·1\" of=\"Φ.ёж\"><symbol attr=\"а\">𝜎1</symbol><symbol attr=\"б\">𝜎2</symbol></applied>"
                        ]
    it "writes an answer as the name of the term it holds" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvAnswer
                    1
                    ( ExApplication
                        ( ExApplication
                            (ExDispatch ExRoot (AtLabel "ёж"))
                            (ArTau (AtLabel "а") (ExFormation [BiLambda (FnSymbol 1)]))
                        )
                        (ArTau (AtLabel "б") (ExFormation [BiLambda (FnSymbol 2)]))
                    )
                ]
          )
      lines written `shouldContain` ["  <answered meta=\"𝑛·0·1\">𝑒·0·1</answered>"]
    it "writes a term a firing built as the name of the term" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvBuilt
                    1
                    ( ExApplication
                        (ExDispatch ExRoot (AtLabel "ёж"))
                        (ArTau (AtLabel "а") (ExFormation [BiLambda (FnSymbol 1)]))
                    )
                ]
          )
      lines written `shouldContain` ["  <built meta=\"𝑛·0·1\">𝑒·0·1</built>"]
    it "spells an object an application made by its name in a later element" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ы" Morphing ExRoot
                , EvBuilt 2 (ExDispatch ExRoot (AtLabel "ю"))
                , EvApplied
                    2
                    Morphing
                    ( ExApplication
                        (ExDispatch ExRoot (AtLabel "ёж"))
                        (ArTau (AtLabel "q") (ExDispatch ExRoot (AtLabel "ю")))
                    )
                    (ExFormation [BiTau (AtLabel "q") (ExDispatch ExRoot (AtLabel "ю"))])
                    ExRoot
                , EvAnswer 2 (ExFormation [BiTau (AtLabel "q") (ExDispatch ExRoot (AtLabel "ю"))])
                ]
          )
      lines written `shouldContain` ["    <answered meta=\"𝑛·1·4\">𝑛·1·3</answered>"]
    it "writes a formation no object of the world made as an element holding its bindings" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvAnswer
                    1
                    ( ExFormation
                        [ BiLambda (Function "L_вилка")
                        , BiVoid (AtLabel "лево")
                        , BiTau AtPhi (ExFormation [BiLambda (FnSymbol 5)])
                        ]
                    )
                ]
          )
      lines written
        `shouldContain` [ "  <formed meta=\"𝑒·0·1\" λ=\"L_вилка\"><void attr=\"лево\"/><symbol attr=\"φ\">𝜎5</symbol></formed>"
                        ]
    it "writes the formation an application made as an element of its own right after the application" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvWorld
                    (ExFormation [BiTau (AtLabel "ёж") (ExFormation [BiVoid (AtLabel "q"), BiTau (AtLabel "w") ExRoot])])
                , EvApplied
                    1
                    Morphing
                    ( ExApplication
                        (ExDispatch ExRoot (AtLabel "ёж"))
                        (ArTau (AtLabel "q") (ExFormation [BiLambda (FnSymbol 3)]))
                    )
                    (ExFormation [BiTau (AtLabel "q") (ExFormation [BiLambda (FnSymbol 3)]), BiTau (AtLabel "w") ExRoot])
                    ExRoot
                ]
          )
      lines written
        `shouldContain` [ "  <applied meta=\"𝑛·0·1\" by=\"morph\" at=\"Φ\" of=\"Φ.ёж\"><symbol attr=\"q\">𝜎3</symbol></applied>"
                        , "  <formed meta=\"𝑛·0·2\" of=\"Φ.ёж\"><symbol attr=\"q\">𝜎3</symbol></formed>"
                        ]
    it
      "writes the formation an application made that copies no object of the world as an element holding its bindings"
      $ do
        (_, written) <-
          recordedXml
            ( \record ->
                mapM_
                  record
                  [ EvRun Morphing "Φ"
                  , EvApplied
                      1
                      Morphing
                      ( ExApplication
                          (ExDispatch ExRoot (AtLabel "выпь"))
                          (ArTau (AtLabel "лапа") (ExFormation [BiLambda (FnSymbol 6)]))
                      )
                      (ExFormation [BiTau (AtLabel "лапа") (ExFormation [BiLambda (FnSymbol 6)])])
                      ExRoot
                  ]
            )
        lines written
          `shouldContain` ["  <formed meta=\"𝑛·0·2\"><symbol attr=\"лапа\">𝜎6</symbol></formed>"]
    it "names the term a morphing came to by the meta of the formation an application made" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvStarted 1 Morphing (ExDispatch ExRoot (AtLabel "тина"))
                , EvApplied
                    2
                    Morphing
                    ( ExApplication
                        (ExDispatch ExRoot (AtLabel "линь"))
                        (ArTau (AtLabel "жабры") (ExFormation [BiLambda (FnSymbol 2)]))
                    )
                    (ExFormation [BiTau (AtLabel "жабры") (ExFormation [BiLambda (FnSymbol 2)])])
                    (ExDispatch ExRoot (AtLabel "тина"))
                , EvMorphed 2 (ExFormation [BiTau (AtLabel "жабры") (ExFormation [BiLambda (FnSymbol 2)])])
                ]
          )
      lines written `shouldContain` ["    <morphed meta=\"𝑛·0·3\">𝑛·0·2</morphed>"]
    it "names a formation that copies an object of the world by the object and the attributes it binds" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvWorld
                    (ExFormation [BiTau (AtLabel "ёж") (ExFormation [BiVoid (AtLabel "q"), BiTau (AtLabel "w") ExRoot])])
                , EvAnswer
                    1
                    (ExFormation [BiTau (AtLabel "q") (ExFormation [BiLambda (FnSymbol 3)]), BiTau (AtLabel "w") ExRoot])
                ]
          )
      lines written
        `shouldContain` ["  <formed meta=\"𝑒·0·1\" of=\"Φ.ёж\"><symbol attr=\"q\">𝜎3</symbol></formed>"]
    it
      "names a formation that copies an object of the world in another order by the object and the attributes it binds"
      $ do
        (_, written) <-
          recordedXml
            ( \record ->
                mapM_
                  record
                  [ EvRun Morphing "Φ"
                  , EvWorld
                      ( ExFormation
                          [BiTau (AtLabel "уж") (ExFormation [BiVoid (AtLabel "kp"), BiTau (AtLabel "zv") ExRoot])]
                      )
                  , EvAnswer
                      1
                      ( ExFormation
                          [BiTau (AtLabel "zv") ExRoot, BiTau (AtLabel "kp") (ExFormation [BiLambda (FnSymbol 9)])]
                      )
                  ]
            )
        lines written
          `shouldContain` ["  <formed meta=\"𝑒·0·1\" of=\"Φ.уж\"><symbol attr=\"kp\">𝜎9</symbol></formed>"]
    it "spells out a formation that binds an attribute of an object of the world to another term" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvWorld
                    ( ExFormation
                        [ BiTau
                            (AtLabel "ёж")
                            ( ExFormation
                                [BiVoid (AtLabel "q"), BiTau AtPhi (ExDispatch ExXi (AtLabel "q")), BiTau (AtLabel "w") ExRoot]
                            )
                        ]
                    )
                , EvAnswer
                    1
                    ( ExFormation
                        [ BiTau (AtLabel "q") (ExFormation [BiLambda (FnSymbol 3)])
                        , BiTau AtPhi (ExFormation [BiLambda (FnSymbol 5)])
                        , BiTau (AtLabel "w") ExRoot
                        ]
                    )
                ]
          )
      lines written
        `shouldContain` [ "  <formed meta=\"𝑒·0·1\"><symbol attr=\"q\">𝜎3</symbol><symbol attr=\"φ\">𝜎5</symbol><ref attr=\"w\">Φ</ref></formed>"
                        ]
    it "does not attribute an unrelated formation with identical voids to the world object" $ do
      let twin =
            ExFormation
              [BiVoid (AtLabel "x"), BiVoid (AtLabel "y"), BiTau AtPhi (ExDispatch ExXi (AtLabel "x"))]
      let other =
            ExFormation
              [BiVoid (AtLabel "x"), BiVoid (AtLabel "y"), BiTau AtPhi (ExDispatch ExXi (AtLabel "y"))]
      let events = [EvRun Morphing "Φ", EvWorld (ExFormation [BiTau (AtLabel "twin") twin]), EvAnswer 1 other]
      (_, written) <- recordedXmlWith SALTY (\record -> mapM_ record events)
      lines written
        `shouldContain` ["  <formed meta=\"𝑒·0·1\"><void attr=\"x\"/><void attr=\"y\"/><ref attr=\"φ\">ξ.y</ref></formed>"]
      (_, sweet) <- recordedXml (\record -> mapM_ record events)
      lines sweet
        `shouldContain` ["  <formed meta=\"𝑒·0·1\"><void attr=\"x\"/><void attr=\"y\"/><ref attr=\"φ\">y</ref></formed>"]
    it "still names a genuine copy whose bound phi is unchanged" $ do
      let phi = ExDispatch ExXi (AtLabel "q")
      let origin = ExFormation [BiVoid (AtLabel "q"), BiTau AtPhi phi]
      let copy = ExFormation [BiTau (AtLabel "q") (ExFormation [BiLambda (FnSymbol 3)]), BiTau AtPhi phi]
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [EvRun Morphing "Φ", EvWorld (ExFormation [BiTau (AtLabel "source") origin]), EvAnswer 1 copy]
          )
      lines written
        `shouldContain` ["  <formed meta=\"𝑒·0·1\" of=\"Φ.source\"><symbol attr=\"q\">𝜎3</symbol></formed>"]
    it "names a method of a copy by itself and not by a sibling that filled its void with another term" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvAnswer
                    1
                    ( ExFormation
                        [ BiTau
                            AtRho
                            ( ExFormation
                                [ BiTau
                                    (AtLabel "чиж")
                                    ( ExFormation
                                        [ BiTau (AtLabel "z") (ExFormation [BiLambda (FnSymbol 9)])
                                        , BiTau AtPhi (ExDispatch ExXi (AtLabel "z"))
                                        ]
                                    )
                                , BiTau
                                    (AtLabel "щегол")
                                    (ExFormation [BiVoid (AtLabel "z"), BiTau AtPhi (ExDispatch ExXi (AtLabel "z"))])
                                ]
                            )
                        , BiTau (AtLabel "z") (ExFormation [BiLambda (FnSymbol 4)])
                        , BiTau AtPhi (ExDispatch ExXi (AtLabel "z"))
                        ]
                    )
                ]
          )
      lines written
        `shouldContain` ["  <formed meta=\"𝑒·0·4\" of=\"𝑒·0·3.щегол\"><symbol attr=\"z\">𝜎4</symbol></formed>"]
    it "writes a formation that keeps no binding of an object of the world as a formation of its own" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvWorld (ExFormation [BiTau (AtLabel "ёж") (ExFormation [BiVoid AtPhi])])
                , EvAnswer 1 (ExFormation [BiTau AtPhi (ExFormation [BiLambda (FnSymbol 8)])])
                ]
          )
      lines written `shouldContain` ["  <formed meta=\"𝑒·0·1\"><symbol attr=\"φ\">𝜎8</symbol></formed>"]
    it "spells a formation that is an object of the world by its path" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvWorld
                    (ExFormation [BiTau (AtLabel "ёж") (ExFormation [BiVoid (AtLabel "q"), BiTau (AtLabel "w") ExRoot])])
                , EvAnswer 1 (ExFormation [BiVoid (AtLabel "q"), BiTau (AtLabel "w") ExRoot])
                ]
          )
      lines written `shouldContain` ["  <answered meta=\"𝑛·0·1\">Φ.ёж</answered>"]
    it "names a formation that copies an object nested in the world by its path" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvWorld
                    ( ExFormation
                        [ BiTau
                            (AtLabel "лес")
                            (ExFormation [BiTau (AtLabel "ёж") (ExFormation [BiVoid (AtLabel "q"), BiLambda (Function "L_ёж")])])
                        ]
                    )
                , EvAnswer
                    1
                    (ExFormation [BiTau (AtLabel "q") (ExFormation [BiLambda (FnSymbol 7)]), BiLambda (Function "L_ёж")])
                ]
          )
      lines written
        `shouldContain` ["  <formed meta=\"𝑒·0·1\" of=\"Φ.лес.ёж\"><symbol attr=\"q\">𝜎7</symbol></formed>"]
    it "names a method of a copy by the copy it is dispatched from" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvWorld
                    ( ExFormation
                        [ BiTau
                            (AtLabel "ёж")
                            ( ExFormation
                                [BiVoid (AtLabel "q"), BiTau (AtLabel "м") (ExFormation [BiVoid AtRho, BiVoid (AtLabel "z")])]
                            )
                        ]
                    )
                , EvAnswer
                    1
                    ( ExFormation
                        [ BiTau
                            AtRho
                            ( ExApplication
                                (ExDispatch ExRoot (AtLabel "ёж"))
                                (ArTau (AtLabel "q") (ExFormation [BiLambda (FnSymbol 3)]))
                            )
                        , BiTau (AtLabel "z") (ExFormation [BiLambda (FnSymbol 4)])
                        ]
                    )
                ]
          )
      lines written
        `shouldContain` ["  <formed meta=\"𝑒·0·2\" of=\"𝑒·0·1.м\"><symbol attr=\"z\">𝜎4</symbol></formed>"]
    it "writes nothing for the world it is told" $ do
      (_, written) <-
        recordedXml
          ( \record -> mapM_ record [EvRun Morphing "Φ", EvWorld (ExFormation [BiTau (AtLabel "ёж") (ExFormation [])])]
          )
      filter (isInfixOf "ёж") (lines written) `shouldBe` []
    it "writes the datum the delta rule found as an element with its name" $ do
      (_, written) <-
        recordedXml (\record -> mapM_ record [EvRun Dataization "Φ", EvDelta 1 (BtMany ["0C", "D4"])])
      lines written `shouldContain` ["  <dataized meta=\"𝛿·0·1\">0C-D4</dataized>"]
    it "writes the double a datum of eight bytes holds as the number of its dataized element" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [EvRun Dataization "Φ", EvDelta 1 (BtMany ["C0", "09", "1E", "B8", "51", "EB", "85", "1F"])]
          )
      lines written
        `shouldContain` ["  <dataized meta=\"𝛿·0·1\" number=\"-3.14\">C0-09-1E-B8-51-EB-85-1F</dataized>"]
    it "spells the datum of an operand by the name the delta rule just gave it in the markup" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvFiring 1 "L_ж" Dataization ExRoot
                , EvDelta 3 (BtOne "7F")
                , EvData 2 "𝛿1" (ExDispatch ExXi (AtLabel "щ")) (Right (BtOne "7F"))
                ]
          )
      lines written `shouldContain` ["    <bound meta=\"𝛿1·1\">𝛿·1·1</bound>"]
    it "writes the term a stay line dropped a ρ from as a bound element in the markup" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ж" Morphing ExRoot
                , EvReshaped 2 "𝑛3" "stay" (ExMeta "n1") (ExFormation [BiLambda (FnSymbol 3)])
                ]
          )
      lines written `shouldContain` ["    <bound meta=\"𝑛3·1\">𝜎3</bound>"]
    it "writes no element for a meta a line bound to the term it read as it was" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ж" Morphing ExRoot
                , EvBound 2 (ExMeta "n3") (ExDispatch ExRoot (AtLabel "щ"))
                ]
          )
      filter (isInfixOf "𝑛3") (lines written) `shouldBe` []
    it "names the term a meta that wrote no element holds where a cast read that meta in the markup" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvBound 2 (ExMeta "n2") (ExDispatch ExRoot (AtLabel "ёрш"))
                , EvCast
                    2
                    "𝑛9"
                    (ExMeta "n2")
                    (ExMeta "n4")
                    ( ExFormation
                        [ BiTau AtPhi (ExFormation [BiTau AtPhi (ExFormation [BiLambda (FnSymbol 7)])])
                        , BiTau (AtLabel "щ") ExRoot
                        ]
                    )
                ]
          )
      lines written `shouldContain` ["    <cast meta=\"𝑛9·1\" of=\"Φ.ёрш\" up-to=\"𝑛4·1\">𝑒·1·2</cast>"]
    it
      "names the term a meta that wrote no element holds where a join could not join the side that meta bound in the markup"
      $ do
        (_, written) <-
          recordedXml
            ( \record ->
                mapM_
                  record
                  [ EvRun Morphing "Φ"
                  , EvFiring 1 "L_ф" Morphing ExRoot
                  , EvBound 2 (ExMeta "n5") (ExDispatch ExRoot (AtLabel "ёж"))
                  , EvDiverged
                      2
                      (ExMeta "n5", ExDispatch ExRoot (AtLabel "ёж"))
                      (ExMeta "n6", ExDispatch ExRoot (AtLabel "ёрш"))
                      []
                      (Unformed Lefthand)
                  ]
            )
        lines written
          `shouldContain` [ "    <diverged left=\"Φ.ёж\" right=\"𝑛6·1\" reason=\"the left side is no formation\"><left>Φ.ёж</left><right>Φ.ёрш</right></diverged>"
                          ]
    it
      "names the term a meta that wrote no element holds at the site of a firing it was read for in the markup"
      $ do
        (_, written) <-
          recordedXml
            ( \record ->
                mapM_
                  record
                  [ EvRun Morphing "Φ"
                  , EvFiring 1 "L_ф" Morphing ExRoot
                  , EvBound 2 (ExMeta "n4") (ExDispatch ExRoot (AtLabel "щ"))
                  , EvFiring 2 "L_ю" Evaluation (ExMeta "n4")
                  ]
            )
        lines written `shouldContain` ["    <evaluate λ=\"L_ю\" by=\"evaluate\" at=\"Φ.щ\">"]
    it "writes the term a morphing came to as an element with its name" $ do
      (_, written) <-
        recordedXml
          (\record -> mapM_ record [EvRun Morphing "Φ", EvMorphed 1 (ExDispatch ExRoot (AtLabel "щука"))])
      lines written `shouldContain` ["  <morphed meta=\"𝑛·0·1\">Φ.щука</morphed>"]
    it "writes the term a meta was shared for as an element naming that meta" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_ record [EvRun Morphing "Φ", EvShared 1 (ExMeta "n·1") (ExDispatch ExRoot (AtLabel "налим"))]
          )
      lines written `shouldContain` ["  <shared meta=\"𝑛·1\">Φ.налим</shared>"]
    it "writes the term a normalization came to as an element with its name and what it came from" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvNormalized
                    1
                    (ExDispatch (ExDispatch ExRoot (AtLabel "бор")) (AtLabel "пень"))
                    (ExDispatch ExRoot (AtLabel "сыч"))
                ]
          )
      lines written `shouldContain` ["  <normalized meta=\"𝑛·0·1\" of=\"Φ.бор.пень\">Φ.сыч</normalized>"]
    it "writes no element for a normalization that came to a term an earlier element named" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvMorphed 1 (ExFormation [BiTau (AtLabel "мох") (ExFormation [])])
                , EvNormalized
                    1
                    (ExApplication (ExFormation [BiTau (AtLabel "мох") (ExFormation [])]) (ArTau AtRho ExRoot))
                    (ExFormation [BiTau (AtLabel "мох") (ExFormation [])])
                ]
          )
      length [line | line <- lines written, "<normalized" `isInfixOf` line] `shouldBe` 0
    it
      "keeps step numbers aligned by skipping only the bound symbol and retaining the first normalization of another"
      $ do
        let one = ExFormation [BiLambda (FnSymbol 1)]
            two = ExFormation [BiLambda (FnSymbol 2)]
        (_, written) <-
          recordedXml
            ( \record ->
                mapM_
                  record
                  [ EvRun Morphing "Φ"
                  , EvTerm 1 "𝑛1" Morphing ExXi one
                  , EvNormalized 1 ExRoot one
                  , EvNormalized 1 ExRoot two
                  , EvNormalized 1 ExRoot two
                  , EvMorphed 1 two
                  ]
            )
        filter (isInfixOf "<normalized ") (lines written)
          `shouldBe` ["  <normalized meta=\"𝑛·0·1\" of=\"Φ\">𝜎2</normalized>"]
        lines written `shouldContain` ["  <morphed meta=\"𝑛·0·2\">𝜎2</morphed>"]
    it "normalizes a call ending in a symbol again once an empty void gave it its bottom" $ do
      let call =
            ExApplication
              (ExApplication (ExDispatch ExRoot (AtLabel "щука")) (ArTau (AtLabel "v") ExTermination))
              (ArTau AtPhi (ExFormation [BiLambda (FnSymbol 7)]))
          named =
            ExApplication
              (ExApplication (ExDispatch ExRoot (AtLabel "щука")) (ArTau (AtLabel "v") (ExMeta "n·⊥4")))
              (ArTau AtPhi (ExFormation [BiLambda (FnSymbol 7)]))
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvEmptied 1 (ExMeta "n·⊥4") (ExDispatch (ExFormation [BiVoid (AtLabel "ёрш")]) (AtLabel "ёрш"))
                , EvMorphed 1 call
                , EvHeld call named
                , EvNormalized 1 ExRoot call
                ]
          )
      length [line | line <- lines written, "<normalized" `isInfixOf` line] `shouldBe` 1
    it "keeps step numbers aligned when another world path has only appeared as a reference" $ do
      let one = ExFormation [BiLambda (Function "L_one")]
          two = ExFormation [BiLambda (Function "L_two")]
          world = ExFormation [BiTau (AtLabel "one") one, BiTau (AtLabel "two") two]
          path = ExDispatch ExRoot (AtLabel "one")
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvWorld world
                , EvMorphed 1 (ExFormation [BiTau (AtLabel "x") one, BiTau (AtLabel "y") two])
                , EvRemembered 1 one path
                , EvNormalized 1 path one
                , EvNormalized 1 ExRoot two
                , EvRecalled 1 one path
                ]
          )
      lines written `shouldContain` ["  <remembered meta=\"𝑛·0·2\" as=\"Φ.one\"/>"]
      filter (isInfixOf "<normalized ") (lines written)
        `shouldBe` ["  <normalized meta=\"𝑛·0·3\" of=\"Φ\">Φ.two</normalized>"]
      lines written `shouldContain` ["  <recalled of=\"𝑛·0·2\" as=\"Φ.one\"/>"]
    it
      "numbers an expression once and recalls the step while keeping the root and a world path distinct"
      $ do
        let inner = ExFormation [BiLambda (Function "L_inner")]
            outer = ExFormation [BiLambda (Function "L_outer")]
            world = ExFormation [BiTau (AtLabel "outer") outer]
            path = ExDispatch ExRoot (AtLabel "outer")
        (_, written) <-
          recordedXml
            ( \record ->
                mapM_
                  record
                  [ EvRun Morphing "Φ"
                  , EvWorld world
                  , EvBuilt 1 inner
                  , EvRemembered 1 inner world
                  , EvMemoized 1 inner world
                  , EvRecalled 1 inner world
                  , EvRemembered 1 world path
                  , EvBuilt 1 outer
                  , EvRemembered 1 outer path
                  ]
            )
        filter (isInfixOf "<remembered ") (lines written)
          `shouldBe` [ "  <remembered meta=\"𝑛·0·2\" of=\"𝑒·0·1\" as=\"Φ\"/>"
                     , "  <remembered of=\"Φ\" as=\"Φ.outer\"/>"
                     , "  <remembered meta=\"𝑛·0·4\" as=\"Φ.outer\"/>"
                     ]
        lines written
          `shouldContain` ["  <memoized of=\"𝑛·0·2\" as=\"Φ\"/>", "  <recalled of=\"𝑛·0·2\" as=\"Φ\"/>"]
    it "reuses the first binding of a plain formation when remembering its expression" $ do
      let term = ExFormation [BiTau (AtLabel "x") ExRoot]
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_f" Morphing ExRoot
                , EvTerm 2 "𝑛1" Morphing ExXi term
                , EvTerm 2 "𝑛2" Morphing ExXi term
                , EvRemembered 2 term ExRoot
                , EvRecalled 2 term ExRoot
                , EvBuilt 2 term
                ]
          )
      lines written
        `shouldContain` [ "    <remembered of=\"𝑛1·1\" as=\"Φ\"/>"
                        , "    <recalled of=\"𝑛1·1\" as=\"Φ\"/>"
                        , "    <built meta=\"𝑛·1·1\">𝑒·1·1</built>"
                        ]
    it "writes a morphing that came to a termination as an element holding it" $ do
      (_, written) <-
        recordedXml (\record -> mapM_ record [EvRun Morphing "Φ", EvMorphed 1 ExTermination])
      lines written `shouldContain` ["  <morphed meta=\"𝑛·0·1\">⊥</morphed>"]
    it "closes a morph element with the term the morphing came to" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvStarted 1 Morphing (ExDispatch ExRoot (AtLabel "жук"))
                , EvMorphed 2 (ExDispatch ExRoot (AtLabel "ёрш"))
                , EvDelta 1 (BtOne "0D")
                ]
          )
      lines written `shouldContain` ["    <morphed meta=\"𝑛·0·1\">Φ.ёрш</morphed>", "  </morph>"]
    it "writes the symbol a dataization came down to as an element with its name" $ do
      (_, written) <- recordedXml (\record -> mapM_ record [EvRun Dataization "Φ", EvManufactured 1 12])
      lines written `shouldContain` ["  <manufactured meta=\"𝛿·0·1\">𝜎12</manufactured>"]
    it "counts the symbols a dataization came down to with the data the delta rule found" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvFiring 1 "L_ж" Dataization ExRoot
                , EvDelta 3 (BtOne "7F")
                , EvManufactured 3 32
                ]
          )
      lines written `shouldContain` ["      <manufactured meta=\"𝛿·1·2\">𝜎32</manufactured>"]
    it "spells the symbol of an operand by the name the dataization just gave it in the markup" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvFiring 1 "L_ж" Dataization ExRoot
                , EvManufactured 3 32
                , EvData 2 "𝛿1" (ExDispatch ExXi (AtLabel "щ")) (Left 32)
                ]
          )
      lines written `shouldContain` ["    <bound meta=\"𝛿1·1\">𝛿·1·1</bound>"]
    it
      "spells the symbol of an operand in full in the markup when the element before it named another symbol"
      $ do
        (_, written) <-
          recordedXml
            ( \record ->
                mapM_
                  record
                  [ EvRun Dataization "Φ"
                  , EvFiring 1 "L_ж" Dataization ExRoot
                  , EvManufactured 3 31
                  , EvData 2 "𝛿1" (ExDispatch ExXi (AtLabel "щ")) (Left 32)
                  ]
            )
        lines written `shouldContain` ["    <bound meta=\"𝛿1·1\">𝜎32</bound>"]
    it "writes a block as an element once an element stands in it" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvStarted 1 Morphing (ExDispatch ExRoot (AtLabel "w"))
                , EvApplied
                    2
                    Morphing
                    (ExApplication (ExDispatch ExRoot (AtLabel "ёж")) (ArTau (AtLabel "q") (ExFormation [])))
                    (ExFormation [BiTau (AtLabel "q") (ExFormation [])])
                    (ExDispatch ExRoot (AtLabel "w"))
                ]
          )
      lines written `shouldContain` ["  <morph at=\"Φ.w\">"]
    it "writes no element for a block nothing stands in" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvStarted 1 Morphing (ExDispatch ExRoot (AtLabel "w"))
                , EvDelta 1 (BtOne "0C")
                ]
          )
      filter (isInfixOf "morph") (lines written) `shouldBe` []
    it "names the site of a block that is an application by an element written before the block" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvStarted
                    1
                    Morphing
                    ( ExApplication
                        (ExDispatch ExRoot (AtLabel "ж"))
                        (ArTau (AtLabel "q") (ExFormation [BiLambda (FnSymbol 1)]))
                    )
                , EvDelta 2 (BtOne "0C")
                ]
          )
      lines written
        `shouldContain` [ "  <applied meta=\"𝑒·0·1\" of=\"Φ.ж\"><symbol attr=\"q\">𝜎1</symbol></applied>"
                        , "  <morph at=\"𝑒·0·1\">"
                        ]
    it "names nothing for the site of a block nothing stands in" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvStarted
                    1
                    Morphing
                    ( ExApplication
                        (ExDispatch ExRoot (AtLabel "ж"))
                        (ArTau (AtLabel "q") (ExFormation [BiLambda (FnSymbol 1)]))
                    )
                , EvDelta 1 (BtOne "0C")
                ]
          )
      filter (isInfixOf "applied") (lines written) `shouldBe` []
    it "names the site of a firing that is an application by an element written before the firing" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring
                    1
                    "L_ж"
                    Morphing
                    ( ExApplication
                        (ExDispatch ExRoot (AtLabel "ж"))
                        (ArTau (AtLabel "q") (ExFormation [BiLambda (FnSymbol 1)]))
                    )
                ]
          )
      lines written
        `shouldContain` [ "  <applied meta=\"𝑒·0·1\" of=\"Φ.ж\"><symbol attr=\"q\">𝜎1</symbol></applied>"
                        , "  <evaluate λ=\"L_ж\" by=\"morph\" at=\"𝑒·0·1\">"
                        ]
    it "writes one element for two blocks of one judgment at one site in a row" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvStarted 1 Morphing (ExDispatch ExRoot (AtLabel "w"))
                , EvApplied
                    2
                    Morphing
                    (ExApplication (ExDispatch ExRoot (AtLabel "ёж")) (ArTau (AtLabel "q") (ExFormation [])))
                    (ExFormation [BiTau (AtLabel "q") (ExFormation [])])
                    (ExDispatch ExRoot (AtLabel "w"))
                , EvStarted 1 Morphing (ExDispatch ExRoot (AtLabel "w"))
                , EvApplied
                    2
                    Morphing
                    (ExApplication (ExDispatch ExRoot (AtLabel "ёж")) (ArTau (AtLabel "q") (ExFormation [])))
                    (ExFormation [BiTau (AtLabel "q") (ExFormation [])])
                    (ExDispatch ExRoot (AtLabel "w"))
                ]
          )
      length (filter (isInfixOf "<morph") (lines written)) `shouldBe` 1
    it "closes a block element before the element that follows beside it" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvStarted 1 Morphing (ExDispatch ExRoot (AtLabel "w"))
                , EvApplied
                    2
                    Morphing
                    (ExApplication (ExDispatch ExRoot (AtLabel "ёж")) (ArTau (AtLabel "q") (ExFormation [])))
                    (ExFormation [BiTau (AtLabel "q") (ExFormation [])])
                    (ExDispatch ExRoot (AtLabel "w"))
                , EvDelta 1 (BtOne "0D")
                ]
          )
      lines written `shouldContain` ["  </morph>", "  <dataized meta=\"𝛿·0·1\">0D-</dataized>"]
    it "writes the box step of a dataization as an element naming the φ it took" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvStarted 1 Morphing (ExDispatch ExRoot (AtLabel "гнёт"))
                , EvApplied
                    2
                    Morphing
                    ( ExApplication
                        (ExDispatch ExRoot (AtLabel "щур"))
                        (ArTau (AtLabel "ял") (ExFormation [BiDelta (BtOne "3C")]))
                    )
                    ( ExFormation
                        [ BiTau (AtLabel "ял") (ExFormation [BiDelta (BtOne "3C")])
                        , BiTau AtPhi (ExDispatch ExXi (AtLabel "ял"))
                        ]
                    )
                    (ExDispatch ExRoot (AtLabel "гнёт"))
                , EvBoxed
                    1
                    ( ExDispatch
                        ( ExFormation
                            [ BiTau (AtLabel "ял") (ExFormation [BiDelta (BtOne "3C")])
                            , BiTau AtPhi (ExDispatch ExXi (AtLabel "ял"))
                            ]
                        )
                        AtPhi
                    )
                ]
          )
      lines written `shouldContain` ["  </morph>", "  <boxed meta=\"𝑛·0·3\">𝑛·0·2.φ</boxed>"]
    it
      "names the term a morphing came to by its meta in the element of the box after it, though an application named it before"
      $ do
        (_, written) <-
          recordedXml
            ( \record ->
                mapM_
                  record
                  [ EvRun Dataization "Φ.ж"
                  , EvStarted 1 Morphing (ExDispatch ExRoot (AtLabel "ж"))
                  , EvApplied
                      2
                      Morphing
                      ( ExApplication
                          (ExDispatch ExRoot (AtLabel "рысь"))
                          (ArTau (AtLabel "пух") (ExFormation [BiDelta (BtOne "4E")]))
                      )
                      ( ExFormation
                          [ BiTau (AtLabel "пух") (ExFormation [BiDelta (BtOne "4E")])
                          , BiTau AtPhi (ExDispatch ExXi (AtLabel "пух"))
                          ]
                      )
                      (ExDispatch ExRoot (AtLabel "ж"))
                  , EvMorphed
                      2
                      ( ExFormation
                          [ BiTau (AtLabel "пух") (ExFormation [BiDelta (BtOne "4E")])
                          , BiTau AtPhi (ExDispatch ExXi (AtLabel "пух"))
                          ]
                      )
                  , EvBoxed
                      1
                      ( ExDispatch
                          ( ExFormation
                              [ BiTau (AtLabel "пух") (ExFormation [BiDelta (BtOne "4E")])
                              , BiTau AtPhi (ExDispatch ExXi (AtLabel "пух"))
                              ]
                          )
                          AtPhi
                      )
                  ]
            )
        lines written `shouldContain` ["  <boxed meta=\"𝑛·0·4\">𝑛·0·3.φ</boxed>"]
    it "names the answer of a firing by its meta in the element of the box after it" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvFiring 1 "L_сова" Dataization ExRoot
                , EvAnswer
                    2
                    (ExFormation [BiTau (AtLabel "мох") (ExFormation []), BiTau AtPhi (ExDispatch ExXi (AtLabel "мох"))])
                , EvBoxed
                    1
                    ( ExDispatch
                        (ExFormation [BiTau (AtLabel "мох") (ExFormation []), BiTau AtPhi (ExDispatch ExXi (AtLabel "мох"))])
                        AtPhi
                    )
                ]
          )
      lines written `shouldContain` ["  <boxed meta=\"𝑛·0·1\">𝑛·1·1.φ</boxed>"]
    it "keeps the boxed dispatch apart from the formation at a world path" $ do
      let term = ExFormation [BiLambda (Function "L_inner")]
          world = ExFormation [BiTau AtPhi term]
          path = ExDispatch ExRoot AtPhi
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvWorld world
                , EvBoxed 1 path
                , EvNormalized 1 path term
                , EvMemoized 1 term ExRoot
                , EvRecalled 1 term ExRoot
                ]
          )
      lines written
        `shouldContain` [ "  <boxed meta=\"𝑛·0·1\">Φ.φ</boxed>"
                        , "  <normalized meta=\"𝑛·0·2\" of=\"𝑛·0·1\">Φ.φ</normalized>"
                        , "  <memoized meta=\"𝑛·0·3\" as=\"Φ\"/>"
                        , "  <recalled of=\"𝑛·0·3\" as=\"Φ\"/>"
                        ]
    it "keeps the boxed dispatch and its already numbered formation under separate names" $ do
      let term = ExFormation [BiLambda (Function "L_inner")]
          world = ExFormation [BiTau AtPhi term]
          path = ExDispatch ExRoot AtPhi
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvWorld world
                , EvRemembered 1 term path
                , EvBoxed 1 path
                , EvNormalized 1 path term
                , EvMemoized 1 term path
                ]
          )
      lines written
        `shouldContain` [ "  <remembered meta=\"𝑛·0·1\" as=\"Φ.φ\"/>"
                        , "  <boxed meta=\"𝑛·0·2\">Φ.φ</boxed>"
                        , "  <memoized of=\"𝑛·0·1\" as=\"𝑛·0·2\"/>"
                        ]
    it "writes a pass of an undress line as an element naming the φ it took" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvMorphed 2 (ExFormation [BiTau AtPhi (ExDispatch ExRoot (AtLabel "чибис"))])
                , EvUndressed 2 (ExDispatch (ExFormation [BiTau AtPhi (ExDispatch ExRoot (AtLabel "чибис"))]) AtPhi)
                ]
          )
      lines written `shouldContain` ["    <undressed meta=\"𝑛·1·2\">𝑛·1·1.φ</undressed>"]
    it "writes a morph element at the meta of an undress pass for the morphing that follows it" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvMorphed 2 (ExFormation [BiTau AtPhi (ExDispatch ExRoot (AtLabel "кайра"))])
                , EvUndressed 2 (ExDispatch (ExFormation [BiTau AtPhi (ExDispatch ExRoot (AtLabel "кайра"))]) AtPhi)
                , EvStarted
                    2
                    Morphing
                    (ExDispatch (ExFormation [BiTau AtPhi (ExDispatch ExRoot (AtLabel "кайра"))]) AtPhi)
                , EvMorphed 3 (ExDispatch ExRoot (AtLabel "кайра"))
                ]
          )
      lines written `shouldContain` ["    <morph at=\"𝑛·1·2\">"]
    it "writes a morph element again for a morphing that follows a box step" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvStarted 1 Morphing (ExDispatch ExRoot (AtLabel "гнёт"))
                , EvApplied
                    2
                    Morphing
                    ( ExApplication
                        (ExDispatch ExRoot (AtLabel "щур"))
                        (ArTau (AtLabel "ял") (ExFormation [BiDelta (BtOne "3C")]))
                    )
                    ( ExFormation
                        [ BiTau (AtLabel "ял") (ExFormation [BiDelta (BtOne "3C")])
                        , BiTau AtPhi (ExDispatch ExXi (AtLabel "ял"))
                        ]
                    )
                    (ExDispatch ExRoot (AtLabel "гнёт"))
                , EvBoxed
                    1
                    ( ExDispatch
                        ( ExFormation
                            [ BiTau (AtLabel "ял") (ExFormation [BiDelta (BtOne "3C")])
                            , BiTau AtPhi (ExDispatch ExXi (AtLabel "ял"))
                            ]
                        )
                        AtPhi
                    )
                , EvStarted 1 Morphing (ExDispatch ExRoot (AtLabel "гнёт"))
                , EvApplied
                    2
                    Morphing
                    (ExApplication (ExDispatch ExRoot (AtLabel "щур")) (ArTau (AtLabel "ял") (ExBytes (BtOne "3C"))))
                    (ExFormation [BiTau (AtLabel "ял") (ExBytes (BtOne "3C"))])
                    (ExDispatch ExRoot (AtLabel "гнёт"))
                ]
          )
      length (filter (isInfixOf "<morph at=") (lines written)) `shouldBe` 2
    it "names the world it is told by Φ in the element of a box step" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvWorld
                    ( ExFormation
                        [BiTau (AtLabel "вьюн") (ExFormation []), BiTau AtPhi (ExDispatch ExXi (AtLabel "вьюн"))]
                    )
                , EvBoxed
                    1
                    ( ExDispatch
                        ( ExFormation
                            [BiTau (AtLabel "вьюн") (ExFormation []), BiTau AtPhi (ExDispatch ExXi (AtLabel "вьюн"))]
                        )
                        AtPhi
                    )
                ]
          )
      lines written `shouldContain` ["  <boxed meta=\"𝑛·0·1\">Φ.φ</boxed>"]
    it "names a morph element that follows a box step by the meta the box step bound" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvWorld
                    ( ExFormation
                        [BiTau (AtLabel "кулик") (ExFormation []), BiTau AtPhi (ExDispatch ExXi (AtLabel "кулик"))]
                    )
                , EvBoxed
                    1
                    ( ExDispatch
                        ( ExFormation
                            [BiTau (AtLabel "кулик") (ExFormation []), BiTau AtPhi (ExDispatch ExXi (AtLabel "кулик"))]
                        )
                        AtPhi
                    )
                , EvStarted
                    1
                    Morphing
                    ( ExDispatch
                        ( ExFormation
                            [BiTau (AtLabel "кулик") (ExFormation []), BiTau AtPhi (ExDispatch ExXi (AtLabel "кулик"))]
                        )
                        AtPhi
                    )
                , EvApplied
                    2
                    Morphing
                    (ExApplication (ExDispatch ExRoot (AtLabel "чиж")) (ArTau (AtLabel "уж") (ExBytes (BtOne "5E"))))
                    (ExFormation [BiTau (AtLabel "уж") (ExBytes (BtOne "5E"))])
                    ( ExDispatch
                        ( ExFormation
                            [BiTau (AtLabel "кулик") (ExFormation []), BiTau AtPhi (ExDispatch ExXi (AtLabel "кулик"))]
                        )
                        AtPhi
                    )
                ]
          )
      lines written `shouldContain` ["  <boxed meta=\"𝑛·0·1\">Φ.φ</boxed>", "  <morph at=\"𝑛·0·1\">"]
    it "spells out again in an element the φ a box step takes once more" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvWorld
                    ( ExFormation
                        [BiTau (AtLabel "лунь") (ExFormation []), BiTau AtPhi (ExDispatch ExXi (AtLabel "лунь"))]
                    )
                , EvBoxed
                    1
                    ( ExDispatch
                        ( ExFormation
                            [BiTau (AtLabel "лунь") (ExFormation []), BiTau AtPhi (ExDispatch ExXi (AtLabel "лунь"))]
                        )
                        AtPhi
                    )
                , EvBoxed
                    1
                    ( ExDispatch
                        ( ExFormation
                            [BiTau (AtLabel "лунь") (ExFormation []), BiTau AtPhi (ExDispatch ExXi (AtLabel "лунь"))]
                        )
                        AtPhi
                    )
                ]
          )
      lines written `shouldContain` ["  <boxed meta=\"𝑛·0·2\">Φ.φ</boxed>"]
    it "names the element over an answer by the element that built it" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvFiring 1 "L_ф" Dataization ExRoot
                , EvBuilt 2 (ExDispatch ExRoot (AtLabel "ю"))
                , EvStarted 2 Morphing (ExDispatch ExRoot (AtLabel "ю"))
                , EvApplied
                    3
                    Morphing
                    (ExApplication (ExDispatch ExRoot (AtLabel "ёж")) (ArTau (AtLabel "q") (ExFormation [])))
                    (ExFormation [BiTau (AtLabel "q") (ExFormation [])])
                    (ExDispatch ExRoot (AtLabel "ю"))
                ]
          )
      lines written `shouldContain` ["    <morph at=\"𝑛·1·1\">"]
    it "writes a deferred copy as an element naming its object and the symbols of its arguments" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvDeferred
                    1
                    9
                    Morphing
                    ( ExFormation
                        [ BiTau (AtLabel "щ") (ExFormation [BiLambda (FnSymbol 4)])
                        , BiTau AtPhi (ExDispatch (ExDispatch ExXi (AtLabel "щ")) (AtLabel "й"))
                        ]
                    )
                    ( Just
                        ( ExApplication
                            (ExDispatch ExRoot (AtLabel "ёж"))
                            (ArTau (AtLabel "щ") (ExFormation [BiLambda (FnSymbol 4)]))
                        )
                    )
                    ExRoot
                ]
          )
      lines written
        `shouldContain` [ "  <deferred symbol=\"𝜎9\" by=\"morph\" at=\"Φ\" of=\"Φ.ёж\"><with><symbol attr=\"щ\">𝜎4</symbol></with></deferred>"
                        ]
    it "writes a deferred copy that names no call as an element naming the copy" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvDeferred
                    1
                    9
                    Morphing
                    (ExFormation [BiTau (AtLabel "щ") (ExFormation [BiLambda (FnSymbol 4)])])
                    Nothing
                    ExRoot
                ]
          )
      lines written `shouldContain` ["  <deferred symbol=\"𝜎9\" by=\"morph\" at=\"Φ\" of=\"𝑒·0·1\"/>"]
    it "names an argument of a copy nothing worked out by the element that applies it" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvDeferred
                    1
                    9
                    Morphing
                    (ExFormation [])
                    ( Just
                        ( ExApplication
                            (ExDispatch ExRoot (AtLabel "ёж"))
                            ( ArTau
                                (AtLabel "щ")
                                ( ExApplication
                                    (ExDispatch ExRoot (AtLabel "ю"))
                                    (ArTau (AtLabel "ж") (ExFormation [BiLambda (FnSymbol 2)]))
                                )
                            )
                        )
                    )
                    ExRoot
                ]
          )
      lines written
        `shouldContain` [ "  <applied meta=\"𝑒·0·1\" of=\"Φ.ю\"><symbol attr=\"ж\">𝜎2</symbol></applied>"
                        , "  <deferred symbol=\"𝜎9\" by=\"morph\" at=\"Φ\" of=\"Φ.ёж\"><with><meta attr=\"щ\">𝑒·0·1</meta></with></deferred>"
                        ]
    it "names one argument nothing worked out by one applied element in two elements" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvDeferred
                    1
                    9
                    Morphing
                    (ExFormation [])
                    ( Just
                        ( ExApplication
                            (ExDispatch ExRoot (AtLabel "ёж"))
                            ( ArTau
                                (AtLabel "щ")
                                ( ExApplication
                                    (ExDispatch ExRoot (AtLabel "ю"))
                                    (ArTau (AtLabel "ж") (ExFormation [BiLambda (FnSymbol 2)]))
                                )
                            )
                        )
                    )
                    ExRoot
                , EvDeferred
                    1
                    10
                    Morphing
                    (ExFormation [])
                    ( Just
                        ( ExApplication
                            (ExDispatch ExRoot (AtLabel "ёрш"))
                            ( ArTau
                                (AtLabel "ц")
                                ( ExApplication
                                    (ExDispatch ExRoot (AtLabel "ю"))
                                    (ArTau (AtLabel "ж") (ExFormation [BiLambda (FnSymbol 2)]))
                                )
                            )
                        )
                    )
                    ExRoot
                ]
          )
      length (filter (isInfixOf ">𝑒·0·1<") (lines written)) `shouldBe` 2
    it "writes a cut that answered no copy as an element naming the formation it entered" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [EvRun Morphing "Φ", EvLooped 1 Morphing (ExFormation [BiTau (AtLabel "ъ") ExRoot]) ExRoot Nothing]
          )
      lines written `shouldContain` ["  <looped by=\"morph\" at=\"Φ\" of=\"𝑒·0·1\"/>"]
    it
      "writes a cut that answered a copy no fact names as an empty element naming the copy as its object"
      $ do
        (_, written) <-
          recordedXml
            ( \record ->
                mapM_
                  record
                  [ EvRun Dataization "Φ"
                  , EvLooped
                      1
                      Dataization
                      (ExFormation [BiTau (AtLabel "ъ") ExRoot])
                      ExRoot
                      (Just (31, ExFormation [BiTau (AtLabel "ь") ExRoot]))
                  ]
            )
        lines written
          `shouldContain` ["  <looped symbol=\"𝜎31\" by=\"dataize\" at=\"Φ\" of=\"𝑒·0·1\" object=\"𝑒·0·2\"/>"]
    it "spells out the copy a cut answered that no fact names in an element before the cut" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvLooped
                    1
                    Dataization
                    (ExFormation [BiTau (AtLabel "ъ") ExRoot])
                    ExRoot
                    (Just (31, ExFormation [BiTau (AtLabel "ь") ExRoot]))
                ]
          )
      lines written `shouldContain` ["  <formed meta=\"𝑒·0·2\"><ref attr=\"ь\">Φ</ref></formed>"]
    it
      "writes a cut that answered a dispatch off a copy no fact names as an element naming that dispatch off the copy"
      $ do
        (_, written) <-
          recordedXml
            ( \record ->
                mapM_
                  record
                  [ EvRun Morphing "Φ"
                  , EvLooped
                      1
                      Morphing
                      (ExFormation [BiTau (AtLabel "ъ") ExRoot])
                      ExRoot
                      (Just (17, ExDispatch (ExFormation [BiTau (AtLabel "ь") ExRoot]) (AtLabel "хвост")))
                  ]
            )
        lines written
          `shouldContain` ["  <looped symbol=\"𝜎17\" by=\"morph\" at=\"Φ\" of=\"𝑒·0·1\" object=\"𝑒·0·2.хвост\"/>"]
    it "names the copy a path made in the element of the fact it remembers" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvRemembered
                    1
                    (ExFormation [BiTau AtPhi (ExDispatch ExXi (AtLabel "ёж"))])
                    (ExDispatch ExRoot (AtLabel "клён"))
                ]
          )
      lines written `shouldContain` ["  <remembered meta=\"𝑛·0·1\" as=\"Φ.клён\"/>"]
    it "writes a fact about a named copy as an element naming both sides" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvApplied
                    1
                    Morphing
                    (ExApplication (ExDispatch ExRoot (AtLabel "ива")) (ArTau (AtLabel "у") ExRoot))
                    (ExFormation [BiTau AtPhi (ExDispatch ExXi (AtLabel "у"))])
                    ExRoot
                , EvRemembered
                    1
                    (ExFormation [BiTau AtPhi (ExDispatch ExXi (AtLabel "у"))])
                    (ExDispatch ExRoot (AtLabel "ива"))
                ]
          )
      lines written `shouldContain` ["  <remembered of=\"𝑛·0·2\" as=\"Φ.ива\"/>"]
    it
      "recalls a fact as an element naming both sides the way its remembered element did, after a morphed element renamed the term"
      $ do
        (_, written) <-
          recordedXml
            ( \record ->
                mapM_
                  record
                  [ EvRun Morphing "Φ"
                  , EvRemembered
                      1
                      (ExFormation [BiTau (AtLabel "ель") (ExFormation []), BiTau AtPhi (ExDispatch ExXi (AtLabel "ель"))])
                      (ExDispatch ExRoot (AtLabel "пихта"))
                  , EvMorphed
                      1
                      (ExFormation [BiTau (AtLabel "ель") (ExFormation []), BiTau AtPhi (ExDispatch ExXi (AtLabel "ель"))])
                  , EvRecalled
                      1
                      (ExFormation [BiTau (AtLabel "ель") (ExFormation []), BiTau AtPhi (ExDispatch ExXi (AtLabel "ель"))])
                      (ExDispatch ExRoot (AtLabel "пихта"))
                  ]
            )
        lines written `shouldContain` ["  <recalled of=\"𝑛·0·1\" as=\"Φ.пихта\"/>"]
    it "leaves bare a bottom a recalled element names after an equal copy from another void faded it" $ do
      let object = ExFormation [BiTau (AtLabel "g") ExTermination, BiTau AtPhi ExRoot]
          call =
            ExApplication
              (ExFormation [BiVoid (AtLabel "g"), BiTau AtPhi ExRoot])
              (ArTau (AtLabel "g") ExTermination)
          named =
            ExApplication
              (ExFormation [BiVoid (AtLabel "g"), BiTau AtPhi ExRoot])
              (ArTau (AtLabel "g") (ExMeta "n·⊥4"))
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvEmptied 1 (ExMeta "n·⊥4") (ExDispatch (ExFormation [BiVoid (AtLabel "cant")]) (AtLabel "cant"))
                , EvHeld call named
                , EvRemembered 1 object call
                , EvHeld call call
                , EvRecalled 1 object call
                ]
          )
      lines written
        `shouldContain` ["  <applied meta=\"𝑒·0·4\" of=\"𝑒·0·2\"><bottom attr=\"g\"/></applied>"]
      lines written `shouldContain` ["  <recalled of=\"𝑛·0·2\" as=\"𝑒·0·4\"/>"]
    it "writes the answer the memo keeps for a formation as a memoized element" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvFiring 1 "L_ёрш" Dataization ExRoot
                , EvMemoized 2 (ExDispatch ExRoot (AtLabel "налим")) (ExFormation [BiLambda (FnSymbol 8)])
                ]
          )
      lines written `shouldContain` ["    <memoized meta=\"𝑛·1·1\" as=\"𝜎8\"/>"]
    it "closes a firing that answered with an evaluated element naming the formation fired" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvFiring 1 "L_ёрш" Dataization ExRoot
                , EvEvaluated 2 (ExDispatch ExRoot (AtLabel "налим")) (ExFormation [BiLambda (FnSymbol 8)])
                ]
          )
      lines written `shouldContain` ["    <evaluated meta=\"𝑛·1·1\" of=\"Φ.налим\">𝜎8</evaluated>"]
    it
      "writes an answer the memo renamed as a renamed element naming the formation it came from and every symbol it renamed"
      $ do
        (_, written) <-
          recordedXml
            ( \record ->
                mapM_
                  record
                  [ EvRun Dataization "Φ"
                  , EvFiring 1 "L_ёрш" Dataization ExRoot
                  , EvRenamed
                      2
                      (Just (ExDispatch ExRoot (AtLabel "налим")))
                      (ExFormation [BiLambda (FnSymbol 9)])
                      (Just (ExDispatch ExRoot (AtLabel "карп")))
                      [(3, 7), (4, 9)]
                  ]
            )
        lines written
          `shouldContain` [ "    <renamed meta=\"𝑛·1·1\" as=\"𝜎9\" from=\"Φ.карп\"><as symbol=\"𝜎3\" by=\"𝜎7\"/><as symbol=\"𝜎4\" by=\"𝜎9\"/></renamed>"
                          ]
    it "writes an answer renamed for a call nobody knows as a renamed element naming no formation" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvFiring 1 "L_ёрш" Dataization ExRoot
                , EvRenamed 2 Nothing (ExFormation [BiLambda (FnSymbol 9)]) Nothing [(4, 9)]
                ]
          )
      lines written `shouldContain` ["    <renamed as=\"𝜎9\"><as symbol=\"𝜎4\" by=\"𝜎9\"/></renamed>"]
    it "writes what the memo mapped a term to as an element naming both" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvFiring 1 "L_сом" Dataization ExRoot
                , EvRecalled 2 (ExDispatch ExRoot (AtLabel "окунь")) (ExDispatch ExRoot (AtLabel "щука"))
                ]
          )
      lines written `shouldContain` ["    <recalled of=\"Φ.окунь\" as=\"Φ.щука\"/>"]
    it
      "writes a cut that answered a copy as an element naming the formation it repeats, the object and its arguments"
      $ do
        (_, written) <-
          recordedXml
            ( \record ->
                mapM_
                  record
                  [ EvRun Dataization "Φ"
                  , EvLooped
                      1
                      Dataization
                      (ExFormation [BiTau (AtLabel "ъ") ExRoot])
                      ExRoot
                      ( Just
                          ( 14
                          , ExApplication
                              (ExDispatch ExRoot (AtLabel "клён"))
                              (ArTau (AtLabel "ось") (ExFormation [BiLambda (FnSymbol 3)]))
                          )
                      )
                  ]
            )
        lines written
          `shouldContain` [ "  <looped symbol=\"𝜎14\" by=\"dataize\" at=\"Φ\" of=\"𝑒·0·1\" object=\"Φ.клён\"><with><symbol attr=\"ось\">𝜎3</symbol></with></looped>"
                          ]
    it
      "writes a copy handed back as it is as an element naming the formation it repeats, the object and its arguments"
      $ do
        (_, written) <-
          recordedXml
            ( \record ->
                mapM_
                  record
                  [ EvRun Dataization "Φ"
                  , EvPassed
                      1
                      Dataization
                      (ExFormation [BiTau (AtLabel "ъ") ExRoot])
                      ExRoot
                      (ExFormation [BiTau (AtLabel "ь") ExRoot])
                      ( Just
                          ( ExApplication
                              (ExDispatch ExRoot (AtLabel "клён"))
                              (ArTau (AtLabel "ось") (ExFormation [BiLambda (FnSymbol 3)]))
                          )
                      )
                  ]
            )
        lines written
          `shouldContain` [ "  <passed meta=\"𝑛·0·1\" by=\"dataize\" at=\"Φ\" of=\"𝑒·0·1\" object=\"Φ.клён\"><with><symbol attr=\"ось\">𝜎3</symbol></with></passed>"
                          ]
    it "writes a copy handed back as it is that no fact names as an empty element naming the copy" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Dataization "Φ"
                , EvPassed
                    1
                    Dataization
                    (ExFormation [BiTau (AtLabel "ъ") ExRoot])
                    ExRoot
                    (ExFormation [BiTau (AtLabel "ь") ExRoot])
                    Nothing
                ]
          )
      lines written
        `shouldContain` ["  <passed meta=\"𝑛·0·1\" by=\"dataize\" at=\"Φ\" of=\"𝑒·0·1\" object=\"𝑒·0·2\"/>"]
    it
      "writes a cut whose call ends with attributes as an element naming the object, its arguments and those attributes"
      $ do
        (_, written) <-
          recordedXml
            ( \record ->
                mapM_
                  record
                  [ EvRun Dataization "Φ"
                  , EvLooped
                      1
                      Dataization
                      (ExFormation [BiTau (AtLabel "ъ") ExRoot])
                      ExRoot
                      ( Just
                          ( 19
                          , ExDispatch
                              ( ExDispatch
                                  ( ExApplication
                                      (ExDispatch ExRoot (AtLabel "вяз"))
                                      (ArTau (AtLabel "корень") (ExFormation [BiLambda (FnSymbol 5)]))
                                  )
                                  AtPhi
                              )
                              (AtLabel "ветка")
                          )
                      )
                  ]
            )
        lines written
          `shouldContain` [ "  <looped symbol=\"𝜎19\" by=\"dataize\" at=\"Φ\" of=\"𝑒·0·1\" object=\"Φ.вяз\" dispatch=\"φ.ветка\"><with><symbol attr=\"корень\">𝜎5</symbol></with></looped>"
                          ]
    it "writes a cut whose call takes no argument as an empty element naming the path as its object" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvLooped
                    1
                    Morphing
                    (ExFormation [BiTau (AtLabel "ъ") ExRoot])
                    ExRoot
                    (Just (29, ExDispatch (ExDispatch ExRoot (AtLabel "тис")) (AtLabel "шип")))
                ]
          )
      lines written
        `shouldContain` ["  <looped symbol=\"𝜎29\" by=\"morph\" at=\"Φ\" of=\"𝑒·0·1\" object=\"Φ.тис.шип\"/>"]
    it "names an argument of a deferred copy by the formation an application made" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvApplied
                    1
                    Morphing
                    (ExApplication (ExDispatch ExRoot (AtLabel "кулик")) (ArTau (AtLabel "ш") ExRoot))
                    (ExFormation [BiTau (AtLabel "ш") ExRoot])
                    ExRoot
                , EvDeferred
                    1
                    31
                    Morphing
                    ( ExFormation
                        [ BiTau (AtLabel "щ") (ExFormation [BiTau (AtLabel "ш") ExRoot])
                        , BiTau AtPhi (ExDispatch ExXi (AtLabel "щ"))
                        ]
                    )
                    ( Just
                        ( ExApplication
                            (ExDispatch ExRoot (AtLabel "ёж"))
                            (ArTau (AtLabel "щ") (ExFormation [BiTau (AtLabel "ш") ExRoot]))
                        )
                    )
                    ExRoot
                ]
          )
      lines written
        `shouldContain` [ "  <deferred symbol=\"𝜎31\" by=\"morph\" at=\"Φ\" of=\"Φ.ёж\"><with><meta attr=\"щ\">𝑛·0·2</meta></with></deferred>"
                        ]
    it "writes the term a join came to as the answer of its firing in the markup" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvTaken 2 (ExFormation [BiLambda (FnSymbol 3)])
                ]
          )
      lines written `shouldContain` ["    <answered meta=\"𝑛·1·1\">𝜎3</answered>"]
    it
      "writes the symbol a join minted as an element naming the meta its condition was bound to and the two it stands for"
      $ do
        (_, written) <-
          recordedXml
            ( \record ->
                mapM_
                  record
                  [ EvRun Morphing "Φ"
                  , EvFiring 1 "L_ф" Morphing ExRoot
                  , EvJoined 2 (Left "𝛿3") (Left 1) 12 (5, 9) Nothing Nothing
                  ]
            )
        lines written `shouldContain` ["    <joined symbol=\"𝜎12\" on=\"𝛿3·1\" left=\"𝜎5\" right=\"𝜎9\"/>"]
    it "writes the symbol a join minted as an element naming the path its condition was read off" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvJoined 2 (Right (ExDispatch ExXi (AtLabel "щит"))) (Left 1) 12 (5, 9) Nothing Nothing
                ]
          )
      lines written `shouldContain` ["    <joined symbol=\"𝜎12\" on=\"ξ.щит\" left=\"𝜎5\" right=\"𝜎9\"/>"]
    it "writes the symbol standing for ⊥ in the markup and names it under terminator" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvJoined 2 (Left "𝛿4") (Left 1) 17 (16, 6) (Just 16) Nothing
                ]
          )
      lines written
        `shouldContain` ["    <joined symbol=\"𝜎17\" on=\"𝛿4·1\" left=\"𝜎16\" right=\"𝜎6\" terminator=\"𝜎16\"/>"]
    it "names in the markup the object a side raises with beside the symbol standing for ⊥" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvApplied
                    2
                    Morphing
                    (ExApplication (ExDispatch ExRoot (AtLabel "бросок")) (ArTau (AtLabel "весть") (ExFormation [])))
                    (ExFormation [BiTau (AtLabel "весть") (ExFormation []), BiLambda (Function "L_бросок")])
                    ExRoot
                , EvJoined
                    2
                    (Left "𝛿4")
                    (Left 1)
                    17
                    (16, 6)
                    (Just 16)
                    (Just (ExFormation [BiTau (AtLabel "весть") (ExFormation []), BiLambda (Function "L_бросок")]))
                ]
          )
      lines written
        `shouldContain` [ "    <joined symbol=\"𝜎17\" on=\"𝛿4·1\" left=\"𝜎16\" right=\"𝜎6\" terminator=\"𝜎16\" raised=\"𝑛·1·2\"/>"
                        ]
    it "writes no terminator in the markup for a pair of a join that met ⊥ elsewhere" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvJoined 2 (Left "𝛿2") (Left 1) 23 (8, 14) (Just 21) Nothing
                ]
          )
      lines written `shouldContain` ["    <joined symbol=\"𝜎23\" on=\"𝛿2·1\" left=\"𝜎8\" right=\"𝜎14\"/>"]
    it "writes a side a join kept since the other one is ⊥ as an element naming the side that raises" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvGuarded
                    2
                    (Left "𝛿4")
                    (ExMeta "n1", ExDispatch ExRoot (AtLabel "ёж"))
                    (ExMeta "n2", ExTermination)
                    Righthand
                    Nothing
                ]
          )
      lines written
        `shouldContain` ["    <guarded on=\"𝛿4·1\" left=\"𝑛1·1\" right=\"𝑛2·1\" terminator=\"right\"/>"]
    it "writes a side a join took for the bare symbol facing it as an element naming both" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvAssumed
                    2
                    (ExMeta "n2", ExFormation [BiLambda (FnSymbol 7)])
                    (ExMeta "n1", ExDispatch ExRoot (AtLabel "ёж"))
                ]
          )
      lines written `shouldContain` ["    <assumed symbol=\"𝜎7\" as=\"𝑛1·1\"/>"]
    it "writes the symbol an argument fed to a bare symbol gave as an element naming the application" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvStarted 1 Morphing ExRoot
                , EvFed
                    1
                    8
                    ( ExApplication
                        (ExFormation [BiLambda (FnSymbol 7)])
                        (ArTau (AtLabel "ёж") (ExDispatch ExRoot (AtLabel "уж")))
                    )
                ]
          )
      lines written `shouldContain` ["  <fed symbol=\"𝜎8\" of=\"𝑒·0·1\"/>"]
    it "names in the markup the object the side a guard kept away raises with" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvApplied
                    2
                    Morphing
                    (ExApplication (ExDispatch ExRoot (AtLabel "бросок")) (ArTau (AtLabel "весть") (ExFormation [])))
                    (ExFormation [BiTau (AtLabel "весть") (ExFormation []), BiLambda (Function "L_бросок")])
                    ExRoot
                , EvGuarded
                    2
                    (Right (ExDispatch ExXi (AtLabel "щит")))
                    (ExMeta "n3", ExTermination)
                    (ExMeta "n4", ExDispatch ExRoot (AtLabel "ёж"))
                    Lefthand
                    (Just (ExFormation [BiTau (AtLabel "весть") (ExFormation []), BiLambda (Function "L_бросок")]))
                ]
          )
      lines written
        `shouldContain` ["    <guarded on=\"ξ.щит\" left=\"𝑛3·1\" right=\"𝑛4·1\" terminator=\"left\" raised=\"𝑛·1·2\"/>"]
    it "writes two sides a join could not join as an element naming both" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvApplied
                    2
                    Morphing
                    ( ExApplication
                        (ExDispatch ExRoot (AtLabel "ёж"))
                        (ArTau (AtLabel "q") (ExDispatch ExRoot (AtLabel "ю")))
                    )
                    (ExFormation [BiTau (AtLabel "q") (ExDispatch ExRoot (AtLabel "ю"))])
                    ExRoot
                , EvApplied
                    2
                    Morphing
                    ( ExApplication
                        (ExDispatch ExRoot (AtLabel "жук"))
                        (ArTau (AtLabel "w") (ExDispatch ExRoot (AtLabel "ю")))
                    )
                    (ExFormation [BiTau (AtLabel "w") (ExDispatch ExRoot (AtLabel "ю"))])
                    ExRoot
                , EvDiverged
                    2
                    ( ExDispatch ExXi (AtLabel "then")
                    , ExFormation [BiTau (AtLabel "q") (ExDispatch ExRoot (AtLabel "ю"))]
                    )
                    ( ExDispatch ExXi (AtLabel "else")
                    , ExFormation [BiTau (AtLabel "w") (ExDispatch ExRoot (AtLabel "ю"))]
                    )
                    [AtLabel "q"]
                    Unnamed
                ]
          )
      lines written
        `shouldContain` [ "    <diverged left=\"𝑛·1·2\" right=\"𝑛·1·4\" at=\".q\" reason=\"the join names no otherwise\"><left><ref attr=\"q\">Φ.ю</ref></left><right/></diverged>"
                        ]
    it "writes a side of a join that is a path as that path in the markup" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvDiverged
                    2
                    (ExDispatch ExXi (AtLabel "a"), ExDispatch ExRoot (AtLabel "ёж"))
                    (ExDispatch ExXi (AtLabel "b"), ExDispatch ExRoot (AtLabel "щука"))
                    []
                    (Unformed Righthand)
                ]
          )
      lines written
        `shouldContain` [ "    <diverged left=\"Φ.ёж\" right=\"Φ.щука\" reason=\"the right side is no formation\"><left>Φ.ёж</left><right>Φ.щука</right></diverged>"
                        ]
    it "writes a side of a join read from a meta by the meta of its line in the markup" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvDiverged
                    2
                    (ExMeta "n3", ExFormation [BiTau AtPhi (ExFormation [BiDelta (BtOne "1F")])])
                    (ExMeta "n4", ExFormation [BiTau AtPhi (ExFormation [BiDelta (BtOne "2E")])])
                    [AtPhi, AtDelta]
                    Unnamed
                ]
          )
      lines written
        `shouldContain` [ "    <diverged left=\"𝑛3·1\" right=\"𝑛4·1\" at=\".φ.Δ\" reason=\"the join names no otherwise\"><left Δ=\"1F-\"/><right Δ=\"2E-\"/></diverged>"
                        ]
    it
      "writes where the two sides of a join differ and why no formation was fabricated of them in the markup"
      $ do
        (_, written) <-
          recordedXml
            ( \record ->
                mapM_
                  record
                  [ EvRun Morphing "Φ"
                  , EvFiring 1 "L_ф" Morphing ExRoot
                  , EvDiverged
                      2
                      (ExMeta "n5", ExFormation [BiLambda (FnSymbol 8)])
                      (ExMeta "n6", ExFormation [BiTau AtPhi (ExDispatch ExRoot (AtLabel "ёрш"))])
                      [AtLambda]
                      (Holding Lefthand AtLambda)
                  ]
            )
        lines written
          `shouldContain` [ "    <diverged left=\"𝜎8\" right=\"𝑛6·1\" at=\".λ\" reason=\"the left side is an atom\"><left λ=\"𝜎8\"/><right/></diverged>"
                          ]
    it "writes the void a side of a join leaves where the two sides differ in the markup" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvDiverged
                    2
                    (ExMeta "n3", ExFormation [BiVoid (AtLabel "щи")])
                    (ExMeta "n4", ExFormation [BiTau (AtLabel "щи") (ExDispatch ExRoot (AtLabel "ёж"))])
                    [AtLabel "щи"]
                    Unnamed
                ]
          )
      lines written
        `shouldContain` [ "    <diverged left=\"𝑛3·1\" right=\"𝑛4·1\" at=\".щи\" reason=\"the join names no otherwise\"><left><void attr=\"щи\"/></left><right><ref attr=\"щи\">Φ.ёж</ref></right></diverged>"
                        ]
    it
      "writes two sides a join could not join for a void as an element naming both and the attribute in the markup"
      $ do
        (_, written) <-
          recordedXml
            ( \record ->
                mapM_
                  record
                  [ EvRun Morphing "Φ"
                  , EvFiring 1 "L_ф" Morphing ExRoot
                  , EvUnripe
                      2
                      (ExMeta "n3", ExFormation [BiTau (AtLabel "щи") (ExFormation [])])
                      (ExMeta "n4", ExFormation [BiVoid (AtLabel "щи")])
                      Righthand
                      [AtLabel "щи"]
                  ]
            )
        lines written `shouldContain` ["    <unripe left=\"𝑛3·1\" right=\"𝑛4·1\" at=\"щи\"/>"]
    it "writes the path of an attribute deep in the right side that it leaves void to the markup" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvUnripe
                    2
                    (ExMeta "n7", ExFormation [BiTau (AtLabel "пень") (ExFormation [])])
                    (ExMeta "n9", ExFormation [BiVoid (AtLabel "мох")])
                    Righthand
                    [AtLabel "пень", AtLabel "мох"]
                ]
          )
      lines written `shouldContain` ["    <unripe left=\"𝑛7·1\" right=\"𝑛9·1\" at=\"пень.мох\"/>"]
    it "writes the formation a join fabricated as an element naming both sides in the markup" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ф" Morphing ExRoot
                , EvFabricated
                    2
                    (ExMeta "n3", ExFormation [BiTau AtPhi (ExDispatch ExRoot (AtLabel "ёж"))])
                    (ExMeta "n4", ExFormation [BiTau (AtLabel "к") (ExDispatch ExRoot (AtLabel "щука"))])
                    []
                    ( ExFormation
                        [ BiTau
                            AtPhi
                            ( ExFormation
                                [ BiLambda (Function "L_ж")
                                , BiTau (AtLabel "on") (ExFormation [BiDelta (BtOne "05")])
                                , BiTau
                                    (AtLabel "left")
                                    (ExDispatch (ExFormation [BiTau AtPhi (ExDispatch ExRoot (AtLabel "ёж"))]) AtPhi)
                                , BiTau
                                    (AtLabel "right")
                                    (ExDispatch (ExFormation [BiTau (AtLabel "к") (ExDispatch ExRoot (AtLabel "щука"))]) AtPhi)
                                ]
                            )
                        , BiTau
                            (AtLabel "к")
                            ( ExFormation
                                [ BiLambda (Function "L_ж")
                                , BiTau (AtLabel "on") (ExFormation [BiDelta (BtOne "05")])
                                , BiTau
                                    (AtLabel "left")
                                    (ExDispatch (ExFormation [BiTau AtPhi (ExDispatch ExRoot (AtLabel "ёж"))]) (AtLabel "к"))
                                , BiTau
                                    (AtLabel "right")
                                    (ExDispatch (ExFormation [BiTau (AtLabel "к") (ExDispatch ExRoot (AtLabel "щука"))]) (AtLabel "к"))
                                ]
                            )
                        ]
                    )
                ]
          )
      lines written
        `shouldContain` ["    <fabricated meta=\"𝑛·1·1\" left=\"𝑛3·1\" right=\"𝑛4·1\">𝑒·1·5</fabricated>"]
    it "keeps the name of a fabricated formation with shared sides when it is remembered and evaluated" $ do
      let side = ExMeta "n·1"
          term = ExFormation [BiTau (AtLabel "left") side]
          source = ExDispatch ExRoot (AtLabel "fork")
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_fork" Morphing ExRoot
                , EvFabricated 2 (ExMeta "n1", ExRoot) (ExMeta "n2", ExXi) [(side, ExRoot)] term
                , EvRemembered 2 term source
                , EvEvaluated 2 source term
                ]
          )
      lines written
        `shouldContain` [ "    <fabricated meta=\"𝑛·1·1\" left=\"𝑛1·1\" right=\"𝑛2·1\">𝑒·1·1</fabricated>"
                        , "    <remembered of=\"𝑛·1·1\" as=\"Φ.fork\"/>"
                        , "    <evaluated meta=\"𝑛·1·2\" of=\"Φ.fork\">𝑛·1·1</evaluated>"
                        ]
    it "keeps the name of a fabricated formation distinct from another with the same attributes" $ do
      let term = ExFormation [BiTau (AtLabel "left") ExRoot]
          other = ExFormation [BiTau (AtLabel "left") ExXi]
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFabricated 1 (ExMeta "n1", ExRoot) (ExMeta "n2", ExXi) [] term
                , EvRemembered 1 other (ExDispatch ExRoot (AtLabel "other"))
                , EvRemembered 1 term (ExDispatch ExRoot (AtLabel "fork"))
                ]
          )
      lines written
        `shouldContain` ["  <remembered meta=\"𝑛·0·2\" as=\"Φ.other\"/>", "  <remembered of=\"𝑛·0·1\" as=\"Φ.fork\"/>"]
    it
      "writes the meta a cast bound as an element naming the meta it read and the meta whose shape it took"
      $ do
        (_, written) <-
          recordedXml
            ( \record ->
                mapM_
                  record
                  [ EvRun Morphing "Φ"
                  , EvFiring 1 "L_ф" Morphing ExRoot
                  , EvCast
                      2
                      "𝑛9"
                      (ExMeta "n2")
                      (ExMeta "n4")
                      ( ExFormation
                          [ BiTau AtPhi (ExFormation [BiTau AtPhi (ExFormation [BiLambda (FnSymbol 7)])])
                          , BiTau (AtLabel "щ") ExRoot
                          ]
                      )
                  ]
            )
        lines written `shouldContain` ["    <cast meta=\"𝑛9·1\" of=\"𝑛2·1\" up-to=\"𝑛4·1\">𝑒·1·2</cast>"]
    it "writes the symbol a symbolize line minted as an element holding the datum it stands for" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_ record [EvRun Morphing "Φ", EvFiring 1 "L_ф" Morphing ExRoot, EvSymbolized 2 6 (BtOne "4A")]
          )
      lines written `shouldContain` ["    <symbolized symbol=\"𝜎6\">4A-</symbolized>"]
    it
      "writes the double eight bytes hold as the number of the element of the symbol a symbolize line minted"
      $ do
        (_, written) <-
          recordedXml
            ( \record ->
                mapM_
                  record
                  [ EvRun Morphing "Φ"
                  , EvFiring 1 "L_ф" Morphing ExRoot
                  , EvSymbolized 2 6 (BtMany ["C0", "09", "1E", "B8", "51", "EB", "85", "1F"])
                  ]
            )
        lines written
          `shouldContain` ["    <symbolized symbol=\"𝜎6\" number=\"-3.14\">C0-09-1E-B8-51-EB-85-1F</symbolized>"]
    it "wraps the run in no path element" $ do
      (_, written) <- recordedWhole (\record -> mapM_ record [EvRun Morphing "Φ", EvDelta 1 (BtOne "0C")])
      filter (isInfixOf "path>") (lines written) `shouldBe` []
    it "indents the elements of a run inside the root" $ do
      (_, written) <- recordedWhole (\record -> mapM_ record [EvRun Morphing "Φ", EvDelta 1 (BtOne "0C")])
      filter (isInfixOf "morph") (lines written) `shouldBe` ["  <morph at=\"Φ\">", "  </morph>"]
    it "writes a firing no entry answered as an element naming the term it got stuck on" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_щ" Morphing ExRoot
                , EvStuck 2 "L_щ" Morphing (ExFormation [BiLambda (FnSymbol 120)])
                ]
          )
      lines written `shouldContain` ["    <unanswered λ=\"L_щ\" by=\"morph\">𝜎120</unanswered>"]
    it "writes a symbol nothing can fire as an element of its own, naming the term 𝕄 worked on" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvOpaque 1 120 Morphing (ExDispatch (ExFormation [BiLambda (FnSymbol 120)]) (AtLabel "щ"))
                ]
          )
      lines written `shouldContain` ["  <opaque symbol=\"𝜎120\" by=\"morph\">𝜎120.щ</opaque>"]
    it "writes the symbol a dispatch off a bare symbol gave as an element naming the dispatch" $ do
      (_, written) <-
        recordedXml
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvStarted 1 Morphing ExRoot
                , EvOpaqued 1 8 (ExDispatch (ExFormation [BiLambda (FnSymbol 7)]) (AtLabel "щ"))
                ]
          )
      lines written `shouldContain` ["  <opaque symbol=\"𝜎8\" of=\"𝜎7.щ\"/>"]
    it "writes a stuck firing as an element of the word the text uses" $ do
      (_, written) <-
        recordedXml
          (\record -> mapM_ record [EvRun Morphing "Φ", EvFiring 1 "L_щ" Morphing ExRoot, EvStuckOn 2 "L_жук"])
      lines written `shouldContain` ["    <stuck λ=\"L_жук\"/>"]

  describe "perSecond" $ do
    it "divides the firings by the seconds the run took" $
      perSecond 20 2000 `shouldBe` 10
    it "floors the milliseconds at one so a run under one never divides by zero" $
      perSecond 5 0 `shouldBe` 5000

  describe "endEval" $ do
    it "writes nothing once a run that never opened the protocol closes" $ withScratchDir $ \dir -> do
      let path = dir </> "protocol.txt"
      createDirectoryIfMissing True dir
      cursor <- newIORef emptyProtocol
      began <- getMonotonicTime
      withFile path WriteMode (\handle -> endEval handle cursor began)
      content <- readUtf8 path
      content `shouldBe` ""

    it "closes a run that opened the protocol with its msec, firings and fps" $ withScratchDir $ \dir -> do
      let path = dir </> "protocol.txt"
      createDirectoryIfMissing True dir
      cursor <- newIORef emptyProtocol{_begun = True, _fired = 5}
      began <- getMonotonicTime
      withFile path WriteMode (\handle -> endEval handle cursor began)
      content <- readUtf8 path
      map (takeWhile (/= ' ')) (lines content) `shouldBe` ["msec", "firings", "fps"]

    it "names the firings of the run it closes" $ withScratchDir $ \dir -> do
      let path = dir </> "protocol.txt"
      createDirectoryIfMissing True dir
      cursor <- newIORef emptyProtocol{_begun = True, _fired = 5}
      began <- getMonotonicTime
      withFile path WriteMode (\handle -> endEval handle cursor began)
      content <- readUtf8 path
      lines content `shouldSatisfy` elem "firings 5"

  describe "endEvalXml" $ do
    it "writes nothing once a run that never opened the protocol closes" $ withScratchDir $ \dir -> do
      let path = dir </> "protocol.xml"
      createDirectoryIfMissing True dir
      cursor <- newIORef emptyNesting
      began <- getMonotonicTime
      withFile path WriteMode (\handle -> endEvalXml handle cursor began)
      content <- readUtf8 path
      content `shouldBe` ""

    it "closes every element still open before it writes any total" $ withScratchDir $ \dir -> do
      let path = dir </> "protocol.xml"
      createDirectoryIfMissing True dir
      cursor <-
        newIORef emptyNesting{_fires = 3, _closing = [(1, "evaluate"), (0, "morph"), (-1, "protocol")]}
      began <- getMonotonicTime
      withFile path WriteMode (\handle -> endEvalXml handle cursor began)
      content <- readUtf8 path
      take 2 (lines content) `shouldBe` ["    </evaluate>", "  </morph>"]

    it "names the firings of the run it closes" $ withScratchDir $ \dir -> do
      let path = dir </> "protocol.xml"
      createDirectoryIfMissing True dir
      cursor <- newIORef emptyNesting{_fires = 3, _closing = [(0, "morph"), (-1, "protocol")]}
      began <- getMonotonicTime
      withFile path WriteMode (\handle -> endEvalXml handle cursor began)
      content <- readUtf8 path
      lines content `shouldSatisfy` elem "  <firings>3</firings>"

    it "closes the document with '</protocol>' once every total is written" $ withScratchDir $ \dir -> do
      let path = dir </> "protocol.xml"
      createDirectoryIfMissing True dir
      cursor <- newIORef emptyNesting{_closing = [(-1, "protocol")]}
      began <- getMonotonicTime
      withFile path WriteMode (\handle -> endEvalXml handle cursor began)
      content <- readUtf8 path
      last (lines content) `shouldBe` "</protocol>"

    it "writes the msec before the firings it closes with" $ withScratchDir $ \dir -> do
      let path = dir </> "protocol.xml"
      createDirectoryIfMissing True dir
      cursor <- newIORef emptyNesting{_closing = [(-1, "protocol")]}
      began <- getMonotonicTime
      withFile path WriteMode (\handle -> endEvalXml handle cursor began)
      content <- readUtf8 path
      take 1 (lines content) `shouldSatisfy` any (isPrefixOf "  <msec>")

    it "writes the fps after the firings it closes with" $ withScratchDir $ \dir -> do
      let path = dir </> "protocol.xml"
      createDirectoryIfMissing True dir
      cursor <- newIORef emptyNesting{_closing = [(-1, "protocol")]}
      began <- getMonotonicTime
      withFile path WriteMode (\handle -> endEvalXml handle cursor began)
      content <- readUtf8 path
      (lines content !! 2) `shouldSatisfy` isPrefixOf "  <fps>"

    it "counts the firings of every λ function, the most fired one first" $ do
      (_, written) <-
        recordedWhole
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvFiring 1 "L_ёж" Morphing ExRoot
                , EvFiring 1 "L_уж" Morphing ExRoot
                , EvFiring 1 "L_уж" Morphing ExRoot
                ]
          )
      filter ("    <lambda " `isPrefixOf`) (lines written)
        `shouldBe` ["    <lambda λ=\"L_уж\" firings=\"2\"/>", "    <lambda λ=\"L_ёж\" firings=\"1\"/>"]

    it "counts an application together with the formation it made" $ do
      (_, written) <-
        recordedWhole
          ( \record ->
              mapM_
                record
                [ EvRun Morphing "Φ"
                , EvApplied 1 Morphing (ExApplication ExRoot (ArTau (AtLabel "щ") ExRoot)) (ExFormation []) ExRoot
                ]
          )
      statistics written
        `shouldBe` [ "    <formations>1</formations>"
                   , "    <applications>1</applications>"
                   , "    <dispatches>0</dispatches>"
                   , "    <loops>0</loops>"
                   ]

    it "counts a formation that took its ρ as no application" $ do
      (_, written) <- recordedWhole (\record -> mapM_ record [EvRun Morphing "Φ", EvParented, EvParented])
      statistics written
        `shouldBe` [ "    <formations>2</formations>"
                   , "    <applications>0</applications>"
                   , "    <dispatches>0</dispatches>"
                   , "    <loops>0</loops>"
                   ]

    it "counts the dispatches that write no element" $ do
      (_, written) <-
        recordedWhole
          (\record -> mapM_ record [EvRun Morphing "Φ", EvDispatched, EvDispatched, EvDispatched])
      statistics written
        `shouldBe` [ "    <formations>0</formations>"
                   , "    <applications>0</applications>"
                   , "    <dispatches>3</dispatches>"
                   , "    <loops>0</loops>"
                   ]

    it "counts the loops it cut" $ do
      (_, written) <-
        recordedWhole
          (\record -> mapM_ record [EvRun Morphing "Φ", EvLooped 1 Morphing (ExFormation []) ExRoot Nothing])
      statistics written
        `shouldBe` [ "    <formations>0</formations>"
                   , "    <applications>0</applications>"
                   , "    <dispatches>0</dispatches>"
                   , "    <loops>1</loops>"
                   ]
