-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module FilesSpec where

import Control.Concurrent
  ( forkIOWithUnmask
  , getNumCapabilities
  , killThread
  , myThreadId
  , setNumCapabilities
  , throwTo
  )
import Control.Exception (ErrorCall (ErrorCall), SomeException, bracket, try, uninterruptibleMask_)
import Control.Monad (forM, forM_, void, when)
import Data.ByteString qualified as BS
import Data.List (sort)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time.Clock.POSIX (getPOSIXTime)
import Files (FsException (..), allPathsIn, ensuredFile, overwrite)
import GHC.Clock (getMonotonicTime)
import System.Directory
  ( createDirectoryIfMissing
  , createDirectoryLink
  , createFileLink
  , executable
  , getPermissions
  , getTemporaryDirectory
  , listDirectory
  , pathIsSymbolicLink
  , removeDirectoryRecursive
  , setOwnerExecutable
  , setPermissions
  )
import System.FilePath ((</>))
import System.Info (os)
import Test.Hspec (Spec, describe, it, pendingWith, shouldBe, shouldReturn, shouldSatisfy)

exceptionPath :: FsException -> FilePath
exceptionPath (FileDoesNotExist file) = file
exceptionPath (DirectoryDoesNotExist directory) = directory
exceptionPath (PathIsDirectory path) = path

withScratchDir :: (FilePath -> IO a) -> IO a
withScratchDir =
  bracket
    ( do
        tmp <- getTemporaryDirectory
        stamp <- getPOSIXTime
        let dir = tmp </> ("phino-files-spec-" ++ show (floor (stamp * 1000000) :: Integer))
        createDirectoryIfMissing True dir
        pure dir
    )
    removeDirectoryRecursive

spec :: Spec
spec = do
  fileWrites
  pathDiscovery

fileWrites :: Spec
fileWrites = do
  describe "ensuredFile" $ do
    it "returns the path of an existing file" $
      withScratchDir $ \dir -> do
        let path = dir </> "existing.txt"
        writeFile path "content"
        ensuredFile path >>= (`shouldBe` path)
    it "throws PathIsDirectory for a directory" $
      withScratchDir $ \dir -> do
        let path = dir </> "subdir"
        createDirectoryIfMissing True path
        result <- try (ensuredFile path) :: IO (Either FsException FilePath)
        case result of
          Left exc -> exceptionPath exc `shouldBe` path
          _ -> fail "expected a PathIsDirectory exception to be thrown"

  describe "overwrite" $ do
    it "replaces the content of an existing file with utf-8 bytes" $ withScratchDir $ \dir -> do
      let path = dir </> "φ-replaced.phi"
      BS.writeFile path (TE.encodeUtf8 (T.pack "{⟦ x ↦ ξ.y ⟧}"))
      overwrite path "{⟦ ψ ↦ Φ.org.eolang ⟧}"
      TE.decodeUtf8 <$> BS.readFile path `shouldReturn` T.pack "{⟦ ψ ↦ Φ.org.eolang ⟧}"
    it "keeps the previous content when the new one fails half-way" $ withScratchDir $ \dir -> do
      let path = dir </> "kept.phi"
      BS.writeFile path (TE.encodeUtf8 (T.pack "{⟦ original ↦ ∅ ⟧}"))
      void (try (overwrite path ("{⟦ partial ↦ " ++ error "broken content")) :: IO (Either ErrorCall ()))
      TE.decodeUtf8 <$> BS.readFile path `shouldReturn` T.pack "{⟦ original ↦ ∅ ⟧}"
    it "leaves no temporary file when the new content fails half-way" $ withScratchDir $ \dir -> do
      BS.writeFile (dir </> "lonely.phi") BS.empty
      void
        ( try (overwrite (dir </> "lonely.phi") (replicate 100000 'ω' ++ error "broken tail")) ::
            IO (Either ErrorCall ())
        )
      listDirectory dir `shouldReturn` ["lonely.phi"]
    it "answers a cut at any moment with nothing but the cut" $ withScratchDir $ \dir ->
      bracket (getNumCapabilities <* setNumCapabilities 2) setNumCapabilities $ \_ -> do
        caller <- myThreadId
        let spinning :: Double -> IO ()
            spinning due = getMonotonicTime >>= (`when` spinning due) . (< due)
            cutting :: Int -> IO ()
            cutting delay =
              getMonotonicTime >>= spinning . (+ fromIntegral delay / 1000000) >> throwTo caller (ErrorCall "cut")
        outcomes <- forM [0 .. 1999 :: Int] $ \turn ->
          try
            ( bracket
                (forkIOWithUnmask (\unmask -> unmask (cutting (turn `mod` 400))))
                (uninterruptibleMask_ . killThread)
                (const (overwrite (dir </> "ξut.phi") (replicate 200 'ж')))
            ) ::
            IO (Either SomeException ())
        filter (/= "cut") [show failure | Left failure <- outcomes] `shouldBe` []
    it "writes through a symbolic link and keeps the link" $ withScratchDir $ \dir -> do
      let real = dir </> "real.phi"
          link = dir </> "link.phi"
      BS.writeFile real (TE.encodeUtf8 (T.pack "{⟦ old ↦ ∅ ⟧}"))
      if os == "mingw32"
        then pendingWith "Windows does not create file symbolic links without elevated privileges"
        else do
          createFileLink real link
          overwrite link "{⟦ new ↦ ∅ ⟧}"
          TE.decodeUtf8 <$> BS.readFile real `shouldReturn` T.pack "{⟦ new ↦ ∅ ⟧}"
          pathIsSymbolicLink link `shouldReturn` True
    it "keeps the executable permission of the replaced file" $ withScratchDir $ \dir -> do
      let path = dir </> "script.sh"
      BS.writeFile path BS.empty
      getPermissions path >>= setPermissions path . setOwnerExecutable True
      overwrite path "#!/bin/sh\necho ∀"
      if os == "mingw32"
        then pendingWith "Windows derives the executable permission from the file extension"
        else executable <$> getPermissions path `shouldReturn` True

pathDiscovery :: Spec
pathDiscovery = do
  describe "allPathsIn" $ do
    it "collects every leaf file path recursively" $ withScratchDir $ \dir -> do
      let nested = dir </> "a" </> "b"
      createDirectoryIfMissing True nested
      writeFile (dir </> "top.txt") "top"
      writeFile (dir </> "a" </> "mid.txt") "mid"
      writeFile (nested </> "leaf.txt") "leaf"
      paths <- allPathsIn dir
      sort paths
        `shouldBe` sort
          [ dir </> "top.txt"
          , dir </> "a" </> "mid.txt"
          , nested </> "leaf.txt"
          ]

    it "returns an empty list for an empty directory" $ withScratchDir $ \dir -> do
      paths <- allPathsIn dir
      paths `shouldBe` []

    it "does not follow symbolic links to directories" $ withScratchDir $ \dir -> do
      let nested = dir </> "nested"
          link = nested </> "back"
      createDirectoryIfMissing True nested
      writeFile (dir </> "top.txt") "top"
      if os == "mingw32"
        then pendingWith "Windows does not create directory symbolic links without elevated privileges"
        else do
          createDirectoryLink ".." link
          paths <- allPathsIn dir
          sort paths `shouldBe` [dir </> "top.txt"]

  describe "FsException" $ do
    forM_
      [ ("throws FileDoesNotExist for a missing file", "missing.txt", void . ensuredFile)
      , ("throws DirectoryDoesNotExist for a missing directory", "does-not-exist", void . allPathsIn)
      ]
      ( \(desc, name, action) -> it desc $ withScratchDir $ \dir -> do
          let path = dir </> name
          result <- try (action path) :: IO (Either FsException ())
          case result of
            Left exc -> exceptionPath exc `shouldBe` path
            _ -> fail "expected an FsException to be thrown"
      )

    forM_
      [
        ( "shows a readable message for FileDoesNotExist"
        , FileDoesNotExist "/no/such/file"
        , "File '/no/such/file' does not exist"
        )
      ,
        ( "shows a readable message for DirectoryDoesNotExist"
        , DirectoryDoesNotExist "/no/such/dir"
        , "Directory '/no/such/dir' does not exist"
        )
      ,
        ( "shows a readable message for PathIsDirectory"
        , PathIsDirectory "/no/such/dir"
        , "'/no/such/dir' is a directory, while a file is expected"
        )
      ]
      (\(desc, exc, message) -> it desc (show exc `shouldBe` message))

    it "FsException values can be inspected without throwing" $
      show (FileDoesNotExist "x") `shouldSatisfy` (not . null)
