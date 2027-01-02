{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- SPDX-FileCopyrightText: Copyright (c) 2025 Objectionary.com
-- SPDX-License-Identifier: MIT

module Files (FsException (..), ensuredFile, allPathsIn, overwrite) where

import Control.Exception (Exception, IOException, catch, mask, onException, throwIO)
import Control.Monad (forM, when)
import System.Directory
  ( canonicalizePath
  , copyPermissions
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , listDirectory
  , pathIsSymbolicLink
  , removeFile
  , renameFile
  )
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO (Handle, hClose, hPutStr, hSetEncoding, openTempFileWithDefaultPermissions, utf8)
import Text.Printf (printf)

data FsException
  = FileDoesNotExist {_file :: FilePath}
  | DirectoryDoesNotExist {_dir :: FilePath}
  | PathIsDirectory {_path :: FilePath}
  deriving (Exception)

instance Show FsException where
  show FileDoesNotExist{..} = printf "File '%s' does not exist" _file
  show DirectoryDoesNotExist{..} = printf "Directory '%s' does not exist" _dir
  show PathIsDirectory{..} = printf "'%s' is a directory, while a file is expected" _path

ensuredFile :: FilePath -> IO FilePath
ensuredFile pth = do
  isDir <- doesDirectoryExist pth
  if isDir
    then throwIO (PathIsDirectory pth)
    else do
      exists <- doesFileExist pth
      if exists then pure pth else throwIO (FileDoesNotExist pth)

overwrite :: FilePath -> String -> IO ()
overwrite path content = do
  link <- pathIsSymbolicLink path `catch` \(_ :: IOException) -> pure False
  file <- if link then canonicalizePath path else pure path
  createDirectoryIfMissing True (takeDirectory file)
  mask $ \restore -> do
    (temp, handle) <- openTempFileWithDefaultPermissions (takeDirectory file) (takeFileName file)
    restore (filled file temp handle) `onException` (hClose handle >> removeFile temp)
    renameFile temp file `onException` removeFile temp
  where
    filled :: FilePath -> FilePath -> Handle -> IO ()
    filled file temp handle = do
      hSetEncoding handle utf8
      hPutStr handle content
      hClose handle
      exists <- doesFileExist file
      when exists (copyPermissions file temp)

allPathsIn :: FilePath -> IO [FilePath]
allPathsIn dir = do
  exists <- doesDirectoryExist dir
  names <- if exists then listDirectory dir else throwIO (DirectoryDoesNotExist dir)
  let nested = map (dir </>) names
  paths <-
    forM
      nested
      ( \path -> do
          isLink <- pathIsSymbolicLink path
          isDir <- doesDirectoryExist path
          if isLink
            then return []
            else
              if isDir
                then allPathsIn path
                else return [path]
      )
  return (concat paths)
