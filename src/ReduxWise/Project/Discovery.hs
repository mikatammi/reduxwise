{-# LANGUAGE OverloadedStrings #-}

module ReduxWise.Project.Discovery
  ( discoverRustFiles
  , validateProject
  , defaultExclusions
  , DiscoveryError(..)
  ) where

import Control.Exception (Exception, throwIO)
import Control.Monad (filterM, unless)
import Data.Text (Text)
import qualified Data.Text as T
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath ((</>), takeExtension, takeFileName)
import Data.Typeable (Typeable)

-- | Default directories to exclude from analysis
defaultExclusions :: [Text]
defaultExclusions = 
  [ "target"
  , ".git"
  , "node_modules"
  , ".cargo"
  , "build"
  , "dist"
  ]

-- | Discovery errors
data DiscoveryError
  = InvalidProjectPath FilePath
  | NoCargoToml FilePath
  | NoRustFiles FilePath
  deriving (Show, Typeable)

instance Exception DiscoveryError

-- | Validate that the path is a valid Rust project
validateProject :: FilePath -> IO ()
validateProject path = do
  exists <- doesDirectoryExist path
  unless exists $ throwIO $ InvalidProjectPath path
  
  hasCargoToml <- doesFileExist (path </> "Cargo.toml")
  unless hasCargoToml $ throwIO $ NoCargoToml path

-- | Discover all Rust files in a project
discoverRustFiles :: FilePath -> [Text] -> Bool -> IO [FilePath]
discoverRustFiles root customExclusions verbose = do
  validateProject root
  files <- findRustFilesRecursive root
  if null files
    then throwIO $ NoRustFiles root
    else do
      when verbose $ putStrLn $ "Found " ++ show (length files) ++ " Rust files"
      return files
  where
    allExclusions = defaultExclusions ++ customExclusions
    
    findRustFilesRecursive :: FilePath -> IO [FilePath]
    findRustFilesRecursive dir = do
      contents <- listDirectory dir
      let paths = map (dir </>) contents
      
      -- Get all .rs files in current directory
      files <- filterM doesFileExist paths
      let rustFiles = filter (\f -> takeExtension f == ".rs") files
      
      -- Recursively search subdirectories (excluding filtered ones)
      dirs <- filterM shouldTraverse paths
      subFiles <- concat <$> mapM findRustFilesRecursive dirs
      
      return (rustFiles ++ subFiles)
    
    shouldTraverse :: FilePath -> IO Bool
    shouldTraverse path = do
      isDir <- doesDirectoryExist path
      let name = T.pack $ takeFileName path
      return $ isDir && name `notElem` allExclusions
    
    when :: Bool -> IO () -> IO ()
    when True action = action
    when False _ = return ()
