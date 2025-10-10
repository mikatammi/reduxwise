{-# LANGUAGE OverloadedStrings #-}

module ReduxWise.CLI.Parser
  ( Options(..)
  , parseOptions
  ) where

import Options.Applicative
import Data.Text (Text)
import qualified Data.Text as T

-- | Command-line options
data Options = Options
  { optProjectPath :: FilePath
  , optOutputFile :: FilePath
  , optExcludeDirs :: [Text]
  , optWeightsFile :: Maybe FilePath
  , optPlatform :: Maybe Text
  , optVerbose :: Bool
  } deriving (Show, Eq)

-- | Parse command-line options
parseOptions :: IO Options
parseOptions = execParser opts
  where
    opts = info (optionsParser <**> helper)
      ( fullDesc
     <> progDesc "Analyze Rust projects for complexity scoring in embedded systems"
     <> header "reduxwise - Rust Complexity Analyzer for Embedded Systems" )

-- | Options parser
optionsParser :: Parser Options
optionsParser = Options
  <$> argument str
      ( metavar "PROJECT_PATH"
     <> help "Path to Rust project directory" )
  <*> strOption
      ( long "output"
     <> short 'o'
     <> metavar "FILE"
     <> value "analysis.json"
     <> showDefault
     <> help "Output JSON file path" )
  <*> option (splitCommas <$> str)
      ( long "exclude"
     <> short 'e'
     <> metavar "DIRS"
     <> value []
     <> help "Comma-separated list of additional directories to exclude (e.g., 'build,vendor')" )
  <*> optional (strOption
      ( long "weights"
     <> short 'w'
     <> metavar "FILE"
     <> help "Custom weight configuration YAML file" ))
  <*> optional (option (T.pack <$> str)
      ( long "platform"
     <> short 'p'
     <> metavar "PLATFORM"
     <> help "Target platform (e.g., 'arm-cortex-m4')" ))
  <*> switch
      ( long "verbose"
     <> short 'v'
     <> help "Enable verbose output" )

-- | Split comma-separated string into list of Text
splitCommas :: String -> [Text]
splitCommas s = filter (not . T.null) $ map T.strip $ T.splitOn "," (T.pack s)
