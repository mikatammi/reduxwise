{-# LANGUAGE OverloadedStrings #-}

module ReduxWise.Report.Generator
  ( generateReport
  , writeReport
  ) where

import Data.Aeson (encode)
import qualified Data.ByteString.Lazy as BL
import Data.List (foldl')

import ReduxWise.Analysis.Types

-- | Generate a project report from file analyses
generateReport :: FilePath -> [FileAnalysis] -> ProjectReport
generateReport projectPath fileAnalyses =
  let allFunctions = concatMap fileFunctions fileAnalyses
      totalFuncs = length allFunctions
      ioBound = length $ filter isIOBound allFunctions
      cpuBound = length $ filter isCPUBound allFunctions
  in ProjectReport
       { reportProject = projectPath
       , reportFiles = fileAnalyses
       , reportTotalFunctions = totalFuncs
       , reportIOBoundFunctions = ioBound
       , reportCPUBoundFunctions = cpuBound
       }

-- | Check if function is IO-bound
isIOBound :: FunctionAnalysis -> Bool
isIOBound func = schedType (funcSchedulability func) == "io_bound"

-- | Check if function is CPU-bound
isCPUBound :: FunctionAnalysis -> Bool
isCPUBound func = schedType (funcSchedulability func) == "cpu_bound"

-- | Write report to JSON file
writeReport :: FilePath -> ProjectReport -> IO ()
writeReport outputPath report = do
  BL.writeFile outputPath (encode report)
  putStrLn $ "Report written to: " ++ outputPath
