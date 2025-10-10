{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE BangPatterns #-}

module ReduxWise.Rust.Parser
  ( parseRustFile
  , analyzeFunction
  ) where

import Control.Exception (catch, IOException)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.List (foldl')

import ReduxWise.Analysis.Types
import ReduxWise.Rust.Patterns

-- | Parse a Rust file and extract function analyses
parseRustFile :: FilePath -> IO (Either String FileAnalysis)
parseRustFile path = catch
  (do
    content <- TIO.readFile path
    let functions = detectFunctions content
        analyses = map (analyzeFunction content) functions
    return $ Right $ FileAnalysis path analyses)
  (\e -> return $ Left $ "Failed to parse " ++ path ++ ": " ++ show (e :: IOException))

-- | Analyze a single function
analyzeFunction :: Text -> (Text, Int, Bool) -> FunctionAnalysis
analyzeFunction content (funcName, startLine, isAsync) =
  let endLine = findFunctionEnd content startLine
      funcLines = take (endLine - startLine + 1) $ drop (startLine - 1) (T.lines content)
      funcText = T.unlines funcLines
      
      -- Detect patterns in function body (process all lines at once)
      numberedLines = zip [startLine..] funcLines
      
      ioOps = concatMap (\(lineNum, line) -> 
                detectIOOperations line lineNum) numberedLines
      
      yields = concatMap (\(lineNum, line) ->
                detectYields line lineNum) numberedLines
      
      comps = concatMap (\(lineNum, line) ->
               detectComputations line lineNum) numberedLines
      
      -- Calculate control flow metrics
      loopCount = length $ filter isLoopComp comps
      branchCount = length $ filter isBranchComp comps
      maxDepth = estimateDepth funcText
      
      controlFlow = ControlFlow loopCount branchCount maxDepth
      
      -- Calculate complexity score
      !ioTotal = sum $ map ioWeight ioOps
      !yieldTotal = sum $ map yieldWeight yields
      !compTotal = round $ sum $ map compWeight comps
      !complexityScore = ioTotal + yieldTotal + compTotal
      
      -- Classify function
      !schedulability = classifyFunction ioTotal compTotal complexityScore
      
  in FunctionAnalysis
       { funcName = funcName
       , funcIsAsync = isAsync
       , funcLineStart = startLine
       , funcLineEnd = endLine
       , funcIOOps = ioOps
       , funcYields = yields
       , funcComputations = comps
       , funcControlFlow = controlFlow
       , funcComplexityScore = complexityScore
       , funcSchedulability = schedulability
       }

-- | Find the end line of a function (simple heuristic)
findFunctionEnd :: Text -> Int -> Int
findFunctionEnd content startLine =
  let lines' = drop startLine (T.lines content)
      -- Find matching closing brace (simplified)
      endOffset = findClosingBrace lines' 0 0
  in startLine + endOffset

-- | Find closing brace with brace counting
findClosingBrace :: [Text] -> Int -> Int -> Int
findClosingBrace [] _ offset = offset
findClosingBrace (line:rest) depth offset
  | depth == 0 && T.any (== '{') line =
      findClosingBrace rest 1 (offset + 1)
  | depth > 0 =
      let opens = T.count "{" line
          closes = T.count "}" line
          newDepth = depth + opens - closes
      in if newDepth == 0
         then offset
         else findClosingBrace rest newDepth (offset + 1)
  | otherwise = findClosingBrace rest depth (offset + 1)

-- | Check if computation is a loop
isLoopComp :: Computation -> Bool
isLoopComp comp = compType comp `elem` [ForLoop, WhileLoop, Loop]

-- | Check if computation is a branch
isBranchComp :: Computation -> Bool
isBranchComp comp = compType comp `elem` [IfBranch, Match]

-- | Estimate nesting depth (simple heuristic)
estimateDepth :: Text -> Int
estimateDepth content =
  let lines' = T.lines content
      depths = map (T.length . T.takeWhile (== ' ')) lines'
  in maximum (0 : map (`div` 4) depths)

-- | Classify function based on complexity distribution
classifyFunction :: Int -> Int -> Int -> Schedulability
classifyFunction ioTotal compTotal total
  | total == 0 = Schedulability "low" "balanced"
  | ioPercent > 0.6 = Schedulability "high" "io_bound"
  | ioPercent > 0.3 = Schedulability "medium" "balanced"
  | otherwise = Schedulability "medium" "cpu_bound"
  where
    ioPercent = fromIntegral ioTotal / fromIntegral total :: Double
