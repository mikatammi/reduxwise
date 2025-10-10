{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

module ReduxWise.Analysis.Types
  ( -- * Core Analysis Types
    IOOperation(..)
  , IOType(..)
  , Yield(..)
  , YieldType(..)
  , Computation(..)
  , ComputationType(..)
  , ControlFlow(..)
  , FunctionAnalysis(..)
  , FileAnalysis(..)
  , ProjectReport(..)
  , Schedulability(..)
  ) where

import Data.Aeson (ToJSON(..), object, (.=))
import Data.Text (Text)
import GHC.Generics (Generic)

-- | Types of IO operations in embedded systems
data IOType
  = I2CRead | I2CWrite
  | SPIRead | SPIWrite
  | FlashRead | FlashWrite | FlashErase
  | UARTTx | UARTRx
  | NetworkTx | NetworkRx
  | ADCRead
  | GPIOInterrupt
  deriving (Show, Eq, Generic)

instance ToJSON IOType

-- | An IO operation detected in the code
data IOOperation = IOOperation
  { ioType :: IOType
  , ioLine :: Int
  , ioExpression :: Text
  , ioWeight :: Int
  } deriving (Show, Eq, Generic)

instance ToJSON IOOperation where
  toJSON op = object
    [ "type" .= ioType op
    , "line" .= ioLine op
    , "expression" .= ioExpression op
    , "weight" .= ioWeight op
    ]

-- | Types of yield points
data YieldType
  = Await
  | YieldNow
  | TaskSwitch
  deriving (Show, Eq, Generic)

instance ToJSON YieldType

-- | A yield point detected in the code
data Yield = Yield
  { yieldType :: YieldType
  , yieldLine :: Int
  , yieldWeight :: Int
  } deriving (Show, Eq, Generic)

instance ToJSON Yield where
  toJSON y = object
    [ "type" .= yieldType y
    , "line" .= yieldLine y
    , "weight" .= yieldWeight y
    ]

-- | Types of computational operations
data ComputationType
  = ForLoop | WhileLoop | Loop
  | IfBranch | Match
  | Arithmetic | Bitwise
  | FloatingPoint
  | Recursion
  deriving (Show, Eq, Generic)

instance ToJSON ComputationType

-- | A computational operation detected in the code
data Computation = Computation
  { compType :: ComputationType
  , compLine :: Int
  , compWeight :: Double
  } deriving (Show, Eq, Generic)

instance ToJSON Computation where
  toJSON c = object
    [ "type" .= compType c
    , "line" .= compLine c
    , "weight" .= compWeight c
    ]

-- | Control flow information
data ControlFlow = ControlFlow
  { cfLoopCount :: Int
  , cfBranchCount :: Int
  , cfMaxDepth :: Int
  } deriving (Show, Eq, Generic)

instance ToJSON ControlFlow where
  toJSON cf = object
    [ "loop_count" .= cfLoopCount cf
    , "branch_count" .= cfBranchCount cf
    , "max_depth" .= cfMaxDepth cf
    ]

-- | Schedulability classification
data Schedulability = Schedulability
  { schedPriority :: Text
  , schedType :: Text
  } deriving (Show, Eq, Generic)

instance ToJSON Schedulability where
  toJSON s = object
    [ "priority" .= schedPriority s
    , "type" .= schedType s
    ]

-- | Analysis result for a single function
data FunctionAnalysis = FunctionAnalysis
  { funcName :: Text
  , funcIsAsync :: Bool
  , funcLineStart :: Int
  , funcLineEnd :: Int
  , funcIOOps :: [IOOperation]
  , funcYields :: [Yield]
  , funcComputations :: [Computation]
  , funcControlFlow :: ControlFlow
  , funcComplexityScore :: Int
  , funcSchedulability :: Schedulability
  } deriving (Show, Eq, Generic)

instance ToJSON FunctionAnalysis where
  toJSON f = object
    [ "name" .= funcName f
    , "is_async" .= funcIsAsync f
    , "line_start" .= funcLineStart f
    , "line_end" .= funcLineEnd f
    , "io_operations" .= funcIOOps f
    , "yields" .= funcYields f
    , "computations" .= funcComputations f
    , "control_flow" .= funcControlFlow f
    , "complexity_score" .= funcComplexityScore f
    , "schedulability" .= funcSchedulability f
    ]

-- | Analysis result for a single file
data FileAnalysis = FileAnalysis
  { filePath :: FilePath
  , fileFunctions :: [FunctionAnalysis]
  } deriving (Show, Eq, Generic)

instance ToJSON FileAnalysis where
  toJSON f = object
    [ "path" .= filePath f
    , "functions" .= fileFunctions f
    ]

-- | Complete project analysis report
data ProjectReport = ProjectReport
  { reportProject :: FilePath
  , reportFiles :: [FileAnalysis]
  , reportTotalFunctions :: Int
  , reportIOBoundFunctions :: Int
  , reportCPUBoundFunctions :: Int
  } deriving (Show, Eq, Generic)

instance ToJSON ProjectReport where
  toJSON r = object
    [ "project" .= reportProject r
    , "files" .= reportFiles r
    , "summary" .= object
        [ "total_functions" .= reportTotalFunctions r
        , "io_bound_functions" .= reportIOBoundFunctions r
        , "cpu_bound_functions" .= reportCPUBoundFunctions r
        ]
    ]
