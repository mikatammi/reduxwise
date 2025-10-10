{-# LANGUAGE OverloadedStrings #-}

module ReduxWise.Rust.Patterns
  ( detectIOOperations
  , detectYields
  , detectComputations
  , detectFunctions
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import Text.Regex.TDFA ((=~), getAllTextMatches)
import ReduxWise.Analysis.Types

-- | Detect IO operations in Rust code
detectIOOperations :: Text -> Int -> [IOOperation]
detectIOOperations content lineNum = concat
  [ detectI2C content lineNum
  , detectSPI content lineNum
  , detectFlash content lineNum
  , detectUART content lineNum
  , detectNetwork content lineNum
  , detectADC content lineNum
  , detectGPIO content lineNum
  , detectStdIO content lineNum
  ]

-- | Detect I2C operations (embedded-hal and std patterns)
detectI2C :: Text -> Int -> [IOOperation]
detectI2C line lineNum =
  let patterns = 
        [ ("\\.read\\s*\\(" :: String, I2CRead, "I2C read", 50)
        , ("\\.write\\s*\\(", I2CWrite, "I2C write", 50)
        , ("\\.write_read\\s*\\(", I2CRead, "I2C write_read", 50)
        , ("\\.transaction\\s*\\(", I2CRead, "I2C transaction", 50)
        , ("i2c.*\\.read", I2CRead, "I2C read", 50)
        , ("i2c.*\\.write", I2CWrite, "I2C write", 50)
        ]
  in concatMap (\(pat, ioType, desc, weight) ->
       if T.unpack line =~ pat
       then [IOOperation ioType lineNum desc weight]
       else []) patterns

-- | Detect SPI operations
detectSPI :: Text -> Int -> [IOOperation]
detectSPI line lineNum =
  let patterns =
        [ ("\\.transfer\\s*\\(" :: String, SPIRead, "SPI transfer", 45)
        , ("\\.transfer_in_place\\s*\\(", SPIWrite, "SPI transfer in place", 45)
        , ("spi.*\\.read", SPIRead, "SPI read", 45)
        , ("spi.*\\.write", SPIWrite, "SPI write", 45)
        , ("\\.send\\s*\\(", SPIWrite, "SPI send", 45)
        , ("\\.receive\\s*\\(", SPIRead, "SPI receive", 45)
        ]
  in concatMap (\(pat, ioType, desc, weight) ->
       if T.unpack line =~ pat
       then [IOOperation ioType lineNum desc weight]
       else []) patterns

-- | Detect Flash operations
detectFlash :: Text -> Int -> [IOOperation]
detectFlash line lineNum =
  let patterns =
        [ ("flash.*\\.erase" :: String, FlashErase, "Flash erase", 120)
        , ("\\.erase\\s*\\(", FlashErase, "Flash erase", 120)
        , ("flash.*\\.write", FlashWrite, "Flash write", 100)
        , ("flash.*\\.program", FlashWrite, "Flash program", 100)
        , ("\\.program\\s*\\(", FlashWrite, "Flash program", 100)
        , ("flash.*\\.read", FlashRead, "Flash read", 35)
        ]
  in concatMap (\(pat, ioType, desc, weight) ->
       if T.unpack line =~ pat
       then [IOOperation ioType lineNum desc weight]
       else []) patterns

-- | Detect UART operations
detectUART :: Text -> Int -> [IOOperation]
detectUART line lineNum =
  let patterns =
        [ ("uart.*\\.write" :: String, UARTTx, "UART write", 40)
        , ("uart.*\\.read", UARTRx, "UART read", 40)
        , ("serial.*\\.write", UARTTx, "Serial write", 40)
        , ("serial.*\\.read", UARTRx, "Serial read", 40)
        , ("\\.write_str\\s*\\(", UARTTx, "UART write string", 40)
        , ("\\.read_exact\\s*\\(", UARTRx, "UART read exact", 40)
        ]
  in concatMap (\(pat, ioType, desc, weight) ->
       if T.unpack line =~ pat
       then [IOOperation ioType lineNum desc weight]
       else []) patterns

-- | Detect Network operations (std library)
detectNetwork :: Text -> Int -> [IOOperation]
detectNetwork line lineNum =
  let patterns =
        [ ("TcpStream.*\\.write" :: String, NetworkTx, "TCP write", 80)
        , ("TcpStream.*\\.read", NetworkRx, "TCP read", 80)
        , ("UdpSocket.*\\.send", NetworkTx, "UDP send", 80)
        , ("UdpSocket.*\\.recv", NetworkRx, "UDP recv", 80)
        , ("\\.send_to\\s*\\(", NetworkTx, "Network send", 80)
        , ("\\.recv_from\\s*\\(", NetworkRx, "Network recv", 80)
        ]
  in concatMap (\(pat, ioType, desc, weight) ->
       if T.unpack line =~ pat
       then [IOOperation ioType lineNum desc weight]
       else []) patterns

-- | Detect ADC operations
detectADC :: Text -> Int -> [IOOperation]
detectADC line lineNum =
  let patterns =
        [ ("adc.*\\.read" :: String, ADCRead, "ADC read", 35)
        , ("\\.read_channel\\s*\\(", ADCRead, "ADC read channel", 35)
        , ("\\.convert\\s*\\(", ADCRead, "ADC convert", 35)
        ]
  in concatMap (\(pat, ioType, desc, weight) ->
       if T.unpack line =~ pat
       then [IOOperation ioType lineNum desc weight]
       else []) patterns

-- | Detect GPIO operations
detectGPIO :: Text -> Int -> [IOOperation]
detectGPIO line lineNum =
  let patterns =
        [ ("\\.set_high\\s*\\(" :: String, GPIOInterrupt, "GPIO set high", 30)
        , ("\\.set_low\\s*\\(", GPIOInterrupt, "GPIO set low", 30)
        , ("\\.toggle\\s*\\(", GPIOInterrupt, "GPIO toggle", 30)
        , ("gpio.*\\.read", GPIOInterrupt, "GPIO read", 30)
        ]
  in concatMap (\(pat, ioType, desc, weight) ->
       if T.unpack line =~ pat
       then [IOOperation ioType lineNum desc weight]
       else []) patterns

-- | Detect standard library IO operations
detectStdIO :: Text -> Int -> [IOOperation]
detectStdIO line lineNum =
  let patterns =
        [ ("File::open" :: String, FlashRead, "File open", 35)
        , ("File::create", FlashWrite, "File create", 100)
        , ("\\.read\\s*\\(", FlashRead, "File read", 35)
        , ("\\.write\\s*\\(", FlashWrite, "File write", 100)
        , ("\\.read_to_string", FlashRead, "Read to string", 35)
        , ("\\.write_all", FlashWrite, "Write all", 100)
        ]
  in concatMap (\(pat, ioType, desc, weight) ->
       if T.unpack line =~ pat
       then [IOOperation ioType lineNum desc weight]
       else []) patterns

-- | Detect yield points in Rust code
detectYields :: Text -> Int -> [Yield]
detectYields line lineNum =
  let patterns =
        [ ("\\.await" :: String, Await, 10)
        , ("yield_now\\s*\\(", YieldNow, 8)
        , ("task::yield_now", YieldNow, 8)
        ]
  in concatMap (\(pat, yieldType, weight) ->
       if T.unpack line =~ pat
       then [Yield yieldType lineNum weight]
       else []) patterns

-- | Detect computational patterns
detectComputations :: Text -> Int -> [Computation]
detectComputations line lineNum =
  let patterns =
        [ ("\\bfor\\s+" :: String, ForLoop, 3.0)
        , ("\\bwhile\\s+", WhileLoop, 3.0)
        , ("\\bloop\\s*\\{", Loop, 3.0)
        , ("\\bif\\s+", IfBranch, 0.5)
        , ("\\bmatch\\s+", Match, 1.0)
        , ("[+*/%\\-]", Arithmetic, 1.0)
        , ("[&|^]", Bitwise, 0.5)
        , ("<<|>>", Bitwise, 0.5)
        , ("f32|f64", FloatingPoint, 5.0)
        ]
  in concatMap (\(pat, compType, weight) ->
       let matches = length (getAllTextMatches (T.unpack line =~ pat) :: [String])
       in replicate matches (Computation compType lineNum weight)) patterns

-- | Detect function definitions (handles indented functions in traits/impls)
detectFunctions :: Text -> [(Text, Int, Bool)]
detectFunctions content =
  let lines' = zip [1..] (T.lines content)
      -- Pattern to match function name after "fn "
      funcPattern = "fn[[:space:]]+([a-zA-Z_][a-zA-Z0-9_]*)" :: String
      asyncPattern = "async[[:space:]]+fn" :: String
  in concatMap (\(lineNum, line) ->
       let lineStr = T.unpack line
           matches = lineStr =~ funcPattern :: [[String]]
       in if not (null matches) && length (head matches) >= 2
          then let funcName = (head matches) !! 1
                   isAsync = lineStr =~ asyncPattern :: Bool
               in [(T.pack funcName, lineNum, isAsync)]
          else []) lines'
