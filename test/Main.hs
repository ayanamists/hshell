{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Concurrent (threadDelay)
import Data.ByteString qualified as BS
import Data.Maybe (fromMaybe)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import ShellSpec qualified
import System.Directory (getCurrentDirectory)
import System.Environment (getArgs, lookupEnv)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hFlush, hSetBinaryMode, stderr, stdin, stdout)
import Test.Hspec (hspec)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ("__hshell_child__" : rest) -> runChild rest
    _ -> hspec ShellSpec.spec

-- | Cross-platform test helper invoked by 'ShellSpec' via 'getExecutablePath'
-- so subprocess integration tests run identically on Linux, macOS, and Windows.
runChild :: [String] -> IO ()
runChild args = do
  hSetBinaryMode stdin True
  hSetBinaryMode stdout True
  hSetBinaryMode stderr True
  case args of
    ["echo"] -> BS.hPut stdout "\n"
    ("echo" : xs) -> BS.hPut stdout (Text.encodeUtf8 (Text.unwords (map Text.pack xs) <> "\n"))
    ["pwd"] -> do
      cwd <- getCurrentDirectory
      BS.hPut stdout (Text.encodeUtf8 (Text.pack cwd <> "\n"))
    ["cat"] -> BS.hGetContents stdin >>= BS.hPut stdout
    ["cat-file", path] -> BS.readFile path >>= BS.hPut stdout
    ["write-stdin", path] -> BS.hGetContents stdin >>= BS.writeFile path
    ["emit-raw", tag] -> case tag of
      "non-utf8" -> BS.hPut stdout (BS.pack [0x66, 0x6f, 0x6f, 0xff, 0xfe, 0x0a])
      "gbk" -> BS.hPut stdout (BS.pack [0xc4, 0xe3, 0xba, 0xc3, 0x0d, 0x0a])
      "null-paths" -> BS.hPut stdout "a\nb\0c\0"
      "crlf-lines" -> BS.hPut stdout "one\r\ntwo\r\nthree\r\n"
      _ -> exitWith (ExitFailure 2)
    ["env", k] -> do
      v <- fromMaybe "unset" <$> lookupEnv k
      BS.hPut stdout (Text.encodeUtf8 (Text.pack v))
    ["env2", k1, k2] -> do
      v1 <- fromMaybe "unset" <$> lookupEnv k1
      v2 <- fromMaybe "unset" <$> lookupEnv k2
      BS.hPut stdout (Text.encodeUtf8 (Text.pack (v1 <> "|" <> v2)))
    ["out-err", outStr, errStr] -> do
      BS.hPut stdout (Text.encodeUtf8 (Text.pack outStr))
      BS.hPut stderr (Text.encodeUtf8 (Text.pack errStr))
      hFlush stdout
      hFlush stderr
    ["exit", codeStr] ->
      case reads codeStr of
        [(0, "")] -> exitWith ExitSuccess
        [(n, "")] -> exitWith (ExitFailure n)
        _ -> exitWith (ExitFailure 2)
    ["sleep", secsStr] ->
      case reads secsStr of
        [(s, "")] -> threadDelay (s * 1000000)
        _ -> exitWith (ExitFailure 2)
    _ -> exitWith (ExitFailure 2)
