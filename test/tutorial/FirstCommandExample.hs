{-# LANGUAGE OverloadedStrings, QuasiQuotes #-}

module FirstCommandExample (main) where

import Data.Text (Text)
import Data.Text.IO qualified as TIO
import Shell
import Shell.Process (formatShellError, sh)
import System.Exit (exitFailure)
import System.IO (stderr)

main :: IO ()
main = do
  result <- sh $ do
    user <- run @Text [cmd|whoami|]
    host <- run @Text [cmd|hostname|]
    pure (user <> "@" <> host)
  case result of
    Left err -> do
      TIO.hPutStrLn stderr (formatShellError err)
      exitFailure
    Right label ->
      TIO.putStrLn label
