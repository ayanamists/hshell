{-# LANGUAGE OverloadedStrings, QuasiQuotes #-}

module WordFreq (topWords) where

import Control.Monad (foldM)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Shell
import Shell.FS qualified as FS
import Shell.Process (ShellError, sh)

topWords :: Int -> FilePath -> IO (Either ShellError [Text])
topWords n path = sh $ withDefaultEnv "LC_ALL" "C" $ do
  input <- FS.readBytes path
  ranked <-
    foldM
      (\bytes stage -> run @ByteString (stage & withStdin bytes))
      input
      [ [cmd|tr -cs A-Za-z '\n'|]
      , [cmd|tr A-Z a-z|]
      , [cmd|sort|]
      , [cmd|uniq -c|]
      , [cmd|sort -rn|]
      ]
  run @[Text] ([cmd|head -n {n}|] & withStdin ranked)
