{-# LANGUAGE OverloadedStrings, QuasiQuotes #-}

module OverviewExample (buildWithRev) where

import Data.Text (Text)
import Shell
import Shell.FS qualified as FS
import Shell.Process (ShellError, shTrace)

buildWithRev :: FilePath -> IO (Either ShellError Text)
buildWithRev repo = shTrace $ withCwd repo $ withDefaultTimeout 300 $ do
  runLive [cmd|cabal build all|]
  sha <- run @Text [cmd|git rev-parse --short HEAD|]
  FS.writeText "dist/BUILD_REV" (sha <> "\n")
  pure sha
