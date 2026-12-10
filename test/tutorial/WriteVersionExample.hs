{-# LANGUAGE OverloadedStrings #-}

module WriteVersionExample (writeVersion) where

import Data.Text (Text)
import Shell
import Shell.FS qualified as FS
import Shell.Process (ShellError, sh)

writeVersion :: FilePath -> Text -> IO (Either ShellError (Either FS.FsError Text))
writeVersion dir ver = sh $ withCwd dir $ do
  prev <- FS.tryFs (FS.readText "VERSION")
  FS.writeText "VERSION" (ver <> "\n")
  pure prev
