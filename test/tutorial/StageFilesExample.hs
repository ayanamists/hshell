{-# LANGUAGE OverloadedStrings, QuasiQuotes #-}

module StageFilesExample (Config (..), AppError (..), App, stageFiles) where

import Control.Monad.Except (ExceptT)
import Control.Monad.Reader (ReaderT, ask)
import Data.Text (Text)
import Shell
import Shell.Process (runShell)

data AppError = AppCmdErr CmdError
type App = ReaderT Config (ExceptT AppError IO)

stageFiles :: FilePath -> [OsPath] -> App Text
stageFiles repo files = runShell $ withCwd repo $ do
  cfg <- ask
  withDefaultTimeout (cfgTimeout cfg) $ do
    runWith_ AppCmdErr [cmd|git add -- {files...}|]
    runWith @Text AppCmdErr [cmd|git rev-parse HEAD|]

newtype Config = Config {cfgTimeout :: Int}
