{-# LANGUAGE OverloadedStrings, QuasiQuotes #-}

module ReleaseTagTest (TagErr (..), createReleaseTag, testCleanRepo, testDirtyRepo) where

import Control.Monad (when)
import Control.Monad.Except (MonadError (..), runExceptT)
import Control.Monad.Trans.State.Strict (State, modify', runState)
import Data.Text (Text)
import Shell

data TagErr
  = DirtyWorktree
  | TagCmdErr CmdError
  deriving (Eq, Show)

createReleaseTag :: (MonadShell m, MonadError TagErr m) => FilePath -> Text -> m Text
createReleaseTag repo version =
  withCwd repo $
    withDefaultEnv "GIT_TERMINAL_PROMPT" "0" $
      withDefaultTimeout 30 $ do
        unstagedClean <- checkWith TagCmdErr [cmd|git diff --quiet|]
        stagedClean   <- checkWith TagCmdErr [cmd|git diff --cached --quiet|]
        when (not unstagedClean || not stagedClean) (throwError DirtyWorktree)
        sha <- runWith @Text TagCmdErr [cmd|git rev-parse --short HEAD|]
        runWith_ TagCmdErr [cmd|git tag -a -m "Release {version}" {version} {sha}|]
        pure sha

runFake :: (Cmd -> Either CmdError CmdOutput) -> FilePath -> Text -> (Either TagErr Text, [Cmd])
runFake respond repo version =
  let runner :: Runner (State [Cmd])
      runner c = modify' (<> [c]) >> pure (respond c)
   in runState (runShellT runner (runExceptT (createReleaseTag repo version))) []

testCleanRepo :: (Either TagErr Text, [Cmd])
testCleanRepo = runFake respond "/repo" "v1.2.0"
 where
  respond c = case cmdArgsLossy c of
    ["diff", "--quiet"] -> Right (CmdOutput 0 "" "")
    ["diff", "--cached", "--quiet"] -> Right (CmdOutput 0 "" "")
    ["rev-parse", "--short", "HEAD"] -> Right (CmdOutput 0 "c0ffee1\n" "")
    ("tag" : _) -> Right (CmdOutput 0 "" "")
    _ -> Left (CmdSpawnError (renderCmd c) "unexpected command")

testDirtyRepo :: (Either TagErr Text, [Cmd])
testDirtyRepo = runFake respond "/repo" "v1.2.0"
 where
  respond c = case cmdArgsLossy c of
    ["diff", "--quiet"] -> Left (CmdFailed (renderCmd c) 1 "" "")
    ["diff", "--cached", "--quiet"] -> Right (CmdOutput 0 "" "")
    _ -> Left (CmdSpawnError (renderCmd c) "unexpected command")
