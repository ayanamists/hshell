{-# LANGUAGE OverloadedStrings, QuasiQuotes #-}

module WorktreeTest (withGitWorktree, testCommit) where

import Control.Monad (void)
import Control.Monad.Except (MonadError)
import Control.Monad.IO.Class (MonadIO)
import Data.Text (Text)
import Shell
import Shell.FS qualified as FS
import Shell.Process (ShellError, shTrace)

withGitWorktree
  :: (MonadShell m, MonadError e m, AsCmdError e, MonadIO m, MonadMask m)
  => Text -> (FilePath -> m a) -> m a
withGitWorktree ref use =
  FS.withTempDir "hshell-wt-" $ \tmpDir ->
    bracket
      (run_ [cmd|git worktree add --detach -- {tmpDir} {ref}|] >> pure tmpDir)
      (\dir -> void (tryRun @() [cmd|git worktree remove --force -- {dir}|]))
      use

testCommit :: FilePath -> Text -> IO (Either ShellError Text)
testCommit repo ref =
  shTrace $ withCwd repo $ withDefaultTimeout 300 $
    withGitWorktree ref $ \wtDir ->
      withCwd wtDir $ do
        sha <- run @Text [cmd|git rev-parse --short HEAD|]
        runLive [cmd|cabal test all|]
        pure sha
