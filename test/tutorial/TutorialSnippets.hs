{-# LANGUAGE OverloadedStrings, QuasiQuotes #-}

module TutorialSnippets (
  MyConfig (..),
  MyErr (..),
  firstCommandGhciExprs,
  quotesBracesAndBin,
  fromResultShowcase,
  checkAndRunMaybe,
  diffWithIgnoreStatus,
  adhocJsonLookup,
  modifierExample,
  pipingStdinExample,
  liveAndInteractiveExamples,
  scopingExample,
  orElseExample,
  repoState,
  tempDirExample,
  fetchHead,
  prodRunner,
  timingMiddleware,
) where

import Control.Monad (unless, when)
import Control.Monad.Except (MonadError (..))
import Control.Monad.Trans.Class (lift)
import Data.Aeson (FromJSON (..), Value, withObject)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as TIO
import GHC.Clock (getMonotonicTimeNSec)
import Shell
import Shell.FS qualified as FS
import Shell.Process (Sh, ShellError (..), localProcessRunner, sh, shRun)
import System.IO (stderr)

data MyConfig = MyConfig deriving (Eq, Show)

instance FromJSON MyConfig where
  parseJSON = withObject "MyConfig" (\_ -> pure MyConfig)

newtype MyErr = MyCmdErr CmdError
  deriving (Eq, Show)

firstCommandGhciExprs :: (IO (Either CmdError Text), IO (Either ShellError Text), IO (Either ShellError Bool))
firstCommandGhciExprs =
  ( shRun @Text [cmd|echo hello|]
  , sh $ run @Text [cmd|uname -s|]
  , sh $ check [cmd|test -f hshell.cabal|]
  )

quotesBracesAndBin :: (Cmd, Cmd, Cmd)
quotesBracesAndBin =
  let jqFilter = ".items[] | {name: .name}" :: Text
      c1 = [cmd|jq '{{a: .foo}}'|]
      c2 = [cmd|jq {jqFilter}|]
      bin = "/usr/bin/env" :: FilePath
      c3 = [cmd|{bin} --version|]
   in (c1, c2, c3)

fromResultShowcase :: Sh (Text, [Text], ByteString, Text, OsPath, [OsPath], Value, MyConfig)
fromResultShowcase = do
  -- Assert exit 0, ignore stdout:
  run_ [cmd|git fetch origin|]

  -- Strict UTF-8 stdout with at most one trailing LF or CRLF removed:
  sha <- run @Text [cmd|git rev-parse --short HEAD|]

  -- Strict UTF-8 stdout split into lines (trailing CR stripped per line):
  branches <- run @[Text] [cmd|git branch --format=%(refname:short)|]

  -- Raw stdout bytes (no decoding, no newline stripping):
  raw <- run @ByteString [cmd|cat image.png|]

  -- Lenient UTF-8 (replaces invalid sequences with U+FFFD):
  LossyText txt <- run @LossyText [cmd|cat legacy.log|]

  -- Lossless platform-native paths (preserves non-UTF-8 POSIX bytes):
  top <- run @OsPath [cmd|git rev-parse --show-toplevel|]
  NullSeparated files <- run @(NullSeparated [OsPath]) [cmd|git ls-files -z|]

  -- JSON decoded into Aeson Value or any FromJSON type:
  val <- run @Value [cmd|jq -n '{{ok: true, count: 3}}'|]
  Json cfg <- run @(Json MyConfig) [cmd|my-tool dump-config --json|]
  pure (sha, branches, raw, txt, top, files, val, cfg)

checkAndRunMaybe :: Sh (Bool, Maybe Text)
checkAndRunMaybe = do
  isClean <- check [cmd|git diff --quiet|]
  mTag    <- runMaybe @Text [cmd|git describe --tags --exact-match|]
  pure (isClean, mTag)

diffWithIgnoreStatus :: Sh (Maybe ByteString)
diffWithIgnoreStatus = do
  out <- run @CmdOutput ([cmd|diff -u a.txt b.txt|] & ignoreStatus)
  case outExitCode out of
    0 -> pure Nothing
    1 -> pure (Just (outStdout out))
    n -> throwError (fromCmdError (CmdFailed "diff" n "" "diff failed"))

adhocJsonLookup :: Sh (Maybe Text, Maybe Int)
adhocJsonLookup = do
  val <- run @Value [cmd|jq -n '{{state: "open", count: 3}}'|]
  let state = val ?. "state" >>= asText   -- Just "open"
      count = val ?. "count" >>= asInt    -- Just 3
  pure (state, count)

modifierExample :: Cmd
modifierExample =
  let base = [cmd|git status --porcelain|]
      c = base
        & inDir "/path/to/repo"
        & withEnv "LC_ALL" "C"
        & unsetEnv "GIT_DIR"
        & withTimeout 10
        & withMaxBytes (4 * 1024 * 1024)
   in c

pipingStdinExample :: Sh [Text]
pipingStdinExample = do
  raw <- run @Text [cmd|printf 'b\na\nc\n'|]
  sorted <- run @[Text] ([cmd|sort|] & withStdinText raw)
  -- sorted == ["a", "b", "c"]
  pure sorted

liveAndInteractiveExamples :: Sh (Value, Text)
liveAndInteractiveExamples = do
  -- Stream stdout and stderr live to the terminal (shorthand for run_ . inheritOutput):
  runLive [cmd|cabal test all|]

  -- Interactive TTY with inherited stdin/stdout/stderr and Ctrl-C delegation
  -- (shorthand for run_ . inheritStdio):
  runInteractive [cmd|git commit|]

  -- Filter CLI: inherit parent stdin while capturing decoded stdout:
  items <- run @Value ([cmd|jq .items|] & inheritStdin)

  -- Interactive picker: inherit stdin and stderr UI while capturing selected stdout:
  picked <- run @Text ([cmd|fzf|] & inheritStdin & inheritStderr)
  pure (items, picked)

scopingExample :: FilePath -> IO (Either ShellError Text)
scopingExample repoRoot =
  sh $
    withCwd repoRoot $
      withDefaultEnv "GIT_TERMINAL_PROMPT" "0" $
        withDefaultTimeout 30 $ do
          run_ [cmd|git fetch origin|]
          -- Runs in repoRoot/sub:
          subRev <- withCwd "sub" (run @Text [cmd|git rev-parse HEAD|])
          -- Back in repoRoot; per-command timeout overrides the default 30s:
          run_ ([cmd|git gc|] & withTimeout 300)
          pure subRev

orElseExample :: Sh Text
orElseExample = do
  ref <-
    run @Text [cmd|git describe --tags --exact-match|]
      `orElse` run @Text [cmd|git rev-parse --short HEAD|]
  pure ref

repoState :: (MonadShell m, MonadError e m, AsCmdError e) => m Text
repoState = earlyReturn $ do
  inRepo <- lift (check [cmd|git rev-parse --is-inside-work-tree|])
  unless inRepo (throwError "not-a-repo")
  clean <- lift (check [cmd|git diff --quiet|])
  when clean (throwError "clean")
  pure "dirty"

tempDirExample :: IO (Either ShellError Text)
tempDirExample =
  sh $ FS.withTempDir "hshell-scratch-" $ \tmpDir ->
    withCwd tmpDir $ do
      run_ [cmd|git init -q|]
      run @Text [cmd|git rev-parse --show-toplevel|]

-- Domain module (imports only Shell):
fetchHead :: (MonadShell m, MonadError MyErr m) => FilePath -> Text -> m Text
fetchHead repo branch =
  withCwd repo $ withDefaultEnv "GIT_TERMINAL_PROMPT" "0" $ do
    runWith_ MyCmdErr [cmd|git fetch --no-tags origin {branch}|]
    runWith @Text MyCmdErr [cmd|git rev-parse FETCH_HEAD|]

-- Main.hs (imports Shell.Process):
prodRunner :: Runner IO
prodRunner =
  composeMiddleware
    [ traceToStderr
    , envOverlayMiddleware [("LC_ALL", Just "C")]
    ]
    localProcessRunner

timingMiddleware :: Middleware IO
timingMiddleware next c = do
  t0 <- getMonotonicTimeNSec
  res <- next c
  t1 <- getMonotonicTimeNSec
  let ms = (t1 - t0) `div` 1000000
  TIO.hPutStrLn stderr ("[" <> Text.pack (show ms) <> "ms] " <> renderCmd c)
  pure res
