# hshell

Monad-agnostic, `xshell`-inspired Haskell subprocess and scripting glue.

> **New to `hshell`?** Read the full progressive walkthrough, best practices, and worked examples in [`Shell.Tutorial`](src/Shell/Tutorial.hs) (rendered on Hackage as `Shell.Tutorial`).

## Highlights

- **Pure data + compile-time `[cmd|...|]` QuasiQuoter**: tokenizes at compile time and invokes executables directly via `execve` (never `/bin/sh -c`). Supports multi-line templates, strict single-arg `{var}` (`ToArg`), explicit spread `{var...}` (`ToArgs` for `[a]`, `Maybe a`, `NonEmpty a` with zero overlapping instances), and `{{` / `}}` literal brace escapes.
- **Zero Monad hijacking**: the core `Cmd` / `FromResult` / `Runner` layer uses plain `Either CmdError a`. Plug into `mtl` (`ReaderT` / `ExceptT`), `effectful`, `RIO`, or pure in-memory `State` fakes for zero-IO unit tests.
- **Lexical scoping without global `chdir`**: `withCwd`, `withDefaultEnv`, `withDefaultTimeout`, and `withSecretScope` compose cleanly across nested blocks (`per-command > inner scope > outer scope`), resolving nested relative `withCwd` paths associatively.
- **Platform-native `OsPath` / `OsString`**: backed by `os-string >= 2.0` with lossless POSIX output decoding (`FromResult OsPath`, `[OsPath]`, `NullSeparated [OsPath]`) and fail-closed `System.Process` bridging.
- **Virtual-`cwd`-aware `Shell.FS`**: `readText`, `writeText`, `readBytes`, `writeBytes`, `listDir`, `createDir`, `copyFile`, `removePath`, `withTempDir`, and existence queries automatically follow active `withCwd` blocks and return structured `FsError` values.
- **Isolated local execution (`Shell.Process`)**: kept separate from `Shell` so application code cannot accidentally bypass custom observability or mock runners. Includes concurrent stdin/stdout/stderr piping, orthogonal live/interactive `StdioConfig` (`runLive`, `runInteractive`, `inheritStdin`/`inheritStdout`/`inheritStderr`/`inheritOutput`/`inheritStdio`), process-group timeout cleanup, `Sh` / `sh` / `shTrace`, and direct `MonadIO` helpers (`execIO`, `execIOWith`, `tryExecIO`).

## Usage

### 1. Standalone scripts (`sh`)

```haskell
{-# LANGUAGE OverloadedStrings, QuasiQuotes #-}

import Control.Monad (when)
import Shell
import Shell.FS qualified as FS
import Shell.Process (sh)

release :: FilePath -> Text -> IO (Either CmdError Text)
release repo tag = sh $ withCwd repo $ withDefaultTimeout 60 $ do
  run_ [cmd|git fetch --tags origin|]
  sha <- run @Text [cmd|git rev-parse --short HEAD|]
  hasLock <- FS.fileExists "yarn.lock"
  when hasLock $ run_ [cmd|yarn install --frozen-lockfile|]
  run_ [cmd|git tag -f {tag} {sha}|]
  pure sha
```

Use `shTrace` instead of `sh` for automatic `set -x` command tracing (respecting `secret` redaction).

### 2. Zero-stack-change adoption in an existing `ReaderT Config (ExceptT AppError IO)` app

```haskell
import Shell
import Shell.Process (execIOWith, execIOWith_)

type App = ReaderT Config (ExceptT AppError IO)

stageFiles :: FilePath -> [OsPath] -> App Text
stageFiles repo files = do
  execIOWith_ AppCmdErr ([cmd|git add -- {files...}|] & inDir repo)
  execIOWith @Text AppCmdErr ([cmd|git rev-parse HEAD|] & inDir repo)
```

### 3. Testable, middleware-driven services (import only `Shell`)

```haskell
import Shell

syncBranch :: (MonadShell m, MonadError MyErr m) => FilePath -> Text -> m Text
syncBranch repo branch =
  withCwd repo $ withDefaultEnv "GIT_TERMINAL_PROMPT" "0" $ do
    runWith_ MyCmdErr [cmd|git fetch --no-tags origin {branch}|]
    runWith @Text MyCmdErr [cmd|git rev-parse FETCH_HEAD|]
```

Supply `localProcessRunner` (with middlewares like `traceToStderr`), a custom observability runner, or a pure `State` fake at the application boundary via `runShellT`.

## Building & Testing

```bash
cabal build all
cabal test all --test-show-details=direct
```
