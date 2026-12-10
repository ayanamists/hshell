# Changelog

## 0.1.0.0

- Initial standalone release extracted from production automation tooling.
- Compile-time `[cmd|...|]` QuasiQuoter with multi-line templates, strict single-arg `{var}` vs explicit spread `{var...}`, and `{{` / `}}` literal brace escapes.
- Platform-native `OsString` / `OsPath` command representation (`os-string >= 2.0`) with lossless POSIX `FromResult OsPath`, `[OsPath]`, and `NullSeparated [OsPath]`.
- Monad-agnostic `MonadShell`, pure `ShellScope` + `ShellEnv` helpers (for `ReaderT`/`RIO` and effect systems like `effectful`/`eff`), `ShellT` (with `MonadThrow`/`MonadCatch`/`MonadMask`), WAI-style `Runner` / `Middleware`, and lexically scoped `withCwd` / `withDefaultEnv` / `withDefaultTimeout` / `withSecretScope`.
- Isolated `Shell.Process` backend with concurrent stdin streaming, orthogonal live/interactive `StdioConfig` (`runLive`, `runInteractive`, `inheritStdin`, `inheritStdout`, `inheritStderr`, `inheritOutput`, `inheritStdio`), process-group cleanup, `Sh` / `sh` / `shTrace`, and zero-stack-change `execIO` / `execIOWith` / `tryExecIO`.
- Virtual-`cwd`-aware `Shell.FS` helpers (including scoped `withTempDir` / `withTempDirOs`) with structured `FsError`.
- Progressive Haddock tutorial module (`Shell.Tutorial`).
