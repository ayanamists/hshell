# Changelog

## 0.1.0.0

- Initial standalone release extracted from production automation tooling.
- Compile-time `[cmd|...|]` QuasiQuoter with multi-line templates, strict single-arg `{var}` vs explicit spread `{var...}`, and `{{` / `}}` literal brace escapes.
- Platform-native `OsString` / `OsPath` command representation (`os-string >= 2.0`) with lossless POSIX `FromResult OsPath`, `[OsPath]`, and `NullSeparated [OsPath]`.
- Monad-agnostic `MonadShell`, `MonadShellScope`, `ShellT`, WAI-style `Runner` / `Middleware`, and lexically scoped `withCwd` / `withDefaultEnv` / `withDefaultTimeout` / `withSecretScope`.
- Isolated `Shell.Process` backend with concurrent stdin streaming, process-group cleanup, `sh` / `shTrace`, and zero-stack-change `execIO` / `execIOWith` / `tryExecIO`.
- Virtual-`cwd`-aware `Shell.FS` helpers with structured `FsError`.
