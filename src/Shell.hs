{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE UndecidableInstances #-}

-- | @mtl@-style, @xshell@-inspired subprocess and scripting library for Haskell.
--
-- Built around an @mtl@-style interface ('MonadShell', t'ShellT', classy
-- 'AsCmdError' \/ 'Shell.FS.AsFsError') on top of a pure t'Cmd' \/ 'Runner' \/
-- t'ShellScope' core, so it works out of the box for standalone scripts
-- ("Shell.Process"), @mtl@ \/ @ReaderT@ \/ @RIO@ applications, effect systems
-- (@effectful@, @eff@), and pure @State@ unit tests.
--
-- See "Shell.Tutorial" for a walkthrough and worked examples.
--
-- = Goals and Non-Goals
--
-- == Goals
--
-- * Represent commands as pure t'Cmd' values parsed at compile time by
--   @[cmd|...|]@ and executed directly via @execve@ without @\/bin\/sh -c@.
-- * Decode command stdout by return type ('FromResult'), failing on non-zero
--   exit codes by default unless the caller uses 'check', 'runMaybe', or
--   'ignoreStatus'.
-- * Scope working directories and command defaults lexically ('withCwd',
--   'withDefaultEnv', 'withDefaultTimeout', 'withSecretScope') without
--   mutating process-global state.
-- * Fit standalone scripts ("Shell.Process"), existing @mtl@ \/ @ReaderT@ \/
--   @RIO@ apps, effect systems (via t'ShellScope'), and pure @State@ tests
--   with composable 'Middleware's.
--
-- == Non-Goals
--
-- * Be a better bash: @hshell@ is a subprocess library for Haskell programs,
--   not an interactive shell or a Haskell reimplementation of POSIX coreutils
--   (@ls@, @grep@, @sed@, @awk@). Use normal Haskell code and external tools
--   together instead of mirroring Unix commands in a DSL.
-- * Shell syntax evaluation: @[cmd|...|]@ does not expand globs, pipes, or
--   redirections. Use "Shell.FS", 'withStdin', or invoke @\/bin\/sh -c@
--   explicitly when shell syntax is needed.
-- * Constant-space streaming: captured output is buffered in memory (bounded
--   by 'withMaxBytes', default 16 MiB) or inherited directly by the terminal
--   ('runLive', 'runInteractive', t'StdioConfig'). For streaming gigabyte
--   pipes, use @turtle@, @conduit@, or @streaming@.
-- * A closed scripting monad: "Shell" exposes 'MonadShell', t'ShellScope',
--   t'ShellEnv', and a thin t'ShellT' adapter instead of locking callers into
--   an @IO@-only monad.
module Shell (
  -- * Constructing commands
  QQ.cmd,
  mkCmd,
  mkCmdOs,
  (&),
  module Shell.Cmd,

  -- * Running commands
  run,
  run_,
  runLive,
  runInteractive,
  runMaybe,
  check,
  runWith,
  runWith_,
  runMaybeWith,
  checkWith,
  tryRun,
  tryRunMaybe,
  tryCheck,

  -- * Lexical scoping
  withCwd,
  withCwdOs,
  withCwdText,
  withDefaultEnv,
  withDefaultEnvOs,
  withDefaultEnvs,
  withDefaultUnsetEnv,
  withDefaultTimeout,
  withDefaultMaxBytes,
  withSecretScope,

  -- * Execution interface
  Runner,
  Middleware,
  composeMiddleware,
  mapCmdMiddleware,
  MonadShell (..),
  ShellScope (..),
  emptyShellScope,
  applyShellScope,
  pushScopeCmd,
  pushScopeCwd,
  ShellEnv (..),
  mkShellEnv,
  shellEnvCwd,
  shellEnvExec,
  shellEnvLocalCmd,
  shellEnvLocalCwd,
  ShellT (..),
  runShellT,
  withMiddleware,

  -- * Middlewares
  traceMiddleware,
  traceToStderr,
  envOverlayMiddleware,
  envOverlayOsMiddleware,

  -- * Control flow and resource cleanup
  firstSuccess,
  firstSuccessWith,
  orElse,
  earlyReturn,
  MonadThrow,
  MonadCatch,
  MonadMask,
  bracket,
  bracket_,
  finally,
  onException,

  -- * JSON lookup
  (?.),
  asText,
  asInt,
  asBool,
) where

import Control.Applicative ((<|>))
import Control.Monad.Catch (
  MonadCatch,
  MonadMask,
  MonadThrow,
  bracket,
  bracket_,
  finally,
  onException,
 )
import Control.Monad.Except (ExceptT (..), MonadError (..), catchError, mapExceptT, runExceptT, throwError)
import Control.Monad.IO.Class (MonadIO (..))
import Control.Monad.Reader (MonadReader (..), ReaderT (..), asks, mapReaderT)
import Control.Monad.State.Class (MonadState (..))
import Control.Monad.Trans.Class (MonadTrans (..))
import Data.Aeson (FromJSON (..), Value (..))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Types (parseMaybe)
import Data.Function ((&))
import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as TIO
import Shell.Cmd hiding (cmd)
import Shell.Cmd qualified as Cmd
import Shell.QQ qualified as QQ
import System.IO (stderr)

-- | Construct a t'Cmd' from a program name and argument list. Alias for 'Shell.Cmd.cmd'.
mkCmd :: Text -> [Text] -> Cmd
mkCmd = Cmd.cmd

-- | Construct a t'Cmd' from raw 'OsString' values. Alias for 'Shell.Cmd.cmdOs'.
mkCmdOs :: OsString -> [OsString] -> Cmd
mkCmdOs = Cmd.cmdOs

-- | Function that executes a t'Cmd' in monad @m@.
type Runner m = Cmd -> m (Either CmdError CmdOutput)

-- | Wrapper around a 'Runner', analogous to WAI middlewares.
type Middleware m = Runner m -> Runner m

-- | Compose middlewares from left to right (the first element runs outermost).
composeMiddleware :: [Middleware m] -> Middleware m
composeMiddleware = foldr (.) id

-- | Build a 'Middleware' that modifies each t'Cmd' before passing it to the next runner.
mapCmdMiddleware :: (Cmd -> Cmd) -> Middleware m
mapCmdMiddleware f next c = next (f c)

-- | Capability for running commands with lexical working-directory and default-option scoping.
--
-- Use t'ShellT' with a 'Runner', or implement this class on your own @ReaderT@ \/ @RIO@
-- monad by embedding t'ShellEnv'.
--
-- An outer @localCmd f1@ runs after an inner @localCmd f2@ (producing @f1 (f2 c)@).
-- Combinators such as 'withCwd', 'withDefaultEnv', and 'withDefaultTimeout' follow the
-- precedence @per-command > inner scope > outer scope@.
class (Monad m) => MonadShell m where
  -- | Execute a command under the active lexical scope.
  execCmd :: Cmd -> m (Either CmdError CmdOutput)
  -- | Apply a command modifier for the duration of an inner action.
  localCmd :: (Cmd -> Cmd) -> m a -> m a
  -- | Set or append a virtual working directory for the duration of an inner action.
  localCwd :: OsPath -> m a -> m a
  -- | Return the active virtual working directory, if any.
  currentCwd :: m (Maybe OsPath)

instance (MonadShell m) => MonadShell (ExceptT e m) where
  execCmd = lift . execCmd
  localCmd f = mapExceptT (localCmd f)
  localCwd dir = mapExceptT (localCwd dir)
  currentCwd = lift currentCwd

instance (MonadShell m) => MonadShell (ReaderT r m) where
  execCmd = lift . execCmd
  localCmd f = mapReaderT (localCmd f)
  localCwd dir = mapReaderT (localCwd dir)
  currentCwd = lift currentCwd

-- | Virtual working directory and command defaults carried by lexical scopes.
--
-- Can be stored in @Reader ShellScope@ in effect systems such as @effectful@ or @eff@,
-- or embedded inside t'ShellEnv'.
data ShellScope = ShellScope
  { shellScopeCwd :: Maybe OsPath
  , shellScopeMod :: Cmd -> Cmd
  }

-- | Empty t'ShellScope' with no virtual working directory and no default modifiers.
emptyShellScope :: ShellScope
emptyShellScope = ShellScope Nothing id

-- | Apply all defaults in a t'ShellScope' to a t'Cmd'.
applyShellScope :: ShellScope -> Cmd -> Cmd
applyShellScope = shellScopeMod

-- | Push a command modifier onto a t'ShellScope' (@per-command > inner > outer@).
pushScopeCmd :: (Cmd -> Cmd) -> ShellScope -> ShellScope
pushScopeCmd f s = s{shellScopeMod = shellScopeMod s . f}

-- | Push a relative or absolute working directory onto a t'ShellScope'.
-- Relative paths resolve against any enclosing directory; absolute paths replace it.
pushScopeCwd :: OsPath -> ShellScope -> ShellScope
pushScopeCwd dir s =
  let applyCwd c = c{cmdCwd = Just (maybe dir (combineOsPath dir) (cmdCwd c))}
   in ShellScope
        { shellScopeCwd = Just (maybe dir (`combineOsPath` dir) (shellScopeCwd s))
        , shellScopeMod = shellScopeMod s . applyCwd
        }

-- | Environment holding a 'Runner' and a t'ShellScope'.
--
-- Embed this in an application @ReaderT@ \/ @RIO@ environment to implement 'MonadShell'
-- without adding a t'ShellT' layer.
data ShellEnv m = ShellEnv
  { shellEnvRunner :: Runner m
  , shellEnvScope :: ShellScope
  }

-- | Create a t'ShellEnv' from a 'Runner' and 'emptyShellScope'.
mkShellEnv :: Runner m -> ShellEnv m
mkShellEnv runner = ShellEnv runner emptyShellScope

-- | Active virtual working directory in a t'ShellEnv'.
shellEnvCwd :: ShellEnv m -> Maybe OsPath
shellEnvCwd = shellScopeCwd . shellEnvScope

-- | Execute a t'Cmd' with a t'ShellEnv', applying its active t'ShellScope' first.
shellEnvExec :: ShellEnv m -> Cmd -> m (Either CmdError CmdOutput)
shellEnvExec e c = shellEnvRunner e (applyShellScope (shellEnvScope e) c)

-- | Update a t'ShellEnv' with a command modifier (for implementing 'localCmd').
shellEnvLocalCmd :: (Cmd -> Cmd) -> ShellEnv m -> ShellEnv m
shellEnvLocalCmd f e = e{shellEnvScope = pushScopeCmd f (shellEnvScope e)}

-- | Update a t'ShellEnv' with a virtual working directory (for implementing 'localCwd').
shellEnvLocalCwd :: OsPath -> ShellEnv m -> ShellEnv m
shellEnvLocalCwd dir e = e{shellEnvScope = pushScopeCwd dir (shellEnvScope e)}

-- | Reader transformer providing 'MonadShell' over any monad @m@ using a 'Runner'.
newtype ShellT m a = ShellT {unShellT :: ReaderT (ShellEnv m) m a}
  deriving newtype (Functor, Applicative, Monad, MonadIO, MonadThrow, MonadCatch, MonadMask)

instance MonadTrans ShellT where
  lift = ShellT . lift

instance (Monad m) => MonadShell (ShellT m) where
  execCmd c = ShellT (asks (`shellEnvExec` c) >>= lift)
  localCmd f (ShellT m) = ShellT (local (shellEnvLocalCmd f) m)
  localCwd dir (ShellT m) = ShellT (local (shellEnvLocalCwd dir) m)
  currentCwd = ShellT (asks shellEnvCwd)

instance (MonadError e m) => MonadError e (ShellT m) where
  throwError = lift . throwError
  catchError (ShellT (ReaderT f)) handler =
    ShellT (ReaderT $ \r -> catchError (f r) (\e -> runReaderT (unShellT (handler e)) r))

instance (MonadReader r m) => MonadReader r (ShellT m) where
  ask = lift ask
  local f (ShellT (ReaderT g)) = ShellT (ReaderT (local f . g))

instance (MonadState s m) => MonadState s (ShellT m) where
  get = lift get
  put = lift . put
  state = lift . state

-- | Run a t'ShellT' computation with the given 'Runner'.
runShellT :: Runner m -> ShellT m a -> m a
runShellT runner (ShellT m) = runReaderT m (mkShellEnv runner)

-- | Wrap the active 'Runner' with a 'Middleware' for the duration of a t'ShellT' block.
withMiddleware :: Middleware m -> ShellT m a -> ShellT m a
withMiddleware mw (ShellT (ReaderT f)) =
  ShellT (ReaderT (\e -> f e{shellEnvRunner = mw (shellEnvRunner e)}))

-- | Run an action with a virtual working directory from a 'FilePath'.
-- Does not mutate the process-global working directory. Nested relative paths
-- resolve against enclosing 'withCwd' scopes; absolute paths override them.
withCwd :: (MonadShell m) => FilePath -> m a -> m a
withCwd dir = withCwdOs (osFromText (Text.pack dir))

-- | Like 'withCwd', taking an 'OsPath'.
withCwdOs :: (MonadShell m) => OsPath -> m a -> m a
withCwdOs = localCwd

-- | Like 'withCwd', taking 'Text'.
withCwdText :: (MonadShell m) => Text -> m a -> m a
withCwdText dir = withCwdOs (osFromText dir)

-- | Set a default environment variable for commands in this block.
-- Inner scopes and per-command 'withEnv' \/ 'unsetEnv' take precedence.
withDefaultEnv :: (MonadShell m) => Text -> Text -> m a -> m a
withDefaultEnv k v = withDefaultEnvOs (osFromText k) (osFromText v)

-- | Like 'withDefaultEnv', taking 'OsString' key and value.
withDefaultEnvOs :: (MonadShell m) => OsString -> OsString -> m a -> m a
withDefaultEnvOs k v = localCmd (\c -> c{cmdEnv = (k, Just v) : cmdEnv c})

-- | Set multiple default environment variables for commands in this block.
withDefaultEnvs :: (MonadShell m) => [(Text, Text)] -> m a -> m a
withDefaultEnvs pairs =
  localCmd (\c -> c{cmdEnv = [(osFromText k, Just (osFromText v)) | (k, v) <- pairs] <> cmdEnv c})

-- | Unset an environment variable by default for commands in this block.
-- Inner scopes and per-command 'withEnv' can re-set it.
withDefaultUnsetEnv :: (MonadShell m) => Text -> m a -> m a
withDefaultUnsetEnv k = localCmd (\c -> c{cmdEnv = (osFromText k, Nothing) : cmdEnv c})

-- | Set a default timeout in seconds for commands in this block.
-- Inner scopes and per-command 'withTimeout' take precedence.
withDefaultTimeout :: (MonadShell m) => Int -> m a -> m a
withDefaultTimeout secs = localCmd (\c -> c{cmdTimeoutSeconds = cmdTimeoutSeconds c <|> Just secs})

-- | Set a default stdout\/stderr capture limit in bytes for commands in this block.
withDefaultMaxBytes :: (MonadShell m) => Int64 -> m a -> m a
withDefaultMaxBytes bytes = localCmd (\c -> c{cmdMaxOutputBytes = cmdMaxOutputBytes c <|> Just bytes})

-- | Apply 'secret' to every command executed in this block.
withSecretScope :: (MonadShell m) => m a -> m a
withSecretScope = localCmd secret

-- | Execute a command and decode its stdout via 'FromResult', requiring exit code 0
-- (unless 'ignoreStatus' is set). The result type @a@ is the first type parameter for
-- concise @TypeApplications@ (e.g. @run \@Text@).
run :: forall a e m. (MonadShell m, MonadError e m, AsCmdError e, FromResult a) => Cmd -> m a
run c = do
  raw <- execCmd c
  either (throwError . fromCmdError) pure (fromResult c raw)

-- | Execute a command, asserting exit code 0 and discarding stdout.
run_ :: (MonadShell m, MonadError e m, AsCmdError e) => Cmd -> m ()
run_ = run

-- | Execute a command with stdout and stderr inherited by the terminal, asserting exit code 0.
-- Shorthand for @run_ . 'inheritOutput'@.
runLive :: (MonadShell m, MonadError e m, AsCmdError e) => Cmd -> m ()
runLive = run_ . inheritOutput

-- | Execute an interactive TTY command with inherited stdin, stdout, stderr, and Ctrl-C delegation.
-- Shorthand for @run_ . 'inheritStdio'@.
runInteractive :: (MonadShell m, MonadError e m, AsCmdError e) => Cmd -> m ()
runInteractive = run_ . inheritStdio

-- | Execute a command and decode stdout as @Just a@ on exit code 0, or return @Nothing@
-- on non-zero exit. Spawn, timeout, and decode errors still raise 'CmdError'.
runMaybe :: forall a e m. (MonadShell m, MonadError e m, AsCmdError e, FromResult a) => Cmd -> m (Maybe a)
runMaybe c = do
  raw <- execCmd c
  either (throwError . fromCmdError) pure (maybeResult c raw)

-- | Execute a command and return 'True' on exit code 0 or 'False' on non-zero exit.
-- Spawn and timeout errors still raise 'CmdError'.
check :: (MonadShell m, MonadError e m, AsCmdError e) => Cmd -> m Bool
check c = do
  raw <- execCmd c
  either (throwError . fromCmdError) pure (checkResult raw)

-- | Like 'run', mapping 'CmdError' into a custom error type @e@.
runWith :: forall a e m. (MonadShell m, MonadError e m, FromResult a) => (CmdError -> e) -> Cmd -> m a
runWith mapErr c = do
  raw <- execCmd c
  either (throwError . mapErr) pure (fromResult c raw)

-- | Like 'run_', mapping 'CmdError' into a custom error type @e@.
runWith_ :: (MonadShell m, MonadError e m) => (CmdError -> e) -> Cmd -> m ()
runWith_ mapErr = runWith mapErr

-- | Like 'runMaybe', mapping 'CmdError' into a custom error type @e@.
runMaybeWith
  :: forall a e m
   . (MonadShell m, MonadError e m, FromResult a)
  => (CmdError -> e) -> Cmd -> m (Maybe a)
runMaybeWith mapErr c = do
  raw <- execCmd c
  either (throwError . mapErr) pure (maybeResult c raw)

-- | Like 'check', mapping 'CmdError' into a custom error type @e@.
checkWith :: (MonadShell m, MonadError e m) => (CmdError -> e) -> Cmd -> m Bool
checkWith mapErr c = do
  raw <- execCmd c
  either (throwError . mapErr) pure (checkResult raw)

-- | Execute a command and return @Either CmdError a@ without requiring 'MonadError'.
tryRun :: forall a m. (MonadShell m, FromResult a) => Cmd -> m (Either CmdError a)
tryRun c = fromResult c <$> execCmd c

-- | Like 'runMaybe', returning @Either CmdError (Maybe a)@ without requiring 'MonadError'.
tryRunMaybe :: forall a m. (MonadShell m, FromResult a) => Cmd -> m (Either CmdError (Maybe a))
tryRunMaybe c = maybeResult c <$> execCmd c

-- | Like 'check', returning @Either CmdError Bool@ without requiring 'MonadError'.
tryCheck :: (MonadShell m) => Cmd -> m (Either CmdError Bool)
tryCheck c = checkResult <$> execCmd c

-- ---------------------------------------------------------------------------
-- Control flow
-- ---------------------------------------------------------------------------

-- | Try actions from left to right and return the first 'Right'.
-- If all fail, returns every error in attempt order.
firstSuccess :: (Monad m) => [ExceptT e m a] -> ExceptT [e] m a
firstSuccess = go []
 where
  go errs [] = ExceptT (pure (Left (reverse errs)))
  go errs (m : ms) = do
    res <- lift (runExceptT m)
    case res of
      Right ok -> pure ok
      Left err -> go (err : errs) ms

-- | Like 'firstSuccess', combining the collected errors with the given function if all fail.
firstSuccessWith :: (Monad m) => ([e] -> e) -> [ExceptT e m a] -> ExceptT e m a
firstSuccessWith combine ms = ExceptT (either (Left . combine) Right <$> runExceptT (firstSuccess ms))

-- | Run the first action; if it fails in 'MonadError', run the second.
orElse :: (MonadError e m) => m a -> m a -> m a
orElse primary fallback = catchError primary (const fallback)

-- | Run an @ExceptT r m r@ block where @throwError x@ exits immediately with @x@.
earlyReturn :: (Monad m) => ExceptT r m r -> m r
earlyReturn m = either id id <$> runExceptT m

-- ---------------------------------------------------------------------------
-- JSON lookup
-- ---------------------------------------------------------------------------

-- | Look up a field inside an Aeson 'Object'.
--
-- > val ?. "state" >>= asText
(?.) :: Value -> Text -> Maybe Value
Object obj ?. k = KM.lookup (Key.fromText k) obj
_ ?. _ = Nothing

infixl 8 ?.

-- | Extract a 'Text' value from an Aeson 'Value'.
asText :: Value -> Maybe Text
asText (String t) = Just t
asText _ = Nothing

-- | Extract an 'Int' value from an Aeson 'Value'.
asInt :: Value -> Maybe Int
asInt = parseMaybe parseJSON

-- | Extract a 'Prelude.Bool' value from an Aeson 'Value'.
asBool :: Value -> Maybe Bool
asBool (Bool b) = Just b
asBool _ = Nothing

-- ---------------------------------------------------------------------------
-- Middlewares
-- ---------------------------------------------------------------------------

-- | Log @$ \<command\>@ via the given sink before running each command.
-- Respects 'secret' redaction through 'renderCmd'.
traceMiddleware :: (Text -> IO ()) -> Middleware IO
traceMiddleware sink next c = do
  sink ("$ " <> renderCmd c)
  next c

-- | Log each command to 'stderr' before running it (@set -x@).
traceToStderr :: Middleware IO
traceToStderr = traceMiddleware (TIO.hPutStrLn stderr)

-- | Prepend default environment changes to every command.
-- Per-command 'withEnv' and 'unsetEnv' take precedence.
envOverlayMiddleware :: [(Text, Maybe Text)] -> Middleware m
envOverlayMiddleware defaults =
  envOverlayOsMiddleware [(osFromText k, fmap osFromText mv) | (k, mv) <- defaults]

-- | Like 'envOverlayMiddleware', taking 'OsString' entries.
envOverlayOsMiddleware :: [(OsString, Maybe OsString)] -> Middleware m
envOverlayOsMiddleware defaults next c =
  next c{cmdEnv = defaults <> cmdEnv c}
