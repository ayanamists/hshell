{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Monad-agnostic, xshell-inspired Haskell subprocess glue library.
--
-- For a progressive walkthrough, recommended best practices, and complete
-- worked examples, see "Shell.Tutorial".
--
-- = Design
--
-- 1. __Commands are pure data__ ('Cmd'), constructed with @[cmd|...|]@ or 'Shell.Cmd.cmd'
--    and modified with pure functions ('inDir', 'withEnv', 'withTimeout', 'secret').
-- 2. __Zero Monad hijacking__: execution and lexical scoping depend only on 'MonadShell',
--    supplied via 'ShellT' or by embedding 'ShellEnv' in your own @ReaderT@ \/ @RIO@ stack.
-- 3. __Compile-time DWIM__: inputs expand via 'ToArg'\/'ToArgs', outputs decode via
--    return-type polymorphism ('FromResult': @()@, 'Text', @[Text]@, 'Bool', @Maybe a@,
--    'ByteString', 'Value', @Json a@).
-- 4. __Composable Middlewares__ (WAI-style @Runner m -> Runner m@) for tracing (@set -x@),
--    default environment overlays, structured observability, or pure in-memory test fakes.
--
-- = Middleware Example (@set -x@ tracing)
--
-- @
-- import Shell
-- import Shell.Process (localProcessRunner)
-- import Data.Function ((&))
--
-- myRunner :: Runner IO
-- myRunner = traceToStderr localProcessRunner
--
-- example :: IO (Either CmdError Text)
-- example = runShellT myRunner $ tryRun $
--   [cmd|git rev-parse --short HEAD|] & inDir "/path/to/repo"
-- -- Prints to stderr before executing:
-- --   $ git rev-parse --short HEAD
-- -- And when 'secret' is applied:
-- --   $ curl \<redacted\>
-- @
module Shell (
  -- * Pure command construction & modifiers
  module Shell.Cmd,
  mkCmd,
  mkCmdOs,
  (&),

  -- * Compile-time command QuasiQuoter
  QQ.cmd,

  -- * Monad-agnostic execution & scoping interface
  Runner,
  Middleware,
  composeMiddleware,
  mapCmdMiddleware,
  MonadShell (..),
  ShellEnv (..),
  mkShellEnv,
  shellEnvLocalCmd,
  shellEnvLocalCwd,
  ShellT (..),
  runShellT,
  withMiddleware,

  -- * Lexically scoped command defaults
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

  -- * DWIM execution entrypoints
  run,
  run_,
  runLive,
  runInteractive,
  runWith,
  runWith_,
  tryRun,

  -- * Structured control-flow & resource scoping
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

  -- * Lightweight Aeson JSON lookup
  (?.),
  asText,
  asInt,
  asBool,

  -- * Example middlewares
  traceMiddleware,
  traceToStderr,
  envOverlayMiddleware,
  envOverlayOsMiddleware,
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
import Control.Monad.Reader (ReaderT (..), asks, local, mapReaderT)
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

-- | Dynamic 'Cmd' constructor (non-QuasiQuoter alias for 'Shell.Cmd.cmd').
mkCmd :: Text -> [Text] -> Cmd
mkCmd = Cmd.cmd

-- | Dynamic platform-native 'OsString' 'Cmd' constructor (lossless on POSIX).
mkCmdOs :: OsString -> [OsString] -> Cmd
mkCmdOs = Cmd.cmdOs

-- | A concrete execution channel for pure 'Cmd' values.
type Runner m = Cmd -> m (Either CmdError CmdOutput)

-- | WAI-style composable wrapper around a 'Runner'.
type Middleware m = Runner m -> Runner m

-- | Compose middlewares left-to-right (outermost first).
composeMiddleware :: [Middleware m] -> Middleware m
composeMiddleware = foldr (.) id

-- | Lift a pure command transformation into a 'Middleware' (contramap on 'Runner').
mapCmdMiddleware :: (Cmd -> Cmd) -> Middleware m
mapCmdMiddleware f next c = next (f c)

-- | Minimal, Monad-agnostic execution and lexical scoping capability.
-- Implement this for your application Monad (e.g. @AppM@, reusing 'ShellEnv' helpers)
-- or use 'ShellT' with any 'Runner'.
--
-- Note on composition order: an outer @localCmd f1@ runs /after/ an inner @localCmd f2@
-- and per-command modifiers on @c@ (i.e. @f1 (f2 c)@). Prefer the provided default-setting
-- combinators ('withCwd', 'withDefaultEnv', 'withDefaultTimeout') which preserve the expected
-- precedence: @per-command > inner scope > outer scope@.
class (Monad m) => MonadShell m where
  execCmd :: Cmd -> m (Either CmdError CmdOutput)
  localCmd :: (Cmd -> Cmd) -> m a -> m a
  localCwd :: OsPath -> m a -> m a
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

-- | Pure environment carrying a 'Runner' and optional lexically scoped virtual working directory.
-- Embed this in your own @ReaderT AppEnv@ \/ @RIO AppEnv@ to implement 'MonadShell' without
-- stacking 'ShellT'.
data ShellEnv m = ShellEnv
  { shellEnvRunner :: Runner m
  , shellEnvCwd :: Maybe OsPath
  }

-- | Construct a fresh 'ShellEnv' from a 'Runner' with no virtual working directory override.
mkShellEnv :: Runner m -> ShellEnv m
mkShellEnv runner = ShellEnv runner Nothing

-- | Apply a pure command modifier inside a 'ShellEnv' (helper for implementing 'localCmd').
shellEnvLocalCmd :: (Cmd -> Cmd) -> ShellEnv m -> ShellEnv m
shellEnvLocalCmd f e = e{shellEnvRunner = mapCmdMiddleware f (shellEnvRunner e)}

-- | Push a relative or absolute virtual working directory onto a 'ShellEnv'
-- (helper for implementing 'localCwd' with associative relative-path resolution).
shellEnvLocalCwd :: OsPath -> ShellEnv m -> ShellEnv m
shellEnvLocalCwd dir e =
  let nextCwd = maybe dir (`combineOsPath` dir) (shellEnvCwd e)
      applyCwd c = c{cmdCwd = Just (maybe dir (combineOsPath dir) (cmdCwd c))}
   in e
        { shellEnvCwd = Just nextCwd
        , shellEnvRunner = mapCmdMiddleware applyCwd (shellEnvRunner e)
        }

-- | Lightweight adapter that supplies a 'Runner' and virtual lexical cwd to any 'MonadShell'
-- computation without forcing a custom effect stack on callers.
newtype ShellT m a = ShellT {unShellT :: ReaderT (ShellEnv m) m a}
  deriving newtype (Functor, Applicative, Monad, MonadIO, MonadThrow, MonadCatch, MonadMask)

instance MonadTrans ShellT where
  lift = ShellT . lift

instance (Monad m) => MonadShell (ShellT m) where
  execCmd c = ShellT $ do
    runner <- asks shellEnvRunner
    lift (runner c)
  localCmd f (ShellT m) = ShellT (local (shellEnvLocalCmd f) m)
  localCwd dir (ShellT m) = ShellT (local (shellEnvLocalCwd dir) m)
  currentCwd = ShellT (asks shellEnvCwd)

instance (MonadError e m) => MonadError e (ShellT m) where
  throwError = lift . throwError
  catchError (ShellT (ReaderT f)) handler =
    ShellT (ReaderT $ \r -> catchError (f r) (\e -> runReaderT (unShellT (handler e)) r))

-- | Run a 'ShellT' computation using the supplied 'Runner'.
runShellT :: Runner m -> ShellT m a -> m a
runShellT runner (ShellT m) = runReaderT m (mkShellEnv runner)

-- | Temporarily wrap the active 'Runner' with a 'Middleware' for the duration of a 'ShellT' block.
withMiddleware :: Middleware m -> ShellT m a -> ShellT m a
withMiddleware mw (ShellT (ReaderT f)) =
  ShellT (ReaderT (\e -> f e{shellEnvRunner = mw (shellEnvRunner e)}))

-- | Set a lexically scoped virtual working directory from a 'FilePath'.
-- Never mutates the process-global cwd; nested relative 'withCwd' and per-command relative
-- 'inDir' resolve against enclosing 'withCwd' scopes, while absolute paths override them.
withCwd :: (MonadShell m) => FilePath -> m a -> m a
withCwd dir = withCwdOs (osFromText (Text.pack dir))

-- | Set a lexically scoped virtual working directory from a lossless 'OsPath'.
withCwdOs :: (MonadShell m) => OsPath -> m a -> m a
withCwdOs = localCwd

-- | Set a lexically scoped virtual working directory from 'Text'.
withCwdText :: (MonadShell m) => Text -> m a -> m a
withCwdText dir = withCwdOs (osFromText dir)

-- | Prepend a lexically scoped default environment variable (inner scopes and per-command
-- 'withEnv' \/ 'unsetEnv' override it).
withDefaultEnv :: (MonadShell m) => Text -> Text -> m a -> m a
withDefaultEnv k v = withDefaultEnvOs (osFromText k) (osFromText v)

-- | Prepend a lexically scoped default platform-native 'OsString' environment variable.
withDefaultEnvOs :: (MonadShell m) => OsString -> OsString -> m a -> m a
withDefaultEnvOs k v = localCmd (\c -> c{cmdEnv = (k, Just v) : cmdEnv c})

-- | Prepend multiple lexically scoped default environment variables.
withDefaultEnvs :: (MonadShell m) => [(Text, Text)] -> m a -> m a
withDefaultEnvs pairs =
  localCmd (\c -> c{cmdEnv = [(osFromText k, Just (osFromText v)) | (k, v) <- pairs] <> cmdEnv c})

-- | Prepend a lexically scoped default environment variable removal (inner scopes and
-- per-command 'withEnv' can re-set it).
withDefaultUnsetEnv :: (MonadShell m) => Text -> m a -> m a
withDefaultUnsetEnv k = localCmd (\c -> c{cmdEnv = (osFromText k, Nothing) : cmdEnv c})

-- | Set a lexically scoped default timeout in seconds (inner scopes and per-command
-- 'withTimeout' take precedence).
withDefaultTimeout :: (MonadShell m) => Int -> m a -> m a
withDefaultTimeout secs = localCmd (\c -> c{cmdTimeoutSeconds = cmdTimeoutSeconds c <|> Just secs})

-- | Set a lexically scoped default stdout\/stderr capture cap in bytes.
withDefaultMaxBytes :: (MonadShell m) => Int64 -> m a -> m a
withDefaultMaxBytes bytes = localCmd (\c -> c{cmdMaxOutputBytes = cmdMaxOutputBytes c <|> Just bytes})

-- | Mark every command executed within this lexical block as 'secret' (redacting arguments in
-- 'renderCmd', traces, and error diagnostics).
withSecretScope :: (MonadShell m) => m a -> m a
withSecretScope = localCmd secret

-- | Execute a command and decode its outcome using return-type-polymorphic 'FromResult'.
-- Non-zero exit codes raise 'CmdError' unless the expected return type handles them
-- (e.g. 'Bool' or @Maybe a@) or 'ignoreStatus' is set.
-- Type parameter @a@ is listed first so @run \@Text@, @run \@Bool@, etc. work directly.
run :: forall a m. (MonadShell m, MonadError CmdError m, FromResult a) => Cmd -> m a
run c = do
  raw <- execCmd c
  either throwError pure (fromResult c raw)

-- | Execute a command solely for its side effect, asserting exit 0 and discarding stdout.
run_ :: (MonadShell m, MonadError CmdError m) => Cmd -> m ()
run_ = run

-- | Execute a command while streaming its stdout and stderr live to the terminal
-- (shorthand for @run_ . 'inheritOutput'@). Asserts exit 0.
runLive :: (MonadShell m, MonadError CmdError m) => Cmd -> m ()
runLive = run_ . inheritOutput

-- | Execute an interactive TTY command with inherited stdin, stdout, stderr, and
-- Ctrl-C delegation (shorthand for @run_ . 'inheritStdio'@). Asserts exit 0.
runInteractive :: (MonadShell m, MonadError CmdError m) => Cmd -> m ()
runInteractive = run_ . inheritStdio

-- | Execute a command in a Monad with a custom domain error type @e@.
runWith :: forall a e m. (MonadShell m, MonadError e m, FromResult a) => (CmdError -> e) -> Cmd -> m a
runWith mapErr c = do
  raw <- execCmd c
  either (throwError . mapErr) pure (fromResult c raw)

-- | Execute a command for side effects in a Monad with a custom domain error type @e@.
runWith_ :: (MonadShell m, MonadError e m) => (CmdError -> e) -> Cmd -> m ()
runWith_ mapErr = runWith mapErr

-- | Execute a command and return @Either CmdError a@ directly without requiring 'MonadError'.
tryRun :: forall a m. (MonadShell m, FromResult a) => Cmd -> m (Either CmdError a)
tryRun c = fromResult c <$> execCmd c

-- ---------------------------------------------------------------------------
-- Structured control-flow combinators
-- ---------------------------------------------------------------------------

-- | Try actions sequentially from left to right; short-circuit on the first 'Right'.
-- If all fail, returns all errors in attempt order (no 'Monoid' constraint required).
firstSuccess :: (Monad m) => [ExceptT e m a] -> ExceptT [e] m a
firstSuccess = go []
 where
  go errs [] = ExceptT (pure (Left (reverse errs)))
  go errs (m : ms) = do
    res <- lift (runExceptT m)
    case res of
      Right ok -> pure ok
      Left err -> go (err : errs) ms

-- | Like 'firstSuccess', combining all failure diagnostics with the given function if none succeed.
firstSuccessWith :: (Monad m) => ([e] -> e) -> [ExceptT e m a] -> ExceptT e m a
firstSuccessWith combine ms = ExceptT (either (Left . combine) Right <$> runExceptT (firstSuccess ms))

-- | Fallback operator: if the first action fails, run the second.
orElse :: (MonadError e m) => m a -> m a -> m a
orElse primary fallback = catchError primary (const fallback)

-- | Flat early-return block: @throwError value@ exits the block immediately with @value@.
earlyReturn :: (Monad m) => ExceptT r m r -> m r
earlyReturn m = either id id <$> runExceptT m

-- ---------------------------------------------------------------------------
-- Lightweight JSON field lookup
-- ---------------------------------------------------------------------------

-- | Look up a key inside an Aeson 'Object' without defining a throwaway DTO or pulling in lenses.
(?.) :: Value -> Text -> Maybe Value
Object obj ?. k = KM.lookup (Key.fromText k) obj
_ ?. _ = Nothing

infixl 8 ?.

asText :: Value -> Maybe Text
asText (String t) = Just t
asText _ = Nothing

asInt :: Value -> Maybe Int
asInt = parseMaybe parseJSON

asBool :: Value -> Maybe Bool
asBool (Bool b) = Just b
asBool _ = Nothing

-- ---------------------------------------------------------------------------
-- Built-in local IO runner & example middlewares
-- ---------------------------------------------------------------------------

-- | Example @set -x@ tracing middleware: logs @$ \<rendered command\>@ through the supplied
-- sink before running. Automatically respects 'secret' (prints @\<redacted\>@ for args).
traceMiddleware :: (Text -> IO ()) -> Middleware IO
traceMiddleware sink next c = do
  sink ("$ " <> renderCmd c)
  next c

-- | Ready-to-use @set -x@ middleware that prints commands to 'stderr'.
traceToStderr :: Middleware IO
traceToStderr = traceMiddleware (TIO.hPutStrLn stderr)

-- | Middleware that prepends default environment mutations (e.g. proxy or locale settings)
-- to every command while letting per-command 'withEnv' \/ 'unsetEnv' take precedence.
envOverlayMiddleware :: [(Text, Maybe Text)] -> Middleware m
envOverlayMiddleware defaults =
  envOverlayOsMiddleware [(osFromText k, fmap osFromText mv) | (k, mv) <- defaults]

-- | Like 'envOverlayMiddleware', accepting lossless platform-native 'OsString' entries.
envOverlayOsMiddleware :: [(OsString, Maybe OsString)] -> Middleware m
envOverlayOsMiddleware defaults next c =
  next c{cmdEnv = defaults <> cmdEnv c}
