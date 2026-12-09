{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Monad-agnostic, xshell-inspired Haskell subprocess glue library.
--
-- = Design
--
-- 1. __Commands are pure data__ ('Cmd'), constructed with @[cmd|...|]@ or 'Shell.Cmd.cmd'
--    and modified with pure functions ('inDir', 'withEnv', 'withTimeout', 'secret').
-- 2. __Zero Monad hijacking__: execution depends only on the single-method 'MonadShell'
--    interface (equivalent to @Runner m = Cmd -> m (Either CmdError CmdOutput)@).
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

  -- * Monad-agnostic execution interface
  Runner,
  Middleware,
  composeMiddleware,
  mapCmdMiddleware,
  MonadShell (..),
  MonadShellScope (..),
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
  runWith,
  runWith_,
  tryRun,

  -- * Structured control-flow combinators
  firstSuccess,
  firstSuccessWith,
  orElse,
  earlyReturn,
  Managed (..),
  managed,
  runManaged,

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
import Control.Exception (bracket)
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

-- | Minimal, single-method execution capability.
-- Implement this for your application Monad (e.g. @AppM@) or use 'ShellT' with any 'Runner'.
class (Monad m) => MonadShell m where
  execCmd :: Cmd -> m (Either CmdError CmdOutput)

instance (MonadShell m) => MonadShell (ExceptT e m) where
  execCmd = lift . execCmd

instance (MonadShell m) => MonadShell (ReaderT r m) where
  execCmd = lift . execCmd

-- | Lexical command-scoping capability for 'MonadShell' stacks.
-- Kept separate from 'MonadShell' so minimal custom Monads only need to implement 'execCmd'.
--
-- Note on composition order: an outer @localCmd f1@ runs /after/ an inner @localCmd f2@
-- and per-command modifiers on @c@ (i.e. @f1 (f2 c)@). Prefer the provided default-setting
-- combinators ('withCwd', 'withDefaultEnv', 'withDefaultTimeout') which preserve the expected
-- precedence: @per-command > inner scope > outer scope@.
class (MonadShell m) => MonadShellScope m where
  localCmd :: (Cmd -> Cmd) -> m a -> m a
  localCwd :: OsPath -> m a -> m a
  currentCwd :: m (Maybe OsPath)

instance (MonadShellScope m) => MonadShellScope (ExceptT e m) where
  localCmd f = mapExceptT (localCmd f)
  localCwd dir = mapExceptT (localCwd dir)
  currentCwd = lift currentCwd

instance (MonadShellScope m) => MonadShellScope (ReaderT r m) where
  localCmd f = mapReaderT (localCmd f)
  localCwd dir = mapReaderT (localCwd dir)
  currentCwd = lift currentCwd

data ShellEnv m = ShellEnv
  { shellEnvRunner :: Runner m
  , shellEnvCwd :: Maybe OsPath
  }

-- | Lightweight adapter that supplies a 'Runner' and virtual lexical cwd to any 'MonadShell'
-- computation without forcing a custom effect stack on callers.
newtype ShellT m a = ShellT {unShellT :: ReaderT (ShellEnv m) m a}
  deriving newtype (Functor, Applicative, Monad, MonadIO)

instance MonadTrans ShellT where
  lift = ShellT . lift

instance (Monad m) => MonadShell (ShellT m) where
  execCmd c = ShellT $ do
    runner <- asks shellEnvRunner
    lift (runner c)

instance (Monad m) => MonadShellScope (ShellT m) where
  localCmd f (ShellT m) =
    ShellT (local (\e -> e{shellEnvRunner = mapCmdMiddleware f (shellEnvRunner e)}) m)
  localCwd dir (ShellT m) =
    ShellT $
      local
        ( \e ->
            let nextCwd = maybe dir (`combineOsPath` dir) (shellEnvCwd e)
                applyCwd c = c{cmdCwd = Just (maybe dir (combineOsPath dir) (cmdCwd c))}
             in e
                  { shellEnvCwd = Just nextCwd
                  , shellEnvRunner = mapCmdMiddleware applyCwd (shellEnvRunner e)
                  }
        )
        m
  currentCwd = ShellT (asks shellEnvCwd)

instance (MonadError e m) => MonadError e (ShellT m) where
  throwError = lift . throwError
  catchError (ShellT (ReaderT f)) handler =
    ShellT (ReaderT $ \r -> catchError (f r) (\e -> runReaderT (unShellT (handler e)) r))

-- | Run a 'ShellT' computation using the supplied 'Runner'.
runShellT :: Runner m -> ShellT m a -> m a
runShellT runner (ShellT m) = runReaderT m (ShellEnv runner Nothing)

-- | Temporarily wrap the active 'Runner' with a 'Middleware' for the duration of a 'ShellT' block.
withMiddleware :: Middleware m -> ShellT m a -> ShellT m a
withMiddleware mw (ShellT (ReaderT f)) =
  ShellT (ReaderT (\e -> f e{shellEnvRunner = mw (shellEnvRunner e)}))

-- | Set a lexically scoped virtual working directory from a 'FilePath'.
-- Never mutates the process-global cwd; nested relative 'withCwd' and per-command relative
-- 'inDir' resolve against enclosing 'withCwd' scopes, while absolute paths override them.
withCwd :: (MonadShellScope m) => FilePath -> m a -> m a
withCwd dir = withCwdOs (osFromText (Text.pack dir))

-- | Set a lexically scoped virtual working directory from a lossless 'OsPath'.
withCwdOs :: (MonadShellScope m) => OsPath -> m a -> m a
withCwdOs = localCwd

-- | Set a lexically scoped virtual working directory from 'Text'.
withCwdText :: (MonadShellScope m) => Text -> m a -> m a
withCwdText dir = withCwdOs (osFromText dir)

-- | Prepend a lexically scoped default environment variable (inner scopes and per-command
-- 'withEnv' \/ 'unsetEnv' override it).
withDefaultEnv :: (MonadShellScope m) => Text -> Text -> m a -> m a
withDefaultEnv k v = withDefaultEnvOs (osFromText k) (osFromText v)

-- | Prepend a lexically scoped default platform-native 'OsString' environment variable.
withDefaultEnvOs :: (MonadShellScope m) => OsString -> OsString -> m a -> m a
withDefaultEnvOs k v = localCmd (\c -> c{cmdEnv = (k, Just v) : cmdEnv c})

-- | Prepend multiple lexically scoped default environment variables.
withDefaultEnvs :: (MonadShellScope m) => [(Text, Text)] -> m a -> m a
withDefaultEnvs pairs =
  localCmd (\c -> c{cmdEnv = [(osFromText k, Just (osFromText v)) | (k, v) <- pairs] <> cmdEnv c})

-- | Prepend a lexically scoped default environment variable removal (inner scopes and
-- per-command 'withEnv' can re-set it).
withDefaultUnsetEnv :: (MonadShellScope m) => Text -> m a -> m a
withDefaultUnsetEnv k = localCmd (\c -> c{cmdEnv = (osFromText k, Nothing) : cmdEnv c})

-- | Set a lexically scoped default timeout in seconds (inner scopes and per-command
-- 'withTimeout' take precedence).
withDefaultTimeout :: (MonadShellScope m) => Int -> m a -> m a
withDefaultTimeout secs = localCmd (\c -> c{cmdTimeoutSeconds = cmdTimeoutSeconds c <|> Just secs})

-- | Set a lexically scoped default stdout\/stderr capture cap in bytes.
withDefaultMaxBytes :: (MonadShellScope m) => Int64 -> m a -> m a
withDefaultMaxBytes bytes = localCmd (\c -> c{cmdMaxOutputBytes = cmdMaxOutputBytes c <|> Just bytes})

-- | Mark every command executed within this lexical block as 'secret' (redacting arguments in
-- 'renderCmd', traces, and error diagnostics).
withSecretScope :: (MonadShellScope m) => m a -> m a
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

-- | Flat, RAII-style resource scoping in 'IO'. Desugars sequential @do@ bindings into
-- nested async-exception-safe 'bracket' calls released in strict LIFO order.
newtype Managed a = Managed {withManaged :: forall r. (a -> IO r) -> IO r}

instance Functor Managed where
  fmap f (Managed k) = Managed (\use -> k (use . f))

instance Applicative Managed where
  pure x = Managed ($ x)
  Managed kf <*> Managed ka = Managed (\use -> kf (\f -> ka (use . f)))

instance Monad Managed where
  Managed k >>= f = Managed (\use -> k (\a -> withManaged (f a) use))

instance MonadIO Managed where
  liftIO io = Managed (io >>=)

-- | Acquire a resource whose cleanup runs automatically when the enclosing 'runManaged' exits.
managed :: IO a -> (a -> IO ()) -> Managed a
managed acquire release = Managed (bracket acquire release)

-- | Execute a 'Managed' scope, releasing all acquired resources in reverse acquisition order.
runManaged :: Managed a -> IO a
runManaged (Managed k) = k pure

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
