{-# LANGUAGE OverloadedStrings #-}

-- | Standalone local subprocess 'Runner' built directly on @System.Process@.
--
-- Separated from 'Shell' intentionally so application code importing 'Shell' cannot
-- accidentally bypass custom observability or mock runners.
-- Import this module explicitly for standalone CLI scripts or direct local execution.
module Shell.Process (
  localProcessRunner,

  -- * Concise local multi-step script entrypoints
  Sh,
  sh,
  shTrace,

  -- * Direct MonadIO entrypoints (zero-stack-change adoption for existing IO apps)
  execIO,
  execIO_,
  execIOWith,
  execIOWith_,
  tryExecIO,
) where

import Control.Concurrent.Async (concurrently)
import Control.Exception (IOException, catch, finally, onException, throwIO, try)
import Control.Monad (void, when)
import Control.Monad.Except (ExceptT, MonadError (..), runExceptT)
import Control.Monad.IO.Class (MonadIO (..))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Int (Int64)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Text.Encoding.Error (lenientDecode)
import Shell (Runner, ShellT, runShellT, traceToStderr)
import Shell.Cmd (Cmd (..), CmdError (..), CmdOutput (..), FromResult (..), StdioConfig (..), osToText, renderCmd)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.IO (BufferMode (NoBuffering), Handle, hClose, hSetBinaryMode, hSetBuffering)
import System.IO.Error (isResourceVanishedError)
import System.Process (
  CreateProcess (..),
  StdStream (CreatePipe, Inherit),
  createProcess,
  interruptProcessGroupOf,
  proc,
  terminateProcess,
  waitForProcess,
 )
import System.Timeout (timeout)

-- | Convenient local scripting stack: short-circuits on 'CmdError' over a local 'ShellT' 'IO'.
-- Because this is a transparent type alias, all 'Shell.MonadShell', 'Shell.MonadMask',
-- 'MonadError', and 'MonadIO' combinators work directly without wrapping or unwrapping.
type Sh = ExceptT CmdError (ShellT IO)

-- | Execute a multi-step shell workflow locally via 'localProcessRunner', short-circuiting
-- on the first 'CmdError'. Composes naturally with 'Shell.withCwd', 'Shell.withDefaultEnv', etc.
--
-- @
-- sh $ withCwd repo $ do
--   sha <- run \@Text [cmd|git rev-parse --short HEAD|]
--   run_ [cmd|git status --short|]
--   pure sha
-- @
sh :: Sh a -> IO (Either CmdError a)
sh = runShellT localProcessRunner . runExceptT

-- | Like 'sh', additionally tracing every command (@$ ...@) to 'stderr' via 'traceToStderr'.
shTrace :: Sh a -> IO (Either CmdError a)
shTrace = runShellT (traceToStderr localProcessRunner) . runExceptT

-- | Execute a command directly via 'localProcessRunner' in any @MonadIO@ + @MonadError CmdError@ stack
-- without introducing 'Shell.ShellT' or a 'Shell.MonadShell' instance.
execIO :: forall a m. (MonadIO m, MonadError CmdError m, FromResult a) => Cmd -> m a
execIO c = do
  raw <- liftIO (localProcessRunner c)
  either throwError pure (fromResult c raw)

-- | Execute a command directly via 'localProcessRunner' for side effects (asserting exit 0).
execIO_ :: (MonadIO m, MonadError CmdError m) => Cmd -> m ()
execIO_ = execIO

-- | Execute a command directly via 'localProcessRunner' in an existing application stack
-- (e.g. @ReaderT Config (ExceptT AppError IO)@), mapping 'CmdError' into the domain error @e@
-- instead of throwing an untyped IO exception.
execIOWith :: forall a e m. (MonadIO m, MonadError e m, FromResult a) => (CmdError -> e) -> Cmd -> m a
execIOWith mapErr c = do
  raw <- liftIO (localProcessRunner c)
  either (throwError . mapErr) pure (fromResult c raw)

-- | Side-effect variant of 'execIOWith' (asserting exit 0 and mapping failures into @e@).
execIOWith_ :: (MonadIO m, MonadError e m) => (CmdError -> e) -> Cmd -> m ()
execIOWith_ mapErr = execIOWith mapErr

-- | Execute a command directly via 'localProcessRunner' in any 'MonadIO', returning @Either CmdError a@.
tryExecIO :: forall a m. (MonadIO m, FromResult a) => Cmd -> m (Either CmdError a)
tryExecIO c = fromResult c <$> liftIO (localProcessRunner c)

-- | Direct local subprocess 'Runner' using @System.Process@ with dedicated process groups,
-- async-exception-safe process-group cleanup, optional timeout enforcement, bounded stream
-- capture, and explicit environment delta patching.
--
-- Fails closed with 'CmdSpawnError' if an 'OsString' argument, program, cwd, or env entry
-- cannot be represented losslessly through @System.Process@'s @String@-based @CreateProcess@
-- (preventing silent truncation by GHC's @getForeignEncoding@).
localProcessRunner :: Runner IO
localProcessRunner c = do
  let rendered = renderCmd c
      decoded = do
        prog <- Text.unpack <$> osToText (cmdProgram c)
        args <- traverse (fmap Text.unpack . osToText) (cmdArgs c)
        dir <- traverse (fmap Text.unpack . osToText) (cmdCwd c)
        envDeltas <-
          traverse
            (\(k, mv) -> (,) <$> (Text.unpack <$> osToText k) <*> traverse (fmap Text.unpack . osToText) mv)
            (cmdEnv c)
        pure (prog, args, dir, envDeltas)
  case decoded of
    Left err ->
      pure (Left (CmdSpawnError rendered ("cannot encode OsString losslessly for System.Process: " <> err)))
    Right (prog, args, dir, envDeltas) -> do
      mergedEnv <- resolveProcessEnv envDeltas
      let cfg = cmdStdio c
          inheritIn = stdioInheritStdin cfg && isNothing (cmdStdin c)
          stdInSpec = if inheritIn then Inherit else CreatePipe
          stdOutSpec = if stdioInheritStdout cfg then Inherit else CreatePipe
          stdErrSpec = if stdioInheritStderr cfg then Inherit else CreatePipe
          useGroup = not inheritIn
          useDelegateCtlC = inheritIn
          baseSpec =
            (proc prog args)
              { cwd = dir
              , env = mergedEnv
              , std_in = stdInSpec
              , std_out = stdOutSpec
              , std_err = stdErrSpec
              , create_group = useGroup
              , delegate_ctlc = useDelegateCtlC
              }
          maxBytes = fromMaybe (16 * 1024 * 1024) (cmdMaxOutputBytes c)
      spawned <- try @IOException (createProcess baseSpec)
      case spawned of
        Left ioErr -> pure (Left (CmdSpawnError rendered (Text.pack (show ioErr))))
        Right (mIn, mOut, mErr, ph) -> do
          let closeMaybe Nothing = pure ()
              closeMaybe (Just h) = void (try @IOException (hClose h))
              cleanupHandles = do
                closeMaybe mIn
                closeMaybe mOut
                closeMaybe mErr
              killChild = do
                when useGroup (void (try @IOException (interruptProcessGroupOf ph)))
                void (try @IOException (terminateProcess ph))
                void (try @IOException (waitForProcess ph))
              ignoreBrokenPipe err
                | isResourceVanishedError err = pure ()
                | otherwise = throwIO err
              writeStdin = case (mIn, cmdStdin c) of
                (Nothing, _) -> pure ()
                (Just hIn, Nothing) -> void (try @IOException (hClose hIn))
                (Just hIn, Just bytes) -> do
                  hSetBinaryMode hIn True
                  hSetBuffering hIn NoBuffering
                  (BS.hPut hIn bytes `catch` ignoreBrokenPipe)
                    `finally` void (try @IOException (hClose hIn))
              readStream = maybe (pure BS.empty) (readBounded maxBytes)
              communicate = do
                (_, (outBytes, errBytes)) <-
                  concurrently
                    writeStdin
                    (concurrently (readStream mOut) (readStream mErr))
                exitCode <- waitForProcess ph
                pure (exitCode, outBytes, errBytes)
              runBounded = case cmdTimeoutSeconds c of
                Nothing -> Just <$> communicate
                Just secs -> timeout (max 1 secs * 1000000) communicate
          outcome <- (runBounded `onException` killChild) `finally` cleanupHandles
          case outcome of
            Nothing -> do
              killChild
              pure (Left (CmdTimeout rendered (fromMaybe 0 (cmdTimeoutSeconds c))))
            Just (ExitSuccess, outBytes, errBytes) ->
              pure (Right (CmdOutput 0 outBytes errBytes))
            Just (ExitFailure code, outBytes, errBytes)
              | cmdIgnoreStatus c ->
                  pure (Right (CmdOutput code outBytes errBytes))
              | otherwise ->
                  let outTxt = Text.decodeUtf8With lenientDecode outBytes
                      errTxt = Text.decodeUtf8With lenientDecode errBytes
                   in pure (Left (CmdFailed rendered code outTxt errTxt))

resolveProcessEnv :: [(String, Maybe String)] -> IO (Maybe [(String, String)])
resolveProcessEnv [] = pure Nothing
resolveProcessEnv deltas = do
  base <- Map.fromList <$> getEnvironment
  let apply acc (k, Just v) = Map.insert k v acc
      apply acc (k, Nothing) = Map.delete k acc
  pure (Just (Map.toList (foldl' apply base deltas)))

readBounded :: Int64 -> Handle -> IO ByteString
readBounded limit h = go 0 []
 where
  chunkSize = 32768 :: Int64
  go accLen chunks
    | accLen >= limit = pure (BS.concat (reverse chunks))
    | otherwise = do
        let toRead = fromIntegral (min (fromIntegral chunkSize) (limit - accLen))
        chunk <- BS.hGetSome h toRead
        if BS.null chunk
          then pure (BS.concat (reverse chunks))
          else go (accLen + fromIntegral (BS.length chunk)) (chunk : chunks)
