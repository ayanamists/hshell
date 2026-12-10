{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Local subprocess execution backed by @System.Process@.
--
-- Kept separate from "Shell" so application modules importing only "Shell" cannot
-- bypass middlewares or test fakes. Import this module in CLI scripts or at the
-- application entrypoint.
module Shell.Process (
  -- * Local runner
  localProcessRunner,

  -- * Running ShellT in any MonadIO
  runShell,
  runShellTrace,

  -- * Script entrypoints
  ShellError (..),
  formatShellError,
  Sh,
  sh,
  shTrace,
  shRun,
) where

import Control.Concurrent.Async (concurrently)
import Control.Exception (Exception (..), IOException, SomeException, catch, finally, onException, throwIO, try)
import Control.Monad (void, when)
import Control.Monad.Except (ExceptT, MonadError (..), runExceptT)
import Control.Monad.IO.Class (MonadIO (..))
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Short qualified as SBS
import Data.Char (toUpper)
import Data.Int (Int64)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Text.Encoding.Error (lenientDecode)
import Data.Type.Coercion (coerceWith)
import GHC.Foreign qualified as Foreign
import GHC.IO.Encoding (getForeignEncoding)
import Shell (Runner, ShellT, runShellT, traceToStderr, tryRun)
import Shell.Cmd (
  AsCmdError (..),
  Cmd (..),
  CmdError (..),
  CmdOutput (..),
  FromResult,
  OsString,
  StdioConfig (..),
  formatCmdError,
  osToText,
  renderCmd,
 )
import Shell.FS (AsFsError (..), FsError, formatFsError)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.Info qualified as Info
import System.IO (BufferMode (NoBuffering), Handle, hClose, hSetBinaryMode, hSetBuffering)
import System.IO.Error (isResourceVanishedError)
import System.OsPath qualified as OsPath
import System.OsString.Internal.Types (PosixString (..), coercionToPlatformTypes)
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

-- | Run a t'ShellT' block locally via 'localProcessRunner' inside any 'MonadIO'
-- monad without changing the surrounding monad stack.
--
-- All 'Shell.MonadShell' operations ('Shell.run', 'Shell.runWith', 'Shell.check',
-- 'Shell.withCwd', 'Shell.withDefaultEnv', and "Shell.FS") work inside the block,
-- while outer 'Control.Monad.Reader.MonadReader', 'MonadError', and
-- 'Control.Monad.State.Class.MonadState' constraints pass through automatically.
--
-- > stageFiles :: FilePath -> [OsPath] -> App Text
-- > stageFiles repo files = runShell $ withCwd repo $ do
-- >   runWith_ AppCmdErr [cmd|git add -- {files...}|]
-- >   runWith @Text AppCmdErr [cmd|git rev-parse HEAD|]
runShell :: (MonadIO m) => ShellT m a -> m a
runShell = runShellT (liftIO . localProcessRunner)

-- | Like 'runShell', printing each command (@$ ...@) to @stderr@ via 'traceToStderr'.
runShellTrace :: (MonadIO m) => ShellT m a -> m a
runShellTrace = runShellT (liftIO . traceToStderr localProcessRunner)

-- | Unified script error for 'Sh', embedding both subprocess failures ('CmdError')
-- and filesystem failures ('FsError').
--
-- Because 'ShellError' implements both 'AsCmdError' and 'AsFsError', commands
-- ('Shell.run', 'Shell.run_', 'Shell.check') and "Shell.FS" operations can be
-- mixed directly inside 'sh' and 'shTrace' without error-mapping boilerplate.
data ShellError
  = -- | Subprocess execution or decoding error.
    ShellCmdError CmdError
  | -- | Filesystem error from "Shell.FS".
    ShellFsError FsError
  deriving stock (Eq, Show)

-- | Format a t'ShellError' into a single-line message.
formatShellError :: ShellError -> Text
formatShellError (ShellCmdError err) = formatCmdError err
formatShellError (ShellFsError err) = formatFsError err

instance Exception ShellError where
  displayException = Text.unpack . formatShellError

instance AsCmdError ShellError where
  fromCmdError = ShellCmdError

instance AsFsError ShellError where
  fromFsError = ShellFsError

-- | Default scripting stack: short-circuits on t'ShellError' over @ShellT IO@.
-- Because this is a type alias, all 'Shell.MonadShell', 'Shell.MonadMask',
-- 'MonadError', "Shell.FS", and 'MonadIO' combinators work directly.
type Sh = ExceptT ShellError (ShellT IO)

-- | Run a 'Sh' script locally via 'localProcessRunner', returning @Left@ on the
-- first t'ShellError'. Shortcut for @runShell . runExceptT@.
--
-- > sh $ withCwd repo $ do
-- >   sha <- run @Text [cmd|git rev-parse --short HEAD|]
-- >   FS.writeText "dist/BUILD_REV" (sha <> "\n")
-- >   pure sha
sh :: Sh a -> IO (Either ShellError a)
sh = runShell . runExceptT

-- | Like 'sh', printing each command (@$ ...@) to @stderr@ via 'traceToStderr'.
-- Shortcut for @runShellTrace . runExceptT@.
shTrace :: Sh a -> IO (Either ShellError a)
shTrace = runShellTrace . runExceptT

-- | Execute a single t'Cmd' directly in any 'MonadIO' via 'localProcessRunner',
-- decoding stdout with 'FromResult'.
--
-- Convenient for GHCi and one-shot commands. For multi-command scripts,
-- 'Shell.withCwd' scoping, or automatic error short-circuiting, use 'sh' or
-- 'runShell' instead.
--
-- > shRun @Text [cmd|echo hello|]
shRun :: forall a m. (FromResult a, MonadIO m) => Cmd -> m (Either CmdError a)
shRun = liftIO . runShell . tryRun @a

-- | Local 'Runner' using @System.Process@.
--
-- Supports concurrent stdin\/stdout\/stderr piping, bounded capture, environment
-- deltas, optional timeouts with process-group cleanup, and t'StdioConfig' stream
-- inheritance. On POSIX, @cwd@ and @env@ round-trip losslessly through GHC's
-- filesystem encoding (even under @LC_ALL=C@); @prog@ and @args@ are checked
-- against GHC's active foreign encoding and fail closed with 'CmdSpawnError'
-- whenever @System.Process@ cannot represent them losslessly.
localProcessRunner :: Runner IO
localProcessRunner c = do
  let rendered = renderCmd c
  decoded <- runExceptT $ do
    prog <- encodeArgOsE (cmdProgram c)
    args <- traverse encodeArgOsE (cmdArgs c)
    dir <- traverse encodeFsOsE (cmdCwd c)
    envDeltas <-
      traverse
        (\(k, mv) -> (,) <$> encodeFsOsE k <*> traverse encodeFsOsE mv)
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

encodeFsOsE :: OsString -> ExceptT Text IO String
encodeFsOsE os = do
  res <- liftIO (encodeFsOs os)
  either throwError pure res

encodeArgOsE :: OsString -> ExceptT Text IO String
encodeArgOsE os = do
  res <- liftIO (encodeArgOs os)
  either throwError pure res

encodeFsOs :: OsString -> IO (Either Text String)
encodeFsOs os = case coercionToPlatformTypes of
  Right (_, co) ->
    let raw = SBS.fromShort (getPosixString (coerceWith co os))
     in if BS.elem 0 raw
          then pure (Left "contains NUL byte")
          else first (Text.pack . show) <$> try @SomeException (OsPath.decodeFS os)
  Left _ ->
    case osToText os of
      Left err -> pure (Left err)
      Right txt
        | Text.any (== '\0') txt -> pure (Left "contains NUL character")
        | otherwise -> pure (Right (Text.unpack txt))

encodeArgOs :: OsString -> IO (Either Text String)
encodeArgOs os = case coercionToPlatformTypes of
  Right (_, co) ->
    let raw = SBS.fromShort (getPosixString (coerceWith co os))
     in if BS.elem 0 raw
          then pure (Left "contains NUL byte")
          else case osToText os of
            Left err -> pure (Left err)
            Right txt -> do
              let s = Text.unpack txt
              enc <- getForeignEncoding
              roundTripped <- try @IOException (Foreign.withCString enc s BS.packCString)
              case roundTripped of
                Left ioErr -> pure (Left (Text.pack (show ioErr)))
                Right encoded
                  | encoded == raw -> pure (Right s)
                  | otherwise ->
                      pure
                        ( Left
                            ( "active foreign encoding ("
                                <> Text.pack (show enc)
                                <> ") cannot encode argument losslessly; set a UTF-8 locale such as LC_ALL=C.UTF-8"
                            )
                        )
  Left _ ->
    case osToText os of
      Left err -> pure (Left err)
      Right txt
        | Text.any (== '\0') txt -> pure (Left "contains NUL character")
        | otherwise -> pure (Right (Text.unpack txt))

resolveProcessEnv :: [(String, Maybe String)] -> IO (Maybe [(String, String)])
resolveProcessEnv [] = pure Nothing
resolveProcessEnv deltas = do
  let isWin = Info.os == "mingw32"
      normKey k = if isWin then map toUpper k else k
  base <- Map.fromList . map (\(k, v) -> (normKey k, (k, v))) <$> getEnvironment
  let apply acc (k, Just v) = Map.insert (normKey k) (k, v) acc
      apply acc (k, Nothing) = Map.delete (normKey k) acc
  pure (Just (Map.elems (foldl' apply base deltas)))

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
