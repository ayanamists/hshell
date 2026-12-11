{-# LANGUAGE CPP #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Filesystem operations that follow 'Shell.withCwd'.
--
-- Relative paths resolve against 'Shell.currentCwd' instead of the process-global
-- working directory; absolute paths stay unchanged. Fallible operations report
-- errors via 'AsFsError' (so they work directly inside "Shell.Process"'s
-- t'Shell.Process.Sh' stack as well as any custom error type implementing
-- 'AsFsError'), or can be handled locally with 'tryFs' or mapped explicitly
-- with 'fsWith'.
module Shell.FS (
  -- * Errors
  FsError (..),
  AsFsError (..),
  formatFsError,
  fsWith,
  tryFs,

  -- * Path resolution
  resolvePath,
  resolvePathOs,

  -- * Temporary directories
  withTempDir,
  withTempDirOs,

  -- * Existence queries
  pathExists,
  pathExistsOs,
  fileExists,
  fileExistsOs,
  dirExists,
  dirExistsOs,

  -- * Files and directories
  readBytes,
  readBytesOs,
  writeBytes,
  writeBytesOs,
  readText,
  readTextOs,
  writeText,
  writeTextOs,
  listDir,
  listDirOs,
  createDir,
  createDirOs,
  copyFile,
  copyFileOs,
  removePath,
  removePathOs,
) where

import Control.Exception (
  Exception (..),
  IOException,
  SomeAsyncException,
  SomeException,
  catch,
  throwIO,
  try,
 )
import Control.Monad (unless, void, when)
import Control.Monad.Catch (MonadMask, bracket)
import Control.Monad.Except (ExceptT, MonadError (..), runExceptT)
import Control.Monad.IO.Class (MonadIO (..))
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Short qualified as SBS
import Data.List (sort)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Type.Coercion (coerceWith)
import GHC.Clock (getMonotonicTimeNSec)
import Shell (MonadShell, currentCwd)
import Shell.Cmd (OsPath, combineOsPath, osFromText, osToText, osToTextLossy)
import System.Directory qualified as Dir
import System.FilePath (takeDirectory, (</>))
import System.IO.Error (isAlreadyExistsError)
import System.OsPath qualified as OsPath
import System.OsString.Internal.Types (PosixString (..), WindowsString (..), coercionToPlatformTypes)
#ifndef mingw32_HOST_OS
import System.Posix.Directory qualified as PosixDir
#endif

-- | Filesystem error carrying the operation name, resolved path, and detail message.
data FsError = FsError
  { fsOp :: Text
  , fsPath :: OsPath
  , fsDetail :: Text
  }
  deriving stock (Eq, Show)

-- | Format a t'FsError' into a human-readable diagnostic message.
formatFsError :: FsError -> Text
formatFsError err =
  fsOp err <> " " <> osToTextLossy (fsPath err) <> ": " <> fsDetail err

instance Exception FsError where
  displayException = Text.unpack . formatFsError

-- | Error types that can embed an t'FsError'.
--
-- Implemented by t'FsError' itself and by "Shell.Process"'s t'Shell.Process.ShellError'.
-- Implement this class for your application error type to call "Shell.FS" operations
-- directly without 'fsWith'.
class AsFsError e where
  -- | Lift an t'FsError' into @e@.
  fromFsError :: FsError -> e

instance AsFsError FsError where
  fromFsError = id

-- | Lift a "Shell.FS" action into any @MonadError e@ stack by mapping t'FsError'.
fsWith :: (MonadError e m) => (FsError -> e) -> ExceptT FsError m a -> m a
fsWith mapErr action = do
  res <- runExceptT action
  either (throwError . mapErr) pure res

-- | Run a "Shell.FS" action and return @Either FsError a@.
tryFs :: ExceptT FsError m a -> m (Either FsError a)
tryFs = runExceptT

-- | Resolve a 'FilePath' against the active 'Shell.withCwd' scope. Absolute paths stay unchanged.
resolvePath :: (MonadShell m) => FilePath -> m OsPath
resolvePath = resolvePathOs . osFromText . Text.pack

-- | Resolve an 'OsPath' against the active 'Shell.withCwd' scope. Absolute paths stay unchanged.
resolvePathOs :: (MonadShell m) => OsPath -> m OsPath
resolvePathOs p = do
  mBase <- currentCwd
  pure (maybe p (`combineOsPath` p) mBase)

-- | Create a private temporary directory under the system temp directory and remove it
-- recursively when the block exits (via normal return, 'ExceptT' failure, or async exception).
--
-- The returned path is always absolute. On POSIX, the directory is created with mode @0700@.
-- @prefix@ must be a single filename fragment (no path separators, @NUL@, or @.@\/@..@).
withTempDir :: (MonadIO m, MonadMask m) => String -> (FilePath -> m a) -> m a
withTempDir prefix =
  bracket
    (liftIO (createUniqueTempDir prefix))
    (\dir -> liftIO (void (try @IOException (Dir.removePathForcibly dir))))

-- | Like 'withTempDir', passing the created directory as an 'OsPath'.
withTempDirOs :: (MonadIO m, MonadMask m) => String -> (OsPath -> m a) -> m a
withTempDirOs prefix use =
  withTempDir prefix (\dir -> liftIO (OsPath.encodeFS dir) >>= use)

createUniqueTempDir :: String -> IO FilePath
createUniqueTempDir prefix = do
  when (invalidPrefix prefix) $
    ioError (userError ("withTempDir: prefix must be a single filename fragment without path separators: " <> show prefix))
  base <- Dir.getTemporaryDirectory >>= Dir.makeAbsolute
  seed <- getMonotonicTimeNSec
  go base seed (0 :: Int)
 where
  invalidPrefix p =
    p == "."
      || p == ".."
      || any (\ch -> ch == '/' || ch == '\\' || ch == '\0') p
  createPrivateDir path =
#ifdef mingw32_HOST_OS
    Dir.createDirectory path
#else
    PosixDir.createDirectory path 0o700
#endif
  go base seed attempt = do
    let candidate = base </> (prefix <> show seed <> "-" <> show attempt)
    res <- try @IOException (createPrivateDir candidate)
    case res of
      Right () -> pure candidate
      Left err
        | isAlreadyExistsError err && attempt < 1000 ->
            go base seed (attempt + 1)
        | otherwise ->
            throwIO err

-- | Return 'True' if a file or directory exists at the resolved path (following symlinks,
-- via @System.Directory.doesPathExist@). Returns 'False' for an empty path or dangling symlink.
pathExists :: (MonadShell m, MonadIO m) => FilePath -> m Bool
pathExists = pathExistsOs . osFromText . Text.pack

-- | Like 'pathExists', taking an 'OsPath'.
pathExistsOs :: (MonadShell m, MonadIO m) => OsPath -> m Bool
pathExistsOs raw
  | isEmptyOsPath raw = pure False
  | otherwise = do
      p <- resolvePathOs raw
      liftIO $ do
        eFp <- osPathToFilePathIO p
        case eFp of
          Left _ -> pure False
          Right fp -> either (const False) id <$> try @IOException (Dir.doesPathExist fp)

-- | Return 'True' if a non-directory file exists at the resolved path (via @System.Directory.doesFileExist@).
fileExists :: (MonadShell m, MonadIO m) => FilePath -> m Bool
fileExists = fileExistsOs . osFromText . Text.pack

-- | Like 'fileExists', taking an 'OsPath'.
fileExistsOs :: (MonadShell m, MonadIO m) => OsPath -> m Bool
fileExistsOs raw
  | isEmptyOsPath raw = pure False
  | otherwise = do
      p <- resolvePathOs raw
      liftIO $ do
        eFp <- osPathToFilePathIO p
        case eFp of
          Left _ -> pure False
          Right fp -> either (const False) id <$> try @IOException (Dir.doesFileExist fp)

-- | Return 'True' if a directory exists at the resolved path.
dirExists :: (MonadShell m, MonadIO m) => FilePath -> m Bool
dirExists = dirExistsOs . osFromText . Text.pack

-- | Like 'dirExists', taking an 'OsPath'.
dirExistsOs :: (MonadShell m, MonadIO m) => OsPath -> m Bool
dirExistsOs raw
  | isEmptyOsPath raw = pure False
  | otherwise = do
      p <- resolvePathOs raw
      liftIO $ do
        eFp <- osPathToFilePathIO p
        case eFp of
          Left _ -> pure False
          Right fp -> either (const False) id <$> try @IOException (Dir.doesDirectoryExist fp)

-- | Read raw bytes from a file resolved against 'Shell.withCwd'.
readBytes :: (MonadShell m, MonadIO m, MonadError e m, AsFsError e) => FilePath -> m ByteString
readBytes = readBytesOs . osFromText . Text.pack

-- | Like 'readBytes', taking an 'OsPath'.
readBytesOs :: (MonadShell m, MonadIO m, MonadError e m, AsFsError e) => OsPath -> m ByteString
readBytesOs raw = do
  (p, fp) <- resolveForIO "readBytes" raw
  runFsIO "readBytes" p (BS.readFile fp)

-- | Write raw bytes to a file resolved against 'Shell.withCwd', creating missing parent directories.
writeBytes :: (MonadShell m, MonadIO m, MonadError e m, AsFsError e) => FilePath -> ByteString -> m ()
writeBytes = writeBytesOs . osFromText . Text.pack

-- | Like 'writeBytes', taking an 'OsPath'.
writeBytesOs :: (MonadShell m, MonadIO m, MonadError e m, AsFsError e) => OsPath -> ByteString -> m ()
writeBytesOs raw bytes = do
  (p, fp) <- resolveForIO "writeBytes" raw
  runFsIO "writeBytes" p $ do
    Dir.createDirectoryIfMissing True (takeDirectory fp)
    BS.writeFile fp bytes

-- | Read strictly UTF-8 encoded 'Text' from a file resolved against 'Shell.withCwd'.
readText :: (MonadShell m, MonadIO m, MonadError e m, AsFsError e) => FilePath -> m Text
readText = readTextOs . osFromText . Text.pack

-- | Like 'readText', taking an 'OsPath'.
readTextOs :: (MonadShell m, MonadIO m, MonadError e m, AsFsError e) => OsPath -> m Text
readTextOs raw = do
  (p, fp) <- resolveForIO "readText" raw
  bytes <- runFsIO "readText" p (BS.readFile fp)
  case Text.decodeUtf8' bytes of
    Left err -> throwError (fromFsError (FsError "readText" p ("invalid UTF-8: " <> Text.pack (show err))))
    Right txt -> pure txt

-- | Write UTF-8 encoded 'Text' to a file resolved against 'Shell.withCwd', creating missing parent directories.
writeText :: (MonadShell m, MonadIO m, MonadError e m, AsFsError e) => FilePath -> Text -> m ()
writeText = writeTextOs . osFromText . Text.pack

-- | Like 'writeText', taking an 'OsPath'.
writeTextOs :: (MonadShell m, MonadIO m, MonadError e m, AsFsError e) => OsPath -> Text -> m ()
writeTextOs raw txt = do
  (p, fp) <- resolveForIO "writeText" raw
  runFsIO "writeText" p $ do
    Dir.createDirectoryIfMissing True (takeDirectory fp)
    BS.writeFile fp (Text.encodeUtf8 txt)

-- | List direct entry names (relative to the listed directory, sorted), resolved against 'Shell.withCwd'.
listDir :: (MonadShell m, MonadIO m, MonadError e m, AsFsError e) => FilePath -> m [OsPath]
listDir = listDirOs . osFromText . Text.pack

-- | Like 'listDir', taking an 'OsPath'.
listDirOs :: (MonadShell m, MonadIO m, MonadError e m, AsFsError e) => OsPath -> m [OsPath]
listDirOs raw = do
  (p, fp) <- resolveForIO "listDir" raw
  entries <- runFsIO "listDir" p (Dir.listDirectory fp)
  osEntries <- runFsIO "listDir" p (traverse OsPath.encodeFS entries)
  pure (sort osEntries)

-- | Create a directory and any missing parent directories, resolved against 'Shell.withCwd'.
createDir :: (MonadShell m, MonadIO m, MonadError e m, AsFsError e) => FilePath -> m ()
createDir = createDirOs . osFromText . Text.pack

-- | Like 'createDir', taking an 'OsPath'.
createDirOs :: (MonadShell m, MonadIO m, MonadError e m, AsFsError e) => OsPath -> m ()
createDirOs raw = do
  (p, fp) <- resolveForIO "createDir" raw
  runFsIO "createDir" p (Dir.createDirectoryIfMissing True fp)

-- | Copy a file from @src@ to @dst@ (both resolved against 'Shell.withCwd'),
-- creating missing parent directories for @dst@.
copyFile :: (MonadShell m, MonadIO m, MonadError e m, AsFsError e) => FilePath -> FilePath -> m ()
copyFile src dst = copyFileOs (osFromText (Text.pack src)) (osFromText (Text.pack dst))

-- | Like 'copyFile', taking 'OsPath' arguments.
copyFileOs :: (MonadShell m, MonadIO m, MonadError e m, AsFsError e) => OsPath -> OsPath -> m ()
copyFileOs rawSrc rawDst = do
  (srcP, srcFp) <- resolveForIO "copyFile" rawSrc
  (dstP, dstFp) <- resolveForIO "copyFile" rawDst
  srcExists <- liftIO (either (const False) id <$> try @IOException (Dir.doesPathExist srcFp))
  unless srcExists $
    throwError (fromFsError (FsError "copyFile" srcP "source path does not exist"))
  runFsIO "copyFile" dstP $ do
    Dir.createDirectoryIfMissing True (takeDirectory dstFp)
    Dir.copyFile srcFp dstFp

-- | Recursively remove a file, symlink, or directory resolved against 'Shell.withCwd'.
-- Succeeds without error if the path does not exist. Rejects an empty path with t'FsError'.
removePath :: (MonadShell m, MonadIO m, MonadError e m, AsFsError e) => FilePath -> m ()
removePath = removePathOs . osFromText . Text.pack

-- | Like 'removePath', taking an 'OsPath'.
removePathOs :: (MonadShell m, MonadIO m, MonadError e m, AsFsError e) => OsPath -> m ()
removePathOs raw = do
  (p, fp) <- resolveForIO "removePath" raw
  runFsIO "removePath" p (Dir.removePathForcibly fp)

isEmptyOsPath :: OsPath -> Bool
isEmptyOsPath p = case coercionToPlatformTypes of
  Right (_, co) -> SBS.null (getPosixString (coerceWith co p))
  Left (_, co) -> SBS.null (getWindowsString (coerceWith co p))

trySync :: IO a -> IO (Either SomeException a)
trySync action =
  (Right <$> action) `catch` \e ->
    case fromException e of
      Just (_ :: SomeAsyncException) -> throwIO e
      Nothing -> pure (Left e)

resolveForIO :: (MonadShell m, MonadIO m, MonadError e m, AsFsError e) => Text -> OsPath -> m (OsPath, FilePath)
resolveForIO op raw
  | isEmptyOsPath raw =
      throwError (fromFsError (FsError op raw "empty path"))
  | otherwise = do
      p <- resolvePathOs raw
      eFp <- liftIO (osPathToFilePathIO p)
      case eFp of
        Left err ->
          throwError (fromFsError (FsError op p ("cannot encode OsPath losslessly for System.Directory: " <> err)))
        Right fp ->
          pure (p, fp)

osPathToFilePathIO :: OsPath -> IO (Either Text FilePath)
osPathToFilePathIO p = case coercionToPlatformTypes of
  Right (_, co) ->
    let raw = SBS.fromShort (getPosixString (coerceWith co p))
     in if BS.elem 0 raw
          then pure (Left "path contains NUL byte")
          else first (Text.pack . show) <$> trySync (OsPath.decodeFS p)
  Left _ ->
    case osToText p of
      Left err -> pure (Left err)
      Right fpTxt
        | Text.any (== '\0') fpTxt -> pure (Left "path contains NUL character")
        | otherwise -> pure (Right (Text.unpack fpTxt))

runFsIO :: (MonadIO m, MonadError e m, AsFsError e) => Text -> OsPath -> IO a -> m a
runFsIO op p action = do
  res <- liftIO (try @IOException action)
  either (throwError . fromFsError . FsError op p . Text.pack . show) pure res
