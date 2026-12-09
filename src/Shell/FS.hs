{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Virtual-@cwd@-aware filesystem helpers paired with 'Shell.withCwd'.
--
-- Because 'Shell.withCwd' never mutates the process-global working directory (for thread safety),
-- standard @System.Directory@ \/ @Data.ByteString@ calls with relative paths would resolve against
-- the process cwd instead of the active 'Shell.withCwd' block. Functions in this module resolve
-- relative paths against 'Shell.currentCwd' automatically while leaving absolute paths untouched.
--
-- Failures are captured as structured 'FsError' values instead of leaking uncaught 'IOException's;
-- use 'fsWith' to map them into your application error type or 'tryFs' inside @sh@ \/ @ShellT@.
module Shell.FS (
  -- * Structured errors & lifting
  FsError (..),
  formatFsError,
  fsWith,
  tryFs,

  -- * Virtual cwd path resolution
  resolvePath,
  resolvePathOs,

  -- * Existence queries (require only @MonadShellScope@ + @MonadIO@)
  pathExists,
  pathExistsOs,
  fileExists,
  fileExistsOs,
  dirExists,
  dirExistsOs,

  -- * File & directory operations (@MonadError FsError@)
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

import Control.Exception (IOException, try)
import Control.Monad.Except (ExceptT, MonadError (..), runExceptT)
import Control.Monad.IO.Class (MonadIO (..))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.List (sort)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Shell (MonadShellScope (..))
import Shell.Cmd (OsPath, combineOsPath, osFromText, osToText, osToTextLossy)
import System.Directory qualified as Dir
import System.FilePath (takeDirectory)

-- | Structured filesystem failure carrying the operation name, resolved target path, and detail.
data FsError = FsError
  { fsOp :: Text
  , fsPath :: OsPath
  , fsDetail :: Text
  }
  deriving stock (Eq, Show)

-- | Concise human-readable diagnostic for an 'FsError'.
formatFsError :: FsError -> Text
formatFsError err =
  fsOp err <> " " <> osToTextLossy (fsPath err) <> ": " <> fsDetail err

-- | Lift a 'Shell.FS' block (or single call) into any @MonadError e@ stack by mapping 'FsError'.
fsWith :: (MonadError e m) => (FsError -> e) -> ExceptT FsError m a -> m a
fsWith mapErr action = do
  res <- runExceptT action
  either (throwError . mapErr) pure res

-- | Execute a 'Shell.FS' block without requiring @MonadError FsError@, returning @Either FsError a@.
tryFs :: ExceptT FsError m a -> m (Either FsError a)
tryFs = runExceptT

-- | Resolve a 'FilePath' against the active 'Shell.withCwd' scope (absolute paths stay unchanged).
resolvePath :: (MonadShellScope m) => FilePath -> m OsPath
resolvePath = resolvePathOs . osFromText . Text.pack

-- | Resolve an 'OsPath' against the active 'Shell.withCwd' scope (absolute paths stay unchanged).
resolvePathOs :: (MonadShellScope m) => OsPath -> m OsPath
resolvePathOs p = do
  mBase <- currentCwd
  pure (maybe p (`combineOsPath` p) mBase)

-- | Check whether a file, directory, or symlink exists at the resolved path.
pathExists :: (MonadShellScope m, MonadIO m) => FilePath -> m Bool
pathExists = pathExistsOs . osFromText . Text.pack

pathExistsOs :: (MonadShellScope m, MonadIO m) => OsPath -> m Bool
pathExistsOs raw = do
  p <- resolvePathOs raw
  case osToText p of
    Left _ -> pure False
    Right fpTxt -> liftIO $ either (const False) id <$> try @IOException (Dir.doesPathExist (Text.unpack fpTxt))

-- | Check whether a regular file exists at the resolved path.
fileExists :: (MonadShellScope m, MonadIO m) => FilePath -> m Bool
fileExists = fileExistsOs . osFromText . Text.pack

fileExistsOs :: (MonadShellScope m, MonadIO m) => OsPath -> m Bool
fileExistsOs raw = do
  p <- resolvePathOs raw
  case osToText p of
    Left _ -> pure False
    Right fpTxt -> liftIO $ either (const False) id <$> try @IOException (Dir.doesFileExist (Text.unpack fpTxt))

-- | Check whether a directory exists at the resolved path.
dirExists :: (MonadShellScope m, MonadIO m) => FilePath -> m Bool
dirExists = dirExistsOs . osFromText . Text.pack

dirExistsOs :: (MonadShellScope m, MonadIO m) => OsPath -> m Bool
dirExistsOs raw = do
  p <- resolvePathOs raw
  case osToText p of
    Left _ -> pure False
    Right fpTxt -> liftIO $ either (const False) id <$> try @IOException (Dir.doesDirectoryExist (Text.unpack fpTxt))

-- | Read raw bytes from a file relative to the active 'Shell.withCwd' scope.
readBytes :: (MonadShellScope m, MonadIO m, MonadError FsError m) => FilePath -> m ByteString
readBytes = readBytesOs . osFromText . Text.pack

readBytesOs :: (MonadShellScope m, MonadIO m, MonadError FsError m) => OsPath -> m ByteString
readBytesOs raw = do
  (p, fp) <- resolveForIO "readBytes" raw
  runFsIO "readBytes" p (BS.readFile fp)

-- | Write raw bytes to a file relative to the active 'Shell.withCwd' scope,
-- creating missing parent directories automatically (matching @xshell::write_file@).
writeBytes :: (MonadShellScope m, MonadIO m, MonadError FsError m) => FilePath -> ByteString -> m ()
writeBytes = writeBytesOs . osFromText . Text.pack

writeBytesOs :: (MonadShellScope m, MonadIO m, MonadError FsError m) => OsPath -> ByteString -> m ()
writeBytesOs raw bytes = do
  (p, fp) <- resolveForIO "writeBytes" raw
  runFsIO "writeBytes" p $ do
    Dir.createDirectoryIfMissing True (takeDirectory fp)
    BS.writeFile fp bytes

-- | Read strictly UTF-8 encoded 'Text' from a file relative to the active 'Shell.withCwd' scope.
readText :: (MonadShellScope m, MonadIO m, MonadError FsError m) => FilePath -> m Text
readText = readTextOs . osFromText . Text.pack

readTextOs :: (MonadShellScope m, MonadIO m, MonadError FsError m) => OsPath -> m Text
readTextOs raw = do
  (p, fp) <- resolveForIO "readText" raw
  bytes <- runFsIO "readText" p (BS.readFile fp)
  case Text.decodeUtf8' bytes of
    Left err -> throwError (FsError "readText" p ("invalid UTF-8: " <> Text.pack (show err)))
    Right txt -> pure txt

-- | Write UTF-8 encoded 'Text' to a file relative to the active 'Shell.withCwd' scope,
-- creating missing parent directories automatically.
writeText :: (MonadShellScope m, MonadIO m, MonadError FsError m) => FilePath -> Text -> m ()
writeText = writeTextOs . osFromText . Text.pack

writeTextOs :: (MonadShellScope m, MonadIO m, MonadError FsError m) => OsPath -> Text -> m ()
writeTextOs raw txt = writeBytesOs raw (Text.encodeUtf8 txt)

-- | List direct entries of a directory (sorted) relative to the active 'Shell.withCwd' scope.
listDir :: (MonadShellScope m, MonadIO m, MonadError FsError m) => FilePath -> m [OsPath]
listDir = listDirOs . osFromText . Text.pack

listDirOs :: (MonadShellScope m, MonadIO m, MonadError FsError m) => OsPath -> m [OsPath]
listDirOs raw = do
  (p, fp) <- resolveForIO "listDir" raw
  entries <- runFsIO "listDir" p (sort <$> Dir.listDirectory fp)
  pure (map (osFromText . Text.pack) entries)

-- | Recursively create a directory (and any missing parents) relative to the active 'Shell.withCwd' scope.
createDir :: (MonadShellScope m, MonadIO m, MonadError FsError m) => FilePath -> m ()
createDir = createDirOs . osFromText . Text.pack

createDirOs :: (MonadShellScope m, MonadIO m, MonadError FsError m) => OsPath -> m ()
createDirOs raw = do
  (p, fp) <- resolveForIO "createDir" raw
  runFsIO "createDir" p (Dir.createDirectoryIfMissing True fp)

-- | Copy a file from @src@ to @dst@ (both resolved against 'Shell.withCwd'),
-- creating missing parent directories for @dst@.
copyFile :: (MonadShellScope m, MonadIO m, MonadError FsError m) => FilePath -> FilePath -> m ()
copyFile src dst = copyFileOs (osFromText (Text.pack src)) (osFromText (Text.pack dst))

copyFileOs :: (MonadShellScope m, MonadIO m, MonadError FsError m) => OsPath -> OsPath -> m ()
copyFileOs rawSrc rawDst = do
  (_, srcFp) <- resolveForIO "copyFile" rawSrc
  (dstP, dstFp) <- resolveForIO "copyFile" rawDst
  runFsIO "copyFile" dstP $ do
    Dir.createDirectoryIfMissing True (takeDirectory dstFp)
    Dir.copyFile srcFp dstFp

-- | Remove a file, symlink, or directory tree recursively relative to 'Shell.withCwd'.
-- Succeeds as a no-op if the path does not exist (matching @xshell::remove_path@).
removePath :: (MonadShellScope m, MonadIO m, MonadError FsError m) => FilePath -> m ()
removePath = removePathOs . osFromText . Text.pack

removePathOs :: (MonadShellScope m, MonadIO m, MonadError FsError m) => OsPath -> m ()
removePathOs raw = do
  (p, fp) <- resolveForIO "removePath" raw
  runFsIO "removePath" p (Dir.removePathForcibly fp)

resolveForIO :: (MonadShellScope m, MonadError FsError m) => Text -> OsPath -> m (OsPath, FilePath)
resolveForIO op raw = do
  p <- resolvePathOs raw
  case osToText p of
    Left err ->
      throwError (FsError op p ("cannot encode OsPath losslessly for System.Directory: " <> err))
    Right fpTxt ->
      pure (p, Text.unpack fpTxt)

runFsIO :: (MonadIO m, MonadError FsError m) => Text -> OsPath -> IO a -> m a
runFsIO op p action = do
  res <- liftIO (try @IOException action)
  either (throwError . FsError op p . Text.pack . show) pure res
