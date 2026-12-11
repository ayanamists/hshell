{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Pure command representation, argument and result typeclasses, and template
-- lexer. Has no 'IO' or Template Haskell dependencies.
module Shell.Cmd (
  -- * OS strings and paths
  OsString,
  OsPath,
  osFromText,
  osFromRawBytes,
  osToText,
  osToTextLossy,
  combineOsPath,

  -- * Commands
  StdioConfig (..),
  defaultStdioConfig,
  Cmd (..),
  cmd,
  cmdOs,
  cmdProgramLossy,
  cmdArgsLossy,
  cmdEnvLossy,

  -- * Command modifiers
  inDir,
  inDirOs,
  inDirText,
  withEnv,
  withEnvOs,
  withEnvs,
  withEnvsOs,
  unsetEnv,
  unsetEnvOs,
  withStdin,
  withStdinText,
  withTimeout,
  withMaxBytes,
  secret,
  ignoreStatus,
  captureStdio,
  inheritStdin,
  inheritStdout,
  inheritStderr,
  inheritOutput,
  inheritStdio,
  prependArgs,
  prependArgsOs,
  appendArgs,
  appendArgsOs,
  renderCmd,
  shellQuoteArg,

  -- * Argument conversion
  ToArg (..),
  ToArgs (..),

  -- * Results and errors
  CmdOutput (..),
  CmdError (..),
  AsCmdError (..),
  formatCmdError,
  Json (..),
  LossyText (..),
  NullSeparated (..),
  FromResult (..),
  checkResult,
  maybeResult,
  stripSingleTrailingNewline,

  -- * Template lexer
  TemplatePart (..),
  TemplateToken (..),
  LexError (..),
  lexTemplate,
) where

import Control.Exception (Exception (..))
import Data.Aeson (FromJSON, Value, eitherDecodeStrict')
import Data.Bifunctor (bimap, first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Short qualified as SBS
import Data.Char (isAlphaNum, isAsciiLower, isAsciiUpper, isSpace)
import Data.Int (Int64)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Text.Encoding.Error (lenientDecode)
import Data.Type.Coercion (coerceWith, sym)
import System.IO (utf16le, utf8)
import System.OsString (OsString)
import System.OsString qualified as OsString
import System.OsString.Internal.Types (
  PosixString (..),
  WindowsString (..),
  coercionToPlatformTypes,
 )

-- | Platform-native filesystem path (alias for 'OsString').
type OsPath = OsString

-- | Encode 'Text' into an 'OsString' (UTF-8 on POSIX, UTF-16LE on Windows).
osFromText :: Text -> OsString
osFromText t = case coercionToPlatformTypes of
  Right (_, co) -> coerceWith (sym co) (PosixString (SBS.toShort (Text.encodeUtf8 t)))
  Left (_, co) -> coerceWith (sym co) (WindowsString (SBS.toShort (Text.encodeUtf16LE t)))

-- | Wrap raw bytes into an 'OsString'.
-- Lossless on POSIX; leniently UTF-8 decoded into UTF-16LE on Windows.
osFromRawBytes :: ByteString -> OsString
osFromRawBytes bs = case coercionToPlatformTypes of
  Right (_, co) -> coerceWith (sym co) (PosixString (SBS.toShort bs))
  Left _ -> osFromText (Text.decodeUtf8With lenientDecode bs)

-- | Strictly decode an 'OsString' into 'Text'.
osToText :: OsString -> Either Text Text
osToText os = case coercionToPlatformTypes of
  Right (_, co) ->
    let raw = SBS.fromShort (getPosixString (coerceWith co os))
     in first (Text.pack . show) (Text.decodeUtf8' raw)
  Left _ ->
    bimap (Text.pack . show) Text.pack (OsString.decodeWith utf8 utf16le os)

-- | Lossily decode an 'OsString' into 'Text', replacing invalid sequences with @U+FFFD@.
osToTextLossy :: OsString -> Text
osToTextLossy os = case coercionToPlatformTypes of
  Right (_, co) ->
    Text.decodeUtf8With lenientDecode (SBS.fromShort (getPosixString (coerceWith co os)))
  Left (_, co) ->
    Text.decodeUtf16LEWith lenientDecode (SBS.fromShort (getWindowsString (coerceWith co os)))

-- | Join a base 'OsPath' with a relative or absolute child 'OsPath'.
--
-- * An empty child returns the base.
-- * An empty base or an absolute child returns the child.
-- * On Windows, a rooted child without a drive (e.g. @\\logs@) inherits any drive
--   prefix from the base (e.g. @D:\\repo@ + @\\logs@ -> @D:\\logs@), drive-relative
--   children (e.g. @D:logs@) override the base, and a bare drive base (@D:@) joins
--   without inserting a backslash (@D:@ + @logs@ -> @D:logs@).
-- * Otherwise joins them with the platform path separator without duplicating trailing separators.
combineOsPath :: OsPath -> OsPath -> OsPath
combineOsPath outer inner = case coercionToPlatformTypes of
  Right (_, co) ->
    let bOuter = SBS.fromShort (getPosixString (coerceWith co outer))
        bInner = SBS.fromShort (getPosixString (coerceWith co inner))
        combined
          | BS.null bInner = bOuter
          | BS.null bOuter || BS.isPrefixOf "/" bInner = bInner
          | BS.isSuffixOf "/" bOuter = bOuter <> bInner
          | otherwise = bOuter <> "/" <> bInner
     in coerceWith (sym co) (PosixString (SBS.toShort combined))
  Left (_, co) ->
    let bOuter = SBS.fromShort (getWindowsString (coerceWith co outer))
        bInner = SBS.fromShort (getWindowsString (coerceWith co inner))
        sep = BS.pack [0x5c, 0x00]
        slash = BS.pack [0x2f, 0x00]
        isAsciiLetter w = (w >= 0x41 && w <= 0x5a) || (w >= 0x61 && w <= 0x7a)
        hasDrivePrefix bs =
          BS.length bs >= 4
            && BS.index bs 1 == 0
            && isAsciiLetter (BS.index bs 0)
            && BS.index bs 2 == 0x3a
            && BS.index bs 3 == 0
        isSepAt bs idx =
          BS.length bs >= idx + 2
            && ( (BS.index bs idx == 0x5c && BS.index bs (idx + 1) == 0)
                  || (BS.index bs idx == 0x2f && BS.index bs (idx + 1) == 0)
               )
        isUnc bs = isSepAt bs 0 && isSepAt bs 2
        isRooted bs = isSepAt bs 0 && not (isUnc bs)
        hasTrailingSep bs = BS.isSuffixOf sep bs || BS.isSuffixOf slash bs
        isBareDrive bs = hasDrivePrefix bs && BS.length bs == 4
        combined
          | BS.null bInner = bOuter
          | BS.null bOuter || isUnc bInner || hasDrivePrefix bInner = bInner
          | isRooted bInner =
              if hasDrivePrefix bOuter
                then BS.take 4 bOuter <> bInner
                else bInner
          | hasTrailingSep bOuter || isBareDrive bOuter = bOuter <> bInner
          | otherwise = bOuter <> sep <> bInner
     in coerceWith (sym co) (WindowsString (SBS.toShort combined))

-- | Standard I\/O wiring for local subprocess execution.
-- Defaults to 'defaultStdioConfig' (all streams piped\/captured).
data StdioConfig = StdioConfig
  { stdioInheritStdin :: Bool
  -- ^ Inherit parent stdin unless 'cmdStdin' supplies explicit bytes.
  , stdioInheritStdout :: Bool
  -- ^ Inherit parent stdout instead of capturing it into 'outStdout'.
  , stdioInheritStderr :: Bool
  -- ^ Inherit parent stderr instead of capturing it into 'outStderr'.
  }
  deriving stock (Eq, Show)

-- | Default t'StdioConfig': pipe stdin (EOF or 'cmdStdin') and capture stdout and stderr.
defaultStdioConfig :: StdioConfig
defaultStdioConfig = StdioConfig False False False

-- | Pure description of an external command invocation.
-- Commands are executed directly without invoking @\/bin\/sh -c@ (via
-- @System.Process.proc@); program names and arguments are stored as 'OsString' values.
data Cmd = Cmd
  { cmdProgram :: OsString
  , cmdArgs :: [OsString]
  , cmdCwd :: Maybe OsPath
  , cmdEnv :: [(OsString, Maybe OsString)]
  -- ^ Ordered environment mutations: @Just v@ sets a variable, @Nothing@ unsets it.
  , cmdStdin :: Maybe ByteString
  , cmdTimeoutSeconds :: Maybe Int
  , cmdMaxOutputBytes :: Maybe Int64
  , cmdSecret :: Bool
  -- ^ When 'True', 'renderCmd' and errors redact all arguments.
  , cmdIgnoreStatus :: Bool
  -- ^ When 'True', non-zero exit codes return 'Right' t'CmdOutput' instead of 'CmdFailed'.
  , cmdStdio :: StdioConfig
  -- ^ Standard I\/O wiring (defaults to 'defaultStdioConfig').
  }
  deriving stock (Eq, Show)

-- | Construct a t'Cmd' from 'Text' with default settings.
cmd :: Text -> [Text] -> Cmd
cmd prog args = cmdOs (osFromText prog) (map osFromText args)

-- | Construct a t'Cmd' from raw 'OsString' values.
cmdOs :: OsString -> [OsString] -> Cmd
cmdOs prog args =
  Cmd
    { cmdProgram = prog
    , cmdArgs = args
    , cmdCwd = Nothing
    , cmdEnv = []
    , cmdStdin = Nothing
    , cmdTimeoutSeconds = Nothing
    , cmdMaxOutputBytes = Nothing
    , cmdSecret = False
    , cmdIgnoreStatus = False
    , cmdStdio = defaultStdioConfig
    }

-- | Lossy 'Text' view of 'cmdProgram'.
cmdProgramLossy :: Cmd -> Text
cmdProgramLossy = osToTextLossy . cmdProgram

-- | Lossy 'Text' view of 'cmdArgs'.
cmdArgsLossy :: Cmd -> [Text]
cmdArgsLossy = map osToTextLossy . cmdArgs

-- | Lossy 'Text' view of 'cmdEnv'.
cmdEnvLossy :: Cmd -> [(Text, Maybe Text)]
cmdEnvLossy = map (\(k, mv) -> (osToTextLossy k, fmap osToTextLossy mv)) . cmdEnv

-- | Set the working directory from a 'FilePath'.
inDir :: FilePath -> Cmd -> Cmd
inDir dir = inDirOs (osFromText (Text.pack dir))

-- | Set the working directory from an 'OsPath'.
inDirOs :: OsPath -> Cmd -> Cmd
inDirOs dir c = c{cmdCwd = Just dir}

-- | Set the working directory from 'Text'.
inDirText :: Text -> Cmd -> Cmd
inDirText dir = inDirOs (osFromText dir)

-- | Set or override one environment variable.
withEnv :: Text -> Text -> Cmd -> Cmd
withEnv k v = withEnvOs (osFromText k) (osFromText v)

-- | Set or override one 'OsString' environment variable.
withEnvOs :: OsString -> OsString -> Cmd -> Cmd
withEnvOs k v c = c{cmdEnv = cmdEnv c <> [(k, Just v)]}

-- | Set multiple environment variables.
withEnvs :: [(Text, Text)] -> Cmd -> Cmd
withEnvs pairs = withEnvsOs [(osFromText k, osFromText v) | (k, v) <- pairs]

-- | Set multiple 'OsString' environment variables.
withEnvsOs :: [(OsString, OsString)] -> Cmd -> Cmd
withEnvsOs pairs c = c{cmdEnv = cmdEnv c <> [(k, Just v) | (k, v) <- pairs]}

-- | Unset an environment variable in the child's environment.
unsetEnv :: Text -> Cmd -> Cmd
unsetEnv = unsetEnvOs . osFromText

-- | Unset an 'OsString' environment variable in the child's environment.
unsetEnvOs :: OsString -> Cmd -> Cmd
unsetEnvOs k c = c{cmdEnv = cmdEnv c <> [(k, Nothing)]}

-- | Pass raw bytes on standard input.
withStdin :: ByteString -> Cmd -> Cmd
withStdin bytes c = c{cmdStdin = Just bytes}

-- | Pass UTF-8 encoded 'Text' on standard input.
withStdinText :: Text -> Cmd -> Cmd
withStdinText txt = withStdin (Text.encodeUtf8 txt)

-- | Set a timeout in seconds.
withTimeout :: Int -> Cmd -> Cmd
withTimeout secs c = c{cmdTimeoutSeconds = Just secs}

-- | Cap captured stdout and stderr bytes per stream (default 16 MiB).
--
-- Output beyond this cap is drained to EOF without blocking the child process
-- and truncated to the captured prefix. Non-positive values clamp to 0 bytes.
withMaxBytes :: Int64 -> Cmd -> Cmd
withMaxBytes bytes c = c{cmdMaxOutputBytes = Just bytes}

-- | Redact all arguments in 'renderCmd', traces, and 'CmdError' command rendering.
--
-- Note: this does not redact derived 'Show' output on t'Cmd' or any secret data
-- the child process itself echoes to stdout\/stderr. Pass credentials via
-- 'withStdinText' when the target program supports it.
secret :: Cmd -> Cmd
secret c = c{cmdSecret = True}

-- | Return non-zero exit codes as 'Right' t'CmdOutput' instead of failing with 'CmdFailed'.
ignoreStatus :: Cmd -> Cmd
ignoreStatus c = c{cmdIgnoreStatus = True}

-- | Reset standard I\/O wiring to 'defaultStdioConfig' (pipe stdin, capture stdout and stderr).
captureStdio :: Cmd -> Cmd
captureStdio c = c{cmdStdio = defaultStdioConfig}

-- | Inherit parent stdin (unless 'withStdin' is set). Composes with 'inheritStdout' and 'inheritStderr'.
inheritStdin :: Cmd -> Cmd
inheritStdin c = c{cmdStdio = (cmdStdio c){stdioInheritStdin = True}}

-- | Inherit parent stdout instead of capturing it into 'outStdout'.
inheritStdout :: Cmd -> Cmd
inheritStdout c = c{cmdStdio = (cmdStdio c){stdioInheritStdout = True}}

-- | Inherit parent stderr instead of capturing it into 'outStderr'.
inheritStderr :: Cmd -> Cmd
inheritStderr c = c{cmdStdio = (cmdStdio c){stdioInheritStderr = True}}

-- | Inherit both stdout and stderr (preserving terminal colors and progress bars).
inheritOutput :: Cmd -> Cmd
inheritOutput c = c{cmdStdio = (cmdStdio c){stdioInheritStdout = True, stdioInheritStderr = True}}

-- | Inherit stdin (unless 'withStdin' is set), stdout, and stderr for interactive TTY commands.
inheritStdio :: Cmd -> Cmd
inheritStdio c = c{cmdStdio = StdioConfig True True True}

-- | Prepend arguments before 'cmdArgs'.
prependArgs :: [Text] -> Cmd -> Cmd
prependArgs prefix = prependArgsOs (map osFromText prefix)

-- | Prepend 'OsString' arguments before 'cmdArgs'.
prependArgsOs :: [OsString] -> Cmd -> Cmd
prependArgsOs prefix c = c{cmdArgs = prefix <> cmdArgs c}

-- | Append arguments after 'cmdArgs'.
appendArgs :: [Text] -> Cmd -> Cmd
appendArgs suffix = appendArgsOs (map osFromText suffix)

-- | Append 'OsString' arguments after 'cmdArgs'.
appendArgsOs :: [OsString] -> Cmd -> Cmd
appendArgsOs suffix c = c{cmdArgs = cmdArgs c <> suffix}

-- | Format a t'Cmd' for logs, tracing, or error messages.
-- When 'cmdSecret' is 'True', arguments are replaced with @\<redacted\>@.
renderCmd :: Cmd -> Text
renderCmd c
  | cmdSecret c =
      if null (cmdArgs c)
        then shellQuoteArg (cmdProgramLossy c)
        else shellQuoteArg (cmdProgramLossy c) <> " <redacted>"
  | otherwise = Text.unwords (map shellQuoteArg (cmdProgramLossy c : cmdArgsLossy c))

-- | Quote a single argument for POSIX-style display.
shellQuoteArg :: Text -> Text
shellQuoteArg t
  | Text.null t = "''"
  | Text.all isSafeBareChar t = t
  | otherwise = "'" <> Text.replace "'" "'\\''" t <> "'"
 where
  isSafeBareChar ch =
    isAlphaNum ch || ch `elem` ("-_./:@=+," :: String)

-- | Conversion to a single argument for @{var}@ interpolation in @[cmd|...|]@.
-- Lists and 'Maybe' intentionally do not implement 'ToArg'; use 'ToArgs' with @{var...}@ instead.
class ToArg a where
  toArg :: a -> OsString

instance ToArg OsString where
  toArg = id

instance ToArg Text where
  toArg = osFromText

instance ToArg String where
  toArg = osFromText . Text.pack

instance ToArg Int where
  toArg = osFromText . Text.pack . show

instance ToArg Integer where
  toArg = osFromText . Text.pack . show

instance ToArg Word where
  toArg = osFromText . Text.pack . show

-- | Conversion to zero or more arguments for unquoted @{var...}@ tokens in @[cmd|...|]@.
-- Implemented for @[a]@, @Maybe a@, and @NonEmpty a@.
class ToArgs a where
  toArgs :: a -> [OsString]

instance (ToArg a) => ToArgs (Maybe a) where
  toArgs = maybe [] (pure . toArg)

instance (ToArg a) => ToArgs [a] where
  toArgs = map toArg

instance (ToArg a) => ToArgs (NonEmpty a) where
  toArgs = map toArg . NE.toList

-- | Captured exit code, stdout, and stderr of a completed subprocess.
data CmdOutput = CmdOutput
  { outExitCode :: Int
  , outStdout :: ByteString
  , outStderr :: ByteString
  }
  deriving stock (Eq, Show)

-- | Failure returned when executing or decoding a command.
data CmdError
  = -- | Subprocess failed to start (rendered command, reason).
    CmdSpawnError Text Text
  | -- | Subprocess exceeded its timeout (rendered command, timeout seconds).
    CmdTimeout Text Int
  | -- | Subprocess exited non-zero (rendered command, exit code, stdout, stderr).
    CmdFailed Text Int Text Text
  | -- | Subprocess exited 0, but stdout failed UTF-8 or JSON decoding (rendered command, reason).
    CmdDecodeError Text Text
  deriving stock (Eq, Show)

-- | Format a 'CmdError' into a human-readable diagnostic message.
formatCmdError :: CmdError -> Text
formatCmdError (CmdSpawnError rendered reason) =
  rendered <> " failed to run: " <> reason
formatCmdError (CmdTimeout rendered secs) =
  rendered <> " timed out after " <> Text.pack (show secs) <> "s"
formatCmdError (CmdFailed rendered code outTxt errTxt) =
  let detail = Text.strip (if Text.null (Text.strip errTxt) then outTxt else errTxt)
      base = rendered <> " exited " <> Text.pack (show code)
   in if Text.null detail then base else base <> ": " <> Text.take 2000 detail
formatCmdError (CmdDecodeError rendered reason) =
  rendered <> " output decode error: " <> reason

instance Exception CmdError where
  displayException = Text.unpack . formatCmdError

-- | Error types that can embed a 'CmdError'.
--
-- Implemented by 'CmdError' itself and by "Shell.Process"'s t'Shell.Process.ShellError'.
-- Implement this class for your application error type to use 'Shell.run', 'Shell.run_',
-- 'Shell.check', and 'Shell.runMaybe' directly without 'Shell.runWith'.
class AsCmdError e where
  -- | Lift a 'CmdError' into @e@.
  fromCmdError :: CmdError -> e

instance AsCmdError CmdError where
  fromCmdError = id

-- | Wrapper for decoding stdout into any 'FromJSON' type.
newtype Json a = Json {unJson :: a}
  deriving stock (Eq, Show, Functor)

-- | Wrapper for lenient UTF-8 decoding (replaces invalid sequences with @U+FFFD@).
newtype LossyText = LossyText {unLossyText :: Text}
  deriving stock (Eq, Show)

-- | Wrapper for NUL-delimited (@\\0@) stdout lists such as @git ls-files -z@ or @find -print0@.
newtype NullSeparated a = NullSeparated {unNullSeparated :: a}
  deriving stock (Eq, Show, Functor)

-- | Return-type-polymorphic decoder for command stdout.
--
-- All instances require exit code 0 (unless 'ignoreStatus' is set). For expected
-- non-zero exits, use 'checkResult' or 'maybeResult' (e.g. @check@ \/ @runMaybe@ in "Shell").
--
-- * @()@: require exit 0, discard stdout.
-- * 'Text': strict UTF-8, stripping at most one trailing @\\r\\n@ or @\\n@.
-- * @[Text]@: strict UTF-8, split into lines (stripping trailing @\\r@ per line).
-- * 'OsString' \/ 'OsPath': strip at most one trailing @\\r\\n@ or @\\n@ without UTF-8 loss on POSIX.
-- * @[OsString]@ \/ @[OsPath]@: split stdout into lines without UTF-8 loss on POSIX.
-- * @NullSeparated [OsPath]@: split stdout on @\\0@ bytes without UTF-8 loss on POSIX.
-- * 'ByteString': raw stdout bytes.
-- * 'Value' \/ @Json a@: strict JSON decode of stdout.
class FromResult a where
  fromResult :: Cmd -> Either CmdError CmdOutput -> Either CmdError a

-- Enforce exit-code 0 for runners that return raw non-zero CmdOutput
-- unless ignoreStatus is set on the command.
enforceExitStatus :: Cmd -> Either CmdError CmdOutput -> Either CmdError CmdOutput
enforceExitStatus c (Right out)
  | outExitCode out /= 0 && not (cmdIgnoreStatus c) =
      Left
        ( CmdFailed
            (renderCmd c)
            (outExitCode out)
            (Text.decodeUtf8With lenientDecode (outStdout out))
            (Text.decodeUtf8With lenientDecode (outStderr out))
        )
enforceExitStatus _ res = res

instance FromResult () where
  fromResult c = fmap (const ()) . enforceExitStatus c

instance FromResult CmdOutput where
  fromResult = enforceExitStatus

instance FromResult ByteString where
  fromResult c = fmap outStdout . enforceExitStatus c

instance FromResult OsString where
  fromResult c = fmap (osFromRawBytes . stripSingleTrailingNewlineBytes . outStdout) . enforceExitStatus c

instance FromResult [OsString] where
  fromResult c = fmap (map osFromRawBytes . splitLinesBytes . outStdout) . enforceExitStatus c

instance FromResult (NullSeparated [OsString]) where
  fromResult c = fmap (NullSeparated . map osFromRawBytes . splitNullBytes . outStdout) . enforceExitStatus c

instance FromResult Text where
  fromResult c res = do
    out <- enforceExitStatus c res
    case Text.decodeUtf8' (outStdout out) of
      Left err -> Left (CmdDecodeError (renderCmd c) ("invalid UTF-8: " <> Text.pack (show err)))
      Right txt -> Right (stripSingleTrailingNewline txt)

instance FromResult LossyText where
  fromResult c =
    fmap (LossyText . stripSingleTrailingNewline . Text.decodeUtf8With lenientDecode . outStdout)
      . enforceExitStatus c

instance FromResult [Text] where
  fromResult c res = do
    out <- enforceExitStatus c res
    case Text.decodeUtf8' (outStdout out) of
      Left err -> Left (CmdDecodeError (renderCmd c) ("invalid UTF-8: " <> Text.pack (show err)))
      Right txt -> Right (map stripCR (Text.lines txt))
   where
    stripCR line = maybe line id (Text.stripSuffix "\r" line)

instance FromResult Value where
  fromResult c res = do
    out <- enforceExitStatus c res
    case eitherDecodeStrict' (outStdout out) of
      Left err -> Left (CmdDecodeError (renderCmd c) ("invalid JSON: " <> Text.pack err))
      Right val -> Right val

instance (FromJSON a) => FromResult (Json a) where
  fromResult c res = do
    out <- enforceExitStatus c res
    case eitherDecodeStrict' (outStdout out) of
      Left err -> Left (CmdDecodeError (renderCmd c) ("invalid JSON: " <> Text.pack err))
      Right val -> Right (Json val)

-- | Interpret a command outcome as 'Bool': 'True' on exit 0, 'False' on non-zero exit
-- (including an 'ignoreStatus' t'CmdOutput' with non-zero 'outExitCode').
-- Propagates 'CmdSpawnError' and 'CmdTimeout'.
checkResult :: Either CmdError CmdOutput -> Either CmdError Bool
checkResult (Right out) = Right (outExitCode out == 0)
checkResult (Left CmdFailed{}) = Right False
checkResult (Left err) = Left err

-- | Interpret a command outcome as @Maybe a@: @Just x@ on exit 0, @Nothing@ on non-zero exit
-- (including an 'ignoreStatus' t'CmdOutput' with non-zero 'outExitCode').
-- Propagates 'CmdSpawnError', 'CmdTimeout', and 'CmdDecodeError'.
maybeResult :: forall a. (FromResult a) => Cmd -> Either CmdError CmdOutput -> Either CmdError (Maybe a)
maybeResult c (Right out)
  | outExitCode out == 0 = Just <$> fromResult c (Right out)
  | otherwise = Right Nothing
maybeResult _ (Left CmdFailed{}) = Right Nothing
maybeResult _ (Left err) = Left err

-- | Strip at most one trailing @\\r\\n@ or @\\n@.
stripSingleTrailingNewline :: Text -> Text
stripSingleTrailingNewline t =
  case Text.stripSuffix "\r\n" t of
    Just stripped -> stripped
    Nothing -> maybe t id (Text.stripSuffix "\n" t)

stripSingleTrailingNewlineBytes :: ByteString -> ByteString
stripSingleTrailingNewlineBytes bs =
  case BS.stripSuffix "\r\n" bs of
    Just stripped -> stripped
    Nothing -> maybe bs id (BS.stripSuffix "\n" bs)

splitLinesBytes :: ByteString -> [ByteString]
splitLinesBytes bs
  | BS.null bs = []
  | otherwise =
      let parts = BS.split 0x0a bs
          trimmed = case reverse parts of
            ("" : rest) -> reverse rest
            _ -> parts
          stripCR line = maybe line id (BS.stripSuffix "\r" line)
       in map stripCR trimmed

splitNullBytes :: ByteString -> [ByteString]
splitNullBytes bs
  | BS.null bs = []
  | otherwise =
      let parts = BS.split 0x00 bs
       in case reverse parts of
            ("" : rest) -> reverse rest
            _ -> parts

-- ---------------------------------------------------------------------------
-- Pure compile-time template lexer
-- ---------------------------------------------------------------------------

-- | One piece inside a single command argument token.
data TemplatePart
  = LitPart Text
  | VarPart String
  deriving stock (Eq, Show)

-- | One parsed argv slot from a @[cmd|...|]@ template.
data TemplateToken
  = -- | An unquoted standalone @{var...}@ token; expands via 'ToArgs' (0..N arguments).
    SpreadVar String
  | -- | A literal, quoted, single @{var}@, or multi-part interpolated token; always produces exactly 1 argument.
    CompoundToken [TemplatePart]
  deriving stock (Eq, Show)

-- | Compile-time syntax errors reported by 'lexTemplate'.
data LexError
  = EmptyTemplate
  | UnclosedQuote Char
  | UnclosedBrace
  | StrayCloseBrace
  | EmptyInterpolation
  | InvalidIdentifier String
  | SpreadInCompoundToken String
  deriving stock (Eq, Show)

-- | Tokenize a @[cmd|...|]@ template string into argv slots.
--
-- * Source-level @CRLF@ (@\\r\\n@) line endings are normalized to @LF@ (@\\n@) so multi-line templates behave identically across platforms.
-- * Whitespace outside quotes separates tokens.
-- * @\'...\'@ preserves whitespace and backslashes literally while allowing @{var}@, @{{@, @}}@.
-- * @\"...\"@ preserves whitespace, supports @\\\"@ and @\\\\@, and allows @{var}@, @{{@, @}}@.
-- * @{{@ and @}}@ produce literal @{@ and @}@ characters.
-- * An unquoted standalone @{var...}@ produces 'SpreadVar' (0..N arguments via 'ToArgs').
-- * Every other token produces 'CompoundToken' (1 argument via 'ToArg').
lexTemplate :: String -> Either LexError [TemplateToken]
lexTemplate input = do
  tokens <- go (dropWhile isSpace (normalizeCRLF input))
  if null tokens then Left EmptyTemplate else Right tokens
 where
  normalizeCRLF [] = []
  normalizeCRLF ('\r' : '\n' : rest) = '\n' : normalizeCRLF rest
  normalizeCRLF (c : rest) = c : normalizeCRLF rest
  go [] = Right []
  go s = do
    (tok, rest) <- lexToken s
    more <- go (dropWhile isSpace rest)
    Right (tok : more)

data RawPart
  = RawLit Text
  | RawSingleVar String
  | RawSpreadVar String

lexToken :: String -> Either LexError (TemplateToken, String)
lexToken input = do
  (rawParts, quoted, rest) <- scanBare False [] input
  let ordered = reverse rawParts
  case (quoted, ordered) of
    (False, [RawSpreadVar name]) -> Right (SpreadVar name, rest)
    _ -> do
      parts <- mapM toCompoundPart ordered
      Right (CompoundToken (mergeLiterals parts), rest)
 where
  toCompoundPart (RawLit t) = Right (LitPart t)
  toCompoundPart (RawSingleVar name) = Right (VarPart name)
  toCompoundPart (RawSpreadVar name) = Left (SpreadInCompoundToken name)

  scanBare quoted acc [] = Right (acc, quoted, [])
  scanBare quoted acc s@(c : cs)
    | isSpace c = Right (acc, quoted, s)
    | c == '\'' = do
        (qParts, after) <- scanSingleQuote [] cs
        scanBare True (qParts <> acc) after
    | c == '"' = do
        (qParts, after) <- scanDoubleQuote [] cs
        scanBare True (qParts <> acc) after
    | c == '{' = case cs of
        '{' : cs2 -> scanBare quoted (RawLit "{" : acc) cs2
        _ -> do
          (part, after) <- scanBrace cs
          scanBare quoted (part : acc) after
    | c == '}' = case cs of
        '}' : cs2 -> scanBare quoted (RawLit "}" : acc) cs2
        _ -> Left StrayCloseBrace
    | otherwise = scanBare quoted (RawLit (Text.singleton c) : acc) cs

  scanSingleQuote _ [] = Left (UnclosedQuote '\'')
  scanSingleQuote acc ('\'' : cs) = Right (acc, cs)
  scanSingleQuote acc ('{' : '{' : cs) = scanSingleQuote (RawLit "{" : acc) cs
  scanSingleQuote acc ('{' : cs) = do
    (part, after) <- scanBrace cs
    scanSingleQuote (part : acc) after
  scanSingleQuote acc ('}' : '}' : cs) = scanSingleQuote (RawLit "}" : acc) cs
  scanSingleQuote _ ('}' : _) = Left StrayCloseBrace
  scanSingleQuote acc (c : cs) = scanSingleQuote (RawLit (Text.singleton c) : acc) cs

  scanDoubleQuote _ [] = Left (UnclosedQuote '"')
  scanDoubleQuote acc ('"' : cs) = Right (acc, cs)
  scanDoubleQuote acc ('\\' : '"' : cs) = scanDoubleQuote (RawLit "\"" : acc) cs
  scanDoubleQuote acc ('\\' : '\\' : cs) = scanDoubleQuote (RawLit "\\" : acc) cs
  scanDoubleQuote acc ('{' : '{' : cs) = scanDoubleQuote (RawLit "{" : acc) cs
  scanDoubleQuote acc ('{' : cs) = do
    (part, after) <- scanBrace cs
    scanDoubleQuote (part : acc) after
  scanDoubleQuote acc ('}' : '}' : cs) = scanDoubleQuote (RawLit "}" : acc) cs
  scanDoubleQuote _ ('}' : _) = Left StrayCloseBrace
  scanDoubleQuote acc (c : cs) = scanDoubleQuote (RawLit (Text.singleton c) : acc) cs

  scanBrace s =
    case break (\ch -> ch == '}' || ch == '{') s of
      (_, []) -> Left UnclosedBrace
      (_, '{' : _) -> Left UnclosedBrace
      (raw, '}' : rest) ->
        let trimmed = dropWhile isSpace (reverse (dropWhile isSpace (reverse raw)))
            (isSpread, ident) =
              case Text.stripSuffix "..." (Text.pack trimmed) of
                Just prefix -> (True, Text.unpack (Text.strip prefix))
                Nothing -> (False, trimmed)
         in if null ident
              then Left EmptyInterpolation
              else
                if isValidHaskellVar ident
                  then Right (if isSpread then RawSpreadVar ident else RawSingleVar ident, rest)
                  else Left (InvalidIdentifier ident)
      (_, _ : _) -> Left UnclosedBrace

  mergeLiterals [] = []
  mergeLiterals xs@(LitPart _ : _) =
    let (lits, rest) = span isLit xs
     in LitPart (Text.concat [t | LitPart t <- lits]) : mergeLiterals rest
  mergeLiterals (x : xs) = x : mergeLiterals xs

  isLit (LitPart _) = True
  isLit _ = False

isValidHaskellVar :: String -> Bool
isValidHaskellVar s = case splitDots s of
  [] -> False
  segments ->
    let quals = init segments
        ident = last segments
     in all isValidModSegment quals && isValidIdent ident
 where
  splitDots xs =
    case break (== '.') xs of
      (seg, []) -> [seg]
      (seg, _ : more) -> seg : splitDots more
  isValidModSegment [] = False
  isValidModSegment (c : cs) = isAsciiUpper c && all (\x -> isAlphaNum x || x == '_') cs
  isValidIdent [] = False
  isValidIdent "_" = False
  isValidIdent ident@(c : cs) =
    ident `notElem` reservedKeywords
      && (isAsciiLower c || c == '_')
      && all (\x -> isAlphaNum x || x == '_' || x == '\'') cs
  reservedKeywords =
    [ "case"
    , "class"
    , "data"
    , "default"
    , "deriving"
    , "do"
    , "else"
    , "foreign"
    , "if"
    , "import"
    , "in"
    , "infix"
    , "infixl"
    , "infixr"
    , "instance"
    , "let"
    , "module"
    , "newtype"
    , "of"
    , "then"
    , "type"
    , "where"
    ]
