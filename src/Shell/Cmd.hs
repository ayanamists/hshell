{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Pure command representation, compile-time-safe template lexer, input\/output DWIM
-- typeclasses, and redaction-aware command rendering.
--
-- This module has zero 'IO' and zero Template Haskell dependencies so it can be tested
-- exhaustively with pure property tests and extracted into a standalone package cleanly.
module Shell.Cmd (
  -- * Platform-native OS strings & lossless codecs
  OsString,
  OsPath,
  osFromText,
  osFromRawBytes,
  osToText,
  osToTextLossy,
  combineOsPath,

  -- * Pure command data & modifiers
  StdioConfig (..),
  defaultStdioConfig,
  Cmd (..),
  cmd,
  cmdOs,
  cmdProgramLossy,
  cmdArgsLossy,
  cmdEnvLossy,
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

  -- * Input argument DWIM
  ToArg (..),
  ToArgs (..),

  -- * Execution output, error & output DWIM
  CmdOutput (..),
  CmdError (..),
  formatCmdError,
  Json (..),
  LossyText (..),
  NullSeparated (..),
  FromResult (..),
  stripSingleTrailingNewline,

  -- * Pure template lexer (used by 'Shell.QQ')
  TemplatePart (..),
  TemplateToken (..),
  LexError (..),
  lexTemplate,
) where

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

-- | Platform-native filesystem path alias (identical to @System.OsPath.OsPath@,
-- defined directly over @os-string@ to avoid @filepath@ 1.4 vs 1.5 module conflicts).
type OsPath = OsString

-- | Encode Unicode 'Text' into a platform-native 'OsString' (UTF-8 on POSIX, UTF-16LE on Windows).
osFromText :: Text -> OsString
osFromText t = case coercionToPlatformTypes of
  Right (_, co) -> coerceWith (sym co) (PosixString (SBS.toShort (Text.encodeUtf8 t)))
  Left (_, co) -> coerceWith (sym co) (WindowsString (SBS.toShort (Text.encodeUtf16LE t)))

-- | Wrap raw stdout bytes into an 'OsString'.
-- On POSIX this is 100% lossless (preserving arbitrary non-UTF-8 bytes); on Windows it decodes
-- bytes leniently as UTF-8 into UTF-16LE.
osFromRawBytes :: ByteString -> OsString
osFromRawBytes bs = case coercionToPlatformTypes of
  Right (_, co) -> coerceWith (sym co) (PosixString (SBS.toShort bs))
  Left _ -> osFromText (Text.decodeUtf8With lenientDecode bs)

-- | Strictly decode an 'OsString' into Unicode 'Text'.
osToText :: OsString -> Either Text Text
osToText os = case coercionToPlatformTypes of
  Right (_, co) ->
    let raw = SBS.fromShort (getPosixString (coerceWith co os))
     in first (Text.pack . show) (Text.decodeUtf8' raw)
  Left _ ->
    bimap (Text.pack . show) Text.pack (OsString.decodeWith utf8 utf16le os)

-- | Lossily decode an 'OsString' into display 'Text' (replaces invalid sequences with @U+FFFD@).
-- Intended for logs, error diagnostics, and human-readable inspection without altering argv bytes.
osToTextLossy :: OsString -> Text
osToTextLossy os = case coercionToPlatformTypes of
  Right (_, co) ->
    Text.decodeUtf8With lenientDecode (SBS.fromShort (getPosixString (coerceWith co os)))
  Left (_, co) ->
    Text.decodeUtf16LEWith lenientDecode (SBS.fromShort (getWindowsString (coerceWith co os)))

-- | Combine a base 'OsPath' with a relative or absolute child 'OsPath' without losing raw bytes.
--
-- * If the child is empty, returns the base.
-- * If the base is empty or the child is absolute, returns the child.
-- * Otherwise joins them with the platform path separator (avoiding duplicate trailing separators).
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
        isWinAbs bs =
          BS.isPrefixOf sep bs
            || BS.isPrefixOf slash bs
            || ( BS.length bs >= 4
                  && BS.index bs 1 == 0
                  && isAsciiLetter (BS.index bs 0)
                  && BS.index bs 2 == 0x3a
                  && BS.index bs 3 == 0
               )
        hasTrailingSep bs = BS.isSuffixOf sep bs || BS.isSuffixOf slash bs
        combined
          | BS.null bInner = bOuter
          | BS.null bOuter || isWinAbs bInner = bInner
          | hasTrailingSep bOuter = bOuter <> bInner
          | otherwise = bOuter <> sep <> bInner
     in coerceWith (sym co) (WindowsString (SBS.toShort combined))

-- | Orthogonal standard I\/O wiring policy for local subprocess execution.
-- Defaults to 'defaultStdioConfig' (all streams piped\/captured, safe for services and timeouts).
data StdioConfig = StdioConfig
  { stdioInheritStdin :: Bool
  -- ^ Inherit parent stdin (ignored when 'cmdStdin' supplies explicit bytes).
  , stdioInheritStdout :: Bool
  -- ^ Stream stdout live to the terminal instead of capturing it into 'outStdout'.
  , stdioInheritStderr :: Bool
  -- ^ Stream stderr live to the terminal instead of capturing it into 'outStderr'.
  }
  deriving stock (Eq, Show)

-- | Default 'StdioConfig': pipe stdin (EOF or 'cmdStdin') and capture stdout & stderr.
defaultStdioConfig :: StdioConfig
defaultStdioConfig = StdioConfig False False False

-- | Self-contained, Monad-agnostic description of an external command invocation.
-- Never invokes @\/bin\/sh -c@; every argument is stored as a platform-native 'OsString'
-- and passed directly via @execve@ argv (preserving non-UTF-8 POSIX bytes losslessly).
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
  -- ^ When 'True', 'renderCmd' and diagnostic errors redact all arguments.
  , cmdIgnoreStatus :: Bool
  -- ^ When 'True', non-zero exit codes are returned as 'Right' 'CmdOutput' rather than 'CmdFailed'.
  , cmdStdio :: StdioConfig
  -- ^ Standard I\/O wiring policy (defaults to 'defaultStdioConfig').
  }
  deriving stock (Eq, Show)

-- | Construct a plain 'Cmd' from 'Text' with default settings (strict exit-code checking, no shell).
cmd :: Text -> [Text] -> Cmd
cmd prog args = cmdOs (osFromText prog) (map osFromText args)

-- | Construct a plain 'Cmd' directly from platform-native 'OsString' values (lossless on POSIX).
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

-- | Lossy 'Text' projection of 'cmdProgram' for logs, diagnostics, and UTF-8 test assertions.
cmdProgramLossy :: Cmd -> Text
cmdProgramLossy = osToTextLossy . cmdProgram

-- | Lossy 'Text' projection of 'cmdArgs' for logs, diagnostics, and UTF-8 test assertions.
cmdArgsLossy :: Cmd -> [Text]
cmdArgsLossy = map osToTextLossy . cmdArgs

-- | Lossy 'Text' projection of 'cmdEnv' for logs, diagnostics, and UTF-8 test assertions.
cmdEnvLossy :: Cmd -> [(Text, Maybe Text)]
cmdEnvLossy = map (\(k, mv) -> (osToTextLossy k, fmap osToTextLossy mv)) . cmdEnv

-- | Set the working directory for this command from a 'FilePath'.
inDir :: FilePath -> Cmd -> Cmd
inDir dir = inDirOs (osFromText (Text.pack dir))

-- | Set the working directory for this command from a lossless 'OsPath'.
inDirOs :: OsPath -> Cmd -> Cmd
inDirOs dir c = c{cmdCwd = Just dir}

-- | Set the working directory for this command from 'Text'.
inDirText :: Text -> Cmd -> Cmd
inDirText dir = inDirOs (osFromText dir)

-- | Set or override one environment variable for this command.
withEnv :: Text -> Text -> Cmd -> Cmd
withEnv k v = withEnvOs (osFromText k) (osFromText v)

-- | Set or override one platform-native 'OsString' environment variable.
withEnvOs :: OsString -> OsString -> Cmd -> Cmd
withEnvOs k v c = c{cmdEnv = cmdEnv c <> [(k, Just v)]}

-- | Set multiple environment variables for this command.
withEnvs :: [(Text, Text)] -> Cmd -> Cmd
withEnvs pairs = withEnvsOs [(osFromText k, osFromText v) | (k, v) <- pairs]

-- | Set multiple platform-native 'OsString' environment variables.
withEnvsOs :: [(OsString, OsString)] -> Cmd -> Cmd
withEnvsOs pairs c = c{cmdEnv = cmdEnv c <> [(k, Just v) | (k, v) <- pairs]}

-- | Remove an environment variable from this command's inherited environment.
unsetEnv :: Text -> Cmd -> Cmd
unsetEnv = unsetEnvOs . osFromText

-- | Remove a platform-native 'OsString' environment variable.
unsetEnvOs :: OsString -> Cmd -> Cmd
unsetEnvOs k c = c{cmdEnv = cmdEnv c <> [(k, Nothing)]}

-- | Supply raw bytes on standard input without staging them on disk.
withStdin :: ByteString -> Cmd -> Cmd
withStdin bytes c = c{cmdStdin = Just bytes}

-- | Supply UTF-8 encoded 'Text' on standard input without staging it on disk.
withStdinText :: Text -> Cmd -> Cmd
withStdinText txt = withStdin (Text.encodeUtf8 txt)

-- | Bound execution time in seconds.
withTimeout :: Int -> Cmd -> Cmd
withTimeout secs c = c{cmdTimeoutSeconds = Just secs}

-- | Cap captured stdout\/stderr bytes per stream.
withMaxBytes :: Int64 -> Cmd -> Cmd
withMaxBytes bytes c = c{cmdMaxOutputBytes = Just bytes}

-- | Mark arguments as sensitive so 'renderCmd', tracing middlewares, and errors redact them.
secret :: Cmd -> Cmd
secret c = c{cmdSecret = True}

-- | Treat any exit code as a normal 'CmdOutput' instead of failing with 'CmdFailed'.
ignoreStatus :: Cmd -> Cmd
ignoreStatus c = c{cmdIgnoreStatus = True}

-- | Capture stdout and stderr into 'CmdOutput' and pipe stdin (the default).
captureStdio :: Cmd -> Cmd
captureStdio c = c{cmdStdio = defaultStdioConfig}

-- | Inherit parent stdin (with terminal Ctrl-C delegation unless 'withStdin' supplies bytes).
-- Composes orthogonally with 'inheritStderr' \/ 'inheritStdout' (e.g. filter CLIs or interactive pickers).
inheritStdin :: Cmd -> Cmd
inheritStdin c = c{cmdStdio = (cmdStdio c){stdioInheritStdin = True}}

-- | Stream stdout live to the terminal instead of capturing it into 'outStdout'.
inheritStdout :: Cmd -> Cmd
inheritStdout c = c{cmdStdio = (cmdStdio c){stdioInheritStdout = True}}

-- | Stream stderr live to the terminal while keeping stdout captured (unless 'inheritStdout' is also set).
inheritStderr :: Cmd -> Cmd
inheritStderr c = c{cmdStdio = (cmdStdio c){stdioInheritStderr = True}}

-- | Stream both stdout and stderr live to the terminal (preserving ANSI colors and progress bars).
inheritOutput :: Cmd -> Cmd
inheritOutput c = c{cmdStdio = (cmdStdio c){stdioInheritStdout = True, stdioInheritStderr = True}}

-- | Run interactively with inherited stdin (unless 'withStdin' is set), stdout, stderr,
-- and terminal Ctrl-C delegation (for TTY tools like @vim@, @ssh@, @fzf@, @git add -p@).
inheritStdio :: Cmd -> Cmd
inheritStdio c = c{cmdStdio = StdioConfig True True True}

-- | Prepend fixed flags before existing arguments (e.g. @git -c commit.gpgSign=false@).
prependArgs :: [Text] -> Cmd -> Cmd
prependArgs prefix = prependArgsOs (map osFromText prefix)

-- | Prepend platform-native 'OsString' arguments before existing arguments.
prependArgsOs :: [OsString] -> Cmd -> Cmd
prependArgsOs prefix c = c{cmdArgs = prefix <> cmdArgs c}

-- | Append additional arguments after existing arguments.
appendArgs :: [Text] -> Cmd -> Cmd
appendArgs suffix = appendArgsOs (map osFromText suffix)

-- | Append platform-native 'OsString' arguments after existing arguments.
appendArgsOs :: [OsString] -> Cmd -> Cmd
appendArgsOs suffix c = c{cmdArgs = cmdArgs c <> suffix}

-- | Render a command for logs, error messages, or @set -x@ tracing.
-- Respects 'cmdSecret': when 'True', all arguments are replaced with @\<redacted\>@.
renderCmd :: Cmd -> Text
renderCmd c
  | cmdSecret c =
      if null (cmdArgs c)
        then shellQuoteArg (cmdProgramLossy c)
        else shellQuoteArg (cmdProgramLossy c) <> " <redacted>"
  | otherwise = Text.unwords (map shellQuoteArg (cmdProgramLossy c : cmdArgsLossy c))

-- | POSIX-safe single argument quoting for human display.
shellQuoteArg :: Text -> Text
shellQuoteArg t
  | Text.null t = "''"
  | Text.all isSafeBareChar t = t
  | otherwise = "'" <> Text.replace "'" "'\\''" t <> "'"
 where
  isSafeBareChar ch =
    isAlphaNum ch || ch `elem` ("-_./:@=+," :: String)

-- | Single-value conversion for in-word interpolation (e.g. @+refs\/heads\/{branch}:{target}@).
-- Lists and 'Maybe' intentionally do not implement 'ToArg' so they cannot splice ambiguously
-- into the middle of an argument.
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

-- | Spread argument-slot conversion for unquoted @{var...}@ tokens in @[cmd|...|]@.
-- Intentionally implemented only for container types (@[a]@, @Maybe a@, @NonEmpty a@) with
-- zero overlapping instances: single values must use @{var}@ (via 'ToArg'), preventing
-- accidental silent dropping of positional arguments or splitting a 'String' into characters.
class ToArgs a where
  toArgs :: a -> [OsString]

instance (ToArg a) => ToArgs (Maybe a) where
  toArgs = maybe [] (pure . toArg)

instance (ToArg a) => ToArgs [a] where
  toArgs = map toArg

instance (ToArg a) => ToArgs (NonEmpty a) where
  toArgs = map toArg . NE.toList

-- | Raw captured output of a completed subprocess.
data CmdOutput = CmdOutput
  { outExitCode :: Int
  , outStdout :: ByteString
  , outStderr :: ByteString
  }
  deriving stock (Eq, Show)

-- | Structured command execution failure, distinguishing infrastructure faults from
-- normal non-zero exit codes.
data CmdError
  = -- | Process failed to start or the underlying runner failed before exit.
    CmdSpawnError Text Text
  | -- | Subprocess exceeded its configured timeout (seconds).
    CmdTimeout Text Int
  | -- | Subprocess exited with a non-zero status code: (renderedCmd, exitCode, stdout, stderr).
    CmdFailed Text Int Text Text
  | -- | Subprocess exited 0, but stdout failed strict decoding (UTF-8 or JSON).
    CmdDecodeError Text Text
  deriving stock (Eq, Show)

-- | Concise human-readable diagnostic summary of a 'CmdError'.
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

-- | Explicit wrapper for decoding stdout into any 'FromJSON' domain type without
-- overlapping 'Text', '[Text]', or 'Bool' instances of 'FromResult'.
newtype Json a = Json {unJson :: a}
  deriving stock (Eq, Show, Functor)

-- | Explicit wrapper for lenient UTF-8 decoding when a tool may emit non-UTF-8 bytes.
newtype LossyText = LossyText {unLossyText :: Text}
  deriving stock (Eq, Show)

-- | Explicit wrapper for NUL-delimited (@\\0@) stdout lists such as @git ls-files -z@ or @find -print0@.
-- Preserves filenames containing embedded newlines and non-UTF-8 POSIX bytes losslessly.
newtype NullSeparated a = NullSeparated {unNullSeparated :: a}
  deriving stock (Eq, Show, Functor)

-- | Return-type-polymorphic DWIM decoder for command outcomes.
--
-- * @()@: assert exit 0, discard stdout.
-- * 'Text': strict UTF-8 decode + strip a single trailing @\\r\\n@ or @\\n@.
-- * @[Text]@: strict UTF-8 decode + split into lines.
-- * 'OsString' \/ 'OsPath': strip a single trailing @\\r\\n@ or @\\n@ without UTF-8 loss on POSIX.
-- * @[OsString]@ \/ @[OsPath]@: split raw stdout into lines without UTF-8 loss on POSIX.
-- * @NullSeparated [OsPath]@: split raw stdout on @\\0@ bytes without UTF-8 loss on POSIX.
-- * 'ByteString': raw stdout bytes.
-- * 'Bool': @True@ on exit 0, @False@ on 'CmdFailed'; preserves 'CmdSpawnError' and 'CmdTimeout'.
-- * @Maybe a@: @Just x@ on exit 0, @Nothing@ on 'CmdFailed'; preserves spawn\/timeout\/decode errors.
-- * 'Value' \/ @Json a@: strict JSON decode of stdout.
class FromResult a where
  fromResult :: Cmd -> Either CmdError CmdOutput -> Either CmdError a

instance FromResult () where
  fromResult _ = fmap (const ())

instance FromResult CmdOutput where
  fromResult _ = id

instance FromResult ByteString where
  fromResult _ = fmap outStdout

instance FromResult OsString where
  fromResult _ = fmap (osFromRawBytes . stripSingleTrailingNewlineBytes . outStdout)

instance FromResult [OsString] where
  fromResult _ = fmap (map osFromRawBytes . splitLinesBytes . outStdout)

instance FromResult (NullSeparated [OsString]) where
  fromResult _ = fmap (NullSeparated . map osFromRawBytes . splitNullBytes . outStdout)

instance FromResult Text where
  fromResult c res = do
    out <- res
    case Text.decodeUtf8' (outStdout out) of
      Left err -> Left (CmdDecodeError (renderCmd c) ("invalid UTF-8: " <> Text.pack (show err)))
      Right txt -> Right (stripSingleTrailingNewline txt)

instance FromResult LossyText where
  fromResult _ = fmap (LossyText . stripSingleTrailingNewline . Text.decodeUtf8With lenientDecode . outStdout)

instance FromResult [Text] where
  fromResult c res = do
    out <- res
    case Text.decodeUtf8' (outStdout out) of
      Left err -> Left (CmdDecodeError (renderCmd c) ("invalid UTF-8: " <> Text.pack (show err)))
      Right txt -> Right (map stripCR (Text.lines txt))
   where
    stripCR line = maybe line id (Text.stripSuffix "\r" line)

instance FromResult Bool where
  fromResult _ (Right _) = Right True
  fromResult _ (Left CmdFailed{}) = Right False
  fromResult _ (Left err) = Left err

instance (FromResult a) => FromResult (Maybe a) where
  fromResult c (Right out) = Just <$> fromResult c (Right out)
  fromResult _ (Left CmdFailed{}) = Right Nothing
  fromResult _ (Left err) = Left err

instance FromResult Value where
  fromResult c res = do
    out <- res
    case eitherDecodeStrict' (outStdout out) of
      Left err -> Left (CmdDecodeError (renderCmd c) ("invalid JSON: " <> Text.pack err))
      Right val -> Right val

instance (FromJSON a) => FromResult (Json a) where
  fromResult c res = do
    out <- res
    case eitherDecodeStrict' (outStdout out) of
      Left err -> Left (CmdDecodeError (renderCmd c) ("invalid JSON: " <> Text.pack err))
      Right val -> Right (Json val)

-- | Strip at most one trailing @\\r\\n@ or @\\n@ (invertible command-substitution normalization).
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
      let trimmed = maybe bs id (BS.stripSuffix "\n" bs)
          stripCR line = maybe line id (BS.stripSuffix "\r" line)
       in map stripCR (BS.split 0x0a trimmed)

splitNullBytes :: ByteString -> [ByteString]
splitNullBytes bs
  | BS.null bs = []
  | otherwise =
      let trimmed = maybe bs id (BS.stripSuffix "\0" bs)
       in BS.split 0x00 trimmed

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

-- | Tokenize a @[cmd|...|]@ template string into argv slots without ever invoking a shell.
--
-- Rules:
--
-- * Outside quotes, whitespace separates tokens.
-- * @'...'@ preserves whitespace and backslashes literally while still allowing @{var}@, @{{@, @}}@.
-- * @"..."@ preserves whitespace, supports @\\"@ and @\\\\@ escapes, and allows @{var}@, @{{@, @}}@.
-- * @{{@ and @}}@ produce literal @{@ and @}@ characters everywhere.
-- * An unquoted standalone @{var...}@ becomes 'SpreadVar' (using 'ToArgs' for 0..N args).
-- * Every other token (including standalone @{var}@, @""@, or @'{var}'@) becomes 'CompoundToken' (strictly 1 arg via 'ToArg').
lexTemplate :: String -> Either LexError [TemplateToken]
lexTemplate input = do
  tokens <- go (dropWhile isSpace input)
  if null tokens then Left EmptyTemplate else Right tokens
 where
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
  mergeLiterals (LitPart a : LitPart b : xs) = mergeLiterals (LitPart (a <> b) : xs)
  mergeLiterals (x : xs) = x : mergeLiterals xs

isValidHaskellVar :: String -> Bool
isValidHaskellVar s = case splitDots s of
  [] -> False
  segments ->
    let quals = init segments
        ident = last segments
     in all isValidModSegment quals && isValidIdent ident
 where
  splitDots [] = []
  splitDots xs =
    let (seg, rest) = break (== '.') xs
     in case rest of
          [] -> [seg]
          (_ : more) -> seg : splitDots more
  isValidModSegment [] = False
  isValidModSegment (c : cs) = isAsciiUpper c && all (\x -> isAlphaNum x || x == '_') cs
  isValidIdent [] = False
  isValidIdent (c : cs) = (isAsciiLower c || c == '_') && all (\x -> isAlphaNum x || x == '_' || x == '\'') cs
