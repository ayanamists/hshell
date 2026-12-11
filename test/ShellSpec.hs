{-# LANGUAGE CPP #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module ShellSpec (spec) where

import Control.Exception (Exception (..), IOException, SomeException, try)
import Control.Monad (void, when)
import Control.Monad.Catch.Pure (runCatchT)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT, runExceptT, throwE)
import Control.Monad.Reader (ReaderT, ask, asks, local, runReaderT)
import Control.Monad.Trans.State.Strict (State, modify', runState)
import Data.Aeson (Value, encode, object, (.=))
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Short qualified as SBS
import Data.Either (isLeft, isRight)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Type.Coercion (coerceWith, sym)
import Data.Word (Word8)
import GHC.Foreign qualified as Foreign
import GHC.IO.Encoding (getForeignEncoding)
import Shell
import Shell.Cmd (LexError (..), TemplatePart (..), TemplateToken (..), lexTemplate)
import Shell.FS qualified as FS
import Shell.Process (ShellError (..), formatShellError, localProcessRunner, runShell, sh, shRun)
import System.Directory (canonicalizePath, createDirectory, doesDirectoryExist)
import System.Environment (getExecutablePath)
import System.FilePath (isAbsolute, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Info qualified as Info
import System.OsString.Internal.Types (
  PosixString (..),
  WindowsString (..),
  coercionToPlatformTypes,
 )
#ifndef mingw32_HOST_OS
import Data.Bits qualified as Bits
import System.Posix.Files (fileMode, getFileStatus)
#endif
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck

-- ---------------------------------------------------------------------------
-- Pure zero-IO custom MonadShell carrying (Runner, ShellScope) (no ShellT!)
-- ---------------------------------------------------------------------------

newtype PureShell a = PureShell
  (ReaderT (Runner (State [Cmd]), ShellScope) (State [Cmd]) a)
  deriving newtype (Functor, Applicative, Monad)

instance MonadShell PureShell where
  execCmdRaw c = PureShell (asks fst >>= \r -> lift (r c))
  askShellScope = PureShell (asks snd)
  localShellScope f (PureShell m) = PureShell (local (\(r, s) -> (r, f s)) m)

runPureShell :: (Cmd -> Either CmdError CmdOutput) -> PureShell a -> (a, [Cmd])
runPureShell fn (PureShell m) =
  let runner c = modify' (<> [c]) >> pure (fn c)
   in runState (runReaderT m (runner, emptyShellScope)) []

-- ---------------------------------------------------------------------------
-- QuickCheck generators
-- ---------------------------------------------------------------------------

-- | Adversarial shell-injection strings (spaces, pipes, subshells, quotes, newlines).
newtype AdversarialText = AdversarialText Text
  deriving stock (Eq, Show)

instance Arbitrary AdversarialText where
  arbitrary =
    AdversarialText . Text.concat
      <$> listOf1
        ( frequency
            [ (3, Text.pack <$> listOf1 (elements (['a' .. 'z'] <> ['A' .. 'Z'] <> ['0' .. '9'] <> " _-./:")))
            , (2, elements ["; rm -rf /", "$(whoami)", "`id`", " | cat ", " && false ", "'quoted'", "\"dq\"", "\nline2", "\ttab", "{}", "{{}}", "\\\\"])
            ]
        )

newtype SafeQuotedText = SafeQuotedText String
  deriving stock (Eq, Show)

instance Arbitrary SafeQuotedText where
  arbitrary =
    SafeQuotedText
      <$> listOf (elements (['a' .. 'z'] <> ['A' .. 'Z'] <> ['0' .. '9'] <> " \t-_./:;|$()[]\\!@#%^&*+=,\""))

newtype SecretToken = SecretToken Text
  deriving stock (Eq, Show)

instance Arbitrary SecretToken where
  arbitrary = do
    len <- chooseInt (8, 32)
    chars <- vectorOf len (elements (['a' .. 'z'] <> ['A' .. 'Z'] <> ['0' .. '9'] <> "_-"))
    pure (SecretToken ("tok_" <> Text.pack chars))

-- | Non-empty POSIX byte payload containing non-UTF-8 bytes (0x80..0xff) without NUL, LF, or CR.
newtype NonUtf8LineBytes = NonUtf8LineBytes BS.ByteString
  deriving stock (Eq, Show)

instance Arbitrary NonUtf8LineBytes where
  arbitrary = do
    bytes <- listOf1 (elements ([0x20 .. 0x7e] <> [0x80 .. 0xff] :: [Word8]))
    pure (NonUtf8LineBytes (BS.pack bytes))

okOut :: BS.ByteString -> CmdOutput
okOut bytes = CmdOutput 0 bytes BS.empty

-- | Construct a platform-native invalid OsString:
-- * POSIX: invalid UTF-8 bytes ("foo\xff\xfe")
-- * Windows: unpaired UTF-16LE high surrogate ("f" + U+D800)
mkInvalidPlatformOs :: OsString
mkInvalidPlatformOs = case coercionToPlatformTypes of
  Right (_, co) -> coerceWith (sym co) (PosixString (SBS.toShort (BS.pack [0x66, 0x6f, 0x6f, 0xff, 0xfe])))
  Left (_, co) -> coerceWith (sym co) (WindowsString (SBS.toShort (BS.pack [0x66, 0x00, 0x00, 0xd8])))

-- ---------------------------------------------------------------------------
-- Spec
-- ---------------------------------------------------------------------------

spec :: Spec
spec = describe "Shell glue library" $ do
  describe "Template lexer & [cmd|...|] QuasiQuoter (injection safety & syntax)" $ do
    prop "never splits an interpolated standalone argument even with adversarial shell metacharacters" $
      \(AdversarialText payload) ->
        let c = [cmd|echo {payload}|]
         in cmdProgramLossy c === "echo" .&&. cmdArgsLossy c === [payload]

    prop "never splits an in-word interpolated argument regardless of payload contents" $
      \(AdversarialText payload) ->
        let c = [cmd|git --opt={payload}:suffix|]
         in cmdArgsLossy c === ["--opt=" <> payload <> ":suffix"]

    prop "spreads [Text] arguments verbatim via {xs...} (ToArgs)" $
      \(xs :: [AdversarialText]) ->
        let ts = [t | AdversarialText t <- xs]
            c = [cmd|echo {ts...}|]
         in cmdArgsLossy c === ts

    prop "spreads [String] arguments verbatim via {xs...} without overlapping instances" $
      \(xs :: [SafeQuotedText]) ->
        let ss = [s | SafeQuotedText s <- xs]
            c = [cmd|echo {ss...}|]
         in cmdArgsLossy c === map Text.pack ss

    prop "expands Maybe Text via {mx...} to 0 args on Nothing and 1 arg on Just" $
      \(mx :: Maybe AdversarialText) ->
        let mt = (\(AdversarialText t) -> t) <$> mx
            c = [cmd|tool --head {mt...} --tail|]
         in cmdArgsLossy c === (["--head"] <> maybe [] pure mt <> ["--tail"])

    prop "preserves arbitrary non-UTF-8 OsPath values losslessly through [cmd|...|] and {xs...}" $
      \(xs :: [NonUtf8LineBytes]) ->
        let rawPaths = [osFromRawBytes bs | NonUtf8LineBytes bs <- xs]
            c = [cmd|stat -- {rawPaths...}|]
         in cmdArgs c === (osFromText "--" : rawPaths)

    prop "preserves arbitrary single-quoted literals without braces as one CompoundToken" $
      \(SafeQuotedText s) ->
        lexTemplate ("cmd '" <> s <> "'")
          === Right
            [ CompoundToken [LitPart "cmd"]
            , CompoundToken (if null s then [] else [LitPart (Text.pack s)])
            ]

    it "handles empty quotes, spaces, double-quote escapes, and {{ }} brace escapes" $ do
      let sha = "deadbeef" :: Text
          c = [cmd|git commit "" '' 'hello world' "a \"b\" \\c" {sha}^{{commit}}|]
      cmdProgramLossy c `shouldBe` "git"
      cmdArgsLossy c `shouldBe` ["commit", "", "", "hello world", "a \"b\" \\c", "deadbeef^{commit}"]

    it "supports multi-line templates (splitting on newlines outside quotes, preserving them inside quotes)" $ do
      let url = "https://git.example/repo.git" :: Text
          branch = "main" :: Text
          c =
            [cmd|
              git fetch --no-tags -- {url}
                +refs/heads/{branch}:refs/remotes/origin/{branch}
                --message 'line1
line2'
            |]
      cmdProgramLossy c `shouldBe` "git"
      cmdArgsLossy c
        `shouldBe` [ "fetch"
                   , "--no-tags"
                   , "--"
                   , url
                   , "+refs/heads/main:refs/remotes/origin/main"
                   , "--message"
                   , "line1\nline2"
                   ]
      lexTemplate "echo 'line1\r\nline2'"
        `shouldBe` Right
          [ CompoundToken [LitPart "echo"]
          , CompoundToken [LitPart "line1\nline2"]
          ]

    it "supports dynamic program names via ToArg" $ do
      let bin = "/usr/bin/env" :: FilePath
          port = 8081 :: Int
          c = [cmd|{bin} --port {port}|]
      cmdProgramLossy c `shouldBe` "/usr/bin/env"
      cmdArgsLossy c `shouldBe` ["--port", "8081"]

    it "rejects malformed templates with precise LexError values" $ do
      lexTemplate "" `shouldBe` Left EmptyTemplate
      lexTemplate "   \t\n  " `shouldBe` Left EmptyTemplate
      lexTemplate "echo 'unterminated" `shouldBe` Left (UnclosedQuote '\'')
      lexTemplate "echo \"unterminated" `shouldBe` Left (UnclosedQuote '"')
      lexTemplate "echo {unclosed" `shouldBe` Left UnclosedBrace
      lexTemplate "echo stray}" `shouldBe` Left StrayCloseBrace
      lexTemplate "echo {}" `shouldBe` Left EmptyInterpolation
      lexTemplate "echo {   }" `shouldBe` Left EmptyInterpolation
      lexTemplate "echo {123bad}" `shouldBe` Left (InvalidIdentifier "123bad")
      lexTemplate "echo {BadUpper}" `shouldBe` Left (InvalidIdentifier "BadUpper")
      lexTemplate "echo {x.}" `shouldBe` Left (InvalidIdentifier "x.")
      lexTemplate "echo {_}" `shouldBe` Left (InvalidIdentifier "_")
      lexTemplate "echo {let}" `shouldBe` Left (InvalidIdentifier "let")
      lexTemplate "echo {where}" `shouldBe` Left (InvalidIdentifier "where")
      lexTemplate "echo {...}" `shouldBe` Left EmptyInterpolation
      lexTemplate "echo {123...}" `shouldBe` Left (InvalidIdentifier "123")
      lexTemplate "echo '{xs...}'" `shouldBe` Left (SpreadInCompoundToken "xs")
      lexTemplate "echo --flag={xs...}" `shouldBe` Left (SpreadInCompoundToken "xs")
      lexTemplate "echo {xs...}tail" `shouldBe` Left (SpreadInCompoundToken "xs")
      lexTemplate "echo {xs...}" `shouldBe` Right [CompoundToken [LitPart "echo"], SpreadVar "xs"]

  describe "Secret redaction & pure Cmd modifiers" $ do
    prop "renderCmd never leaks any secret argument token when 'secret' is applied" $
      \(SecretToken tok) ->
        let c = [cmd|curl -H Authorization:{tok} --data {tok}|] & secret
            rendered = renderCmd c
         in counterexample (Text.unpack rendered) $
              not (tok `Text.isInfixOf` rendered)
                .&&. rendered === "curl <redacted>"

    it "preserves pure immutability across modifiers and prepends defaults in envOverlayMiddleware" $ do
      let base = [cmd|echo hi|]
          modified = base & inDir "/tmp" & withEnv "A" "1" & unsetEnv "B" & withTimeout 15 & prependArgs ["-n"]
      cmdCwd base `shouldBe` Nothing
      cmdEnvLossy base `shouldBe` []
      cmdArgsLossy base `shouldBe` ["hi"]
      cmdCwd modified `shouldBe` Just (osFromText "/tmp")
      cmdEnvLossy modified `shouldBe` [("A", Just "1"), ("B", Nothing)]
      cmdArgsLossy modified `shouldBe` ["-n", "hi"]
      -- Middleware prepends defaults so per-command env wins
      let wrapped = envOverlayMiddleware [("A", Just "default"), ("C", Just "3")] (\c -> pure (Right (okOut (Text.encodeUtf8 (Text.pack (show (cmdEnvLossy c)))))))
      Right out <- wrapped modified
      Text.decodeUtf8 (outStdout out)
        `shouldBe` Text.pack (show ([("A", Just "default"), ("C", Just "3"), ("A", Just "1"), ("B", Nothing)] :: [(Text, Maybe Text)]))

  describe "FromResult output DWIM algebraic laws" $ do
    prop "Text strips at most one trailing LF or CRLF and is invertible" $
      \(SafeQuotedText raw) ->
        let t = Text.pack raw
            c = [cmd|echo|]
         in fromResult @Text c (Right (okOut (Text.encodeUtf8 (t <> "\n")))) === Right t
              .&&. fromResult @Text c (Right (okOut (Text.encodeUtf8 (t <> "\r\n")))) === Right t
              .&&. fromResult @Text c (Right (okOut (Text.encodeUtf8 (t <> "\n\n")))) === Right (t <> "\n")

    it "rejects invalid UTF-8 for Text while LossyText and OsPath succeed losslessly" $ do
      let badBytes = BS.pack [0xff, 0xfe, 0x61]
          c = [cmd|cat|]
      fromResult @Text c (Right (okOut badBytes)) `shouldSatisfy` isLeft
      fromResult @LossyText c (Right (okOut badBytes)) `shouldSatisfy` isRight
      fromResult @OsPath c (Right (okOut (badBytes <> "\n"))) `shouldBe` Right (osFromRawBytes badBytes)

    prop "OsPath, [OsPath], and NullSeparated [OsPath] preserve arbitrary non-UTF-8 bytes" $
      \(xs :: [NonUtf8LineBytes]) ->
        let rawList = [bs | NonUtf8LineBytes bs <- xs]
            expected = map osFromRawBytes rawList
            joinedLines = if null rawList then BS.empty else BS.intercalate "\n" rawList <> "\n"
            joinedNulls = if null rawList then BS.empty else BS.intercalate "\0" rawList <> "\0"
            c = [cmd|find|]
         in fromResult @[OsPath] c (Right (okOut joinedLines)) === Right expected
              .&&. fromResult @(NullSeparated [OsPath]) c (Right (okOut joinedNulls)) === Right (NullSeparated expected)

    prop "checkResult maps exit 0 -> True, non-zero (CmdFailed or ignoreStatus) -> False, and preserves spawn/timeout faults" $
      \(Positive code) ->
        let failed = CmdFailed "test" code "" ""
            ignoredFail = CmdOutput code "" ""
            spawnErr = CmdSpawnError "test" "ENOENT"
            timeoutErr = CmdTimeout "test" 5
         in checkResult (Right (okOut "")) === Right True
              .&&. checkResult (Left failed) === Right False
              .&&. checkResult (Right ignoredFail) === Right False
              .&&. checkResult (Left spawnErr) === Left spawnErr
              .&&. checkResult (Left timeoutErr) === Left timeoutErr

    prop "maybeResult maps exit 0 -> Just, non-zero (CmdFailed or ignoreStatus) -> Nothing, and preserves spawn/timeout/decode faults" $
      \(SafeQuotedText raw) (Positive code) ->
        let t = Text.pack raw
            c = [cmd|test|]
            failed = CmdFailed "test" code "" ""
            ignoredFail = CmdOutput code "ignored" ""
            timeoutErr = CmdTimeout "test" 10
            badUtf8 = BS.pack [0xff, 0xfe]
         in maybeResult @Text c (Right (okOut (Text.encodeUtf8 (t <> "\n")))) === Right (Just t)
              .&&. maybeResult @Text c (Left failed) === Right Nothing
              .&&. maybeResult @Text c (Right ignoredFail) === Right Nothing
              .&&. maybeResult @Text c (Left timeoutErr) === Left timeoutErr
              .&&. isLeft (maybeResult @Text c (Right (okOut badUtf8)))

    prop "Json and Value round-trip arbitrary Map Text Int payloads and (?.) extracts fields" $
      \(pairs :: [(SafeQuotedText, Int)]) ->
        let m :: Map Text Int
            m = Map.fromList [(Text.pack k, v) | (SafeQuotedText k, v) <- pairs]
            bytes = BL.toStrict (encode m)
            c = [cmd|tool --json|]
         in fromResult @(Json (Map Text Int)) c (Right (okOut bytes)) === Right (Json m)
              .&&. isRight (fromResult @Value c (Right (okOut bytes)))

    it "extracts nested JSON fields with (?.) and asText/asInt/asBool" $ do
      let val = object ["state" .= ("closed" :: Text), "count" .= (7 :: Int), "ok" .= True]
      (val ?. "state" >>= asText) `shouldBe` Just "closed"
      (val ?. "count" >>= asInt) `shouldBe` Just 7
      (val ?. "ok" >>= asBool) `shouldBe` Just True
      (val ?. "missing" >>= asText) `shouldBe` Nothing

  describe "Control-flow & resource scoping (firstSuccess, earlyReturn, MonadMask)" $ do
    prop "firstSuccess short-circuits on the first Right and preserves exact error order when all fail" $
      \(steps :: [Either Int String]) ->
        let numbered = zip [0 :: Int ..] steps
            actions :: [ExceptT Int (State [Int]) String]
            actions =
              [ do
                  lift (modify' (<> [idx]))
                  either throwE pure outcome
              | (idx, outcome) <- numbered
              ]
            (res, executed) = runState (runExceptT (firstSuccess actions)) []
         in case [(i, ok) | (i, Right ok) <- numbered] of
              ((firstIdx, expectedOk) : _) ->
                res === Right expectedOk .&&. executed === [0 .. firstIdx]
              [] ->
                res === Left [e | Left e <- steps] .&&. executed === map fst numbered

    prop "earlyReturn exits immediately at throwE without executing subsequent steps" $
      \(trigger :: Bool) (val :: Int) ->
        let prog :: State [Text] Int
            prog = earlyReturn $ do
              lift (modify' (<> ["before"]))
              when trigger (throwE val)
              lift (modify' (<> ["after"]))
              pure (val + 1)
            (res, trace) = runState prog []
         in if trigger
              then res === val .&&. trace === ["before"]
              else res === (val + 1) .&&. trace === ["before", "after"]

    prop "bracket on ExceptT + ShellT releases in strict LIFO order on Right, Left, and IO exception" $
      \(NonNegative rawN) (NonNegative rawFailAt) -> ioProperty $ do
        let n = (rawN `mod` 8) + 1
            failAt = rawFailAt `mod` (n + 1)
            nest :: (MonadIO m, MonadMask m) => IORef [Int] -> (Int -> m ()) -> Int -> m ()
            nest ref onStep i
              | i > n = pure ()
              | otherwise =
                  bracket
                    (pure i)
                    (\k -> liftIO (modifyIORef' ref (<> [k])))
                    (\k -> onStep k >> nest ref onStep (i + 1))

        relNormal <- newIORef ([] :: [Int])
        resNormal <- sh (nest relNormal (const (pure ())) 1)
        gotNormal <- readIORef relNormal

        relLeft <- newIORef ([] :: [Int])
        resLeft <-
          sh $
            nest
              relLeft
              (\k -> when (k == failAt) (throwE (ShellCmdError (CmdFailed "step" 1 "" ""))))
              1
        gotLeft <- readIORef relLeft

        relEx <- newIORef ([] :: [Int])
        _ <- try @SomeException $
          sh $
            nest
              relEx
              (\k -> when (k == failAt) (liftIO (ioError (userError "boom"))))
              1
        gotEx <- readIORef relEx

        let expectedFail = if failAt == 0 then reverse [1 .. n] else reverse [1 .. failAt]
        pure $
          resNormal === Right ()
            .&&. gotNormal === reverse [1 .. n]
            .&&. (if failAt == 0 then resLeft === Right () else isLeft resLeft === True)
            .&&. gotLeft === expectedFail
            .&&. gotEx === expectedFail

    it "supports bracket cleanup inside withCwd in a pure zero-IO CatchT (State [Cmd]) stack" $ do
      let fakeRunner c = do
            lift (modify' (<> [c]))
            pure $ case cmdArgsLossy c of
              ["fail-step"] -> Left (CmdFailed (renderCmd c) 1 "" "")
              _ -> Right (okOut "ok\n")
          workflow =
            withCwd "/repo" $
              bracket
                (run_ [cmd|tool acquire|])
                (\() -> void (tryRun @() [cmd|tool release|]))
                (\() -> run_ [cmd|tool fail-step|])
          (outerRes, seen) = runState (runCatchT (runShellT fakeRunner (runExceptT workflow))) []
      case outerRes of
        Right (Left (CmdFailed _ 1 _ _)) -> pure ()
        other -> expectationFailure ("expected Right (Left CmdFailed), got: " <> show other)
      map cmdArgsLossy seen `shouldBe` [["acquire"], ["fail-step"], ["release"]]
      map cmdCwd seen `shouldBe` replicate 3 (Just (osFromText "/repo"))

  describe "Monad-agnostic execution, middleware examples & real runners" $ do
    it "composes lexical ShellScope (cwd & command defaults) with per-command > inner > outer precedence" $ do
      let (cwdNow, cmds) =
            runPureShell (\_ -> Right (okOut "")) $
              withCwd "/repo" $
                withDefaultTimeout 60 $
                  withCwd "packages" $
                    withDefaultTimeout 15 $ do
                      _ <- tryRun @() [cmd|git status|]
                      _ <- tryRun @() ([cmd|git status|] & inDir "app" & withTimeout 5)
                      _ <- tryRun @() ([cmd|git status|] & inDir "/tmp/other")
                      currentCwd
      let repoPackages = combineOsPath (osFromText "/repo") (osFromText "packages")
          repoPackagesApp = combineOsPath repoPackages (osFromText "app")
      cwdNow `shouldBe` Just repoPackages
      case cmds of
        [cDefault, cRelDir, cAbsDir] -> do
          cmdCwd cDefault `shouldBe` Just repoPackages
          cmdTimeoutSeconds cDefault `shouldBe` Just 15
          cmdCwd cRelDir `shouldBe` Just repoPackagesApp
          cmdTimeoutSeconds cRelDir `shouldBe` Just 5
          cmdCwd cAbsDir `shouldBe` Just (osFromText "/tmp/other")
          cmdTimeoutSeconds cAbsDir `shouldBe` Just 15
        other -> expectationFailure ("expected 3 commands, got: " <> show (length other))

    it "runs a scoped MonadShell workflow in a custom zero-IO ReaderT carrying (Runner, ShellScope) (no ShellT)" $ do
      let workflow :: (MonadShell m) => Text -> m (Either CmdError (Text, Bool, Maybe OsPath))
          workflow ref = runExceptT $
            withCwd "/repo" $
              withCwd "packages" $
                withDefaultEnv "GIT_TERMINAL_PROMPT" "0" $ do
                  cwdNow <- currentCwd
                  sha <- runWith id [cmd|git rev-parse {ref}|]
                  ok <- checkWith id [cmd|git merge-base --is-ancestor {sha} HEAD|]
                  pure (sha, ok, cwdNow)
          fake c
            | cmdArgsLossy c == ["rev-parse", "main"] = Right (okOut "abc123\n")
            | cmdArgsLossy c == ["merge-base", "--is-ancestor", "abc123", "HEAD"] = Left (CmdFailed (renderCmd c) 1 "" "")
            | otherwise = Left (CmdSpawnError (renderCmd c) "unexpected")
          (res, seen) = runPureShell fake (workflow "main")
          repoPackages = combineOsPath (osFromText "/repo") (osFromText "packages")
      res `shouldBe` Right ("abc123", False, Just repoPackages)
      map cmdArgsLossy seen
        `shouldBe` [ ["rev-parse", "main"]
                   , ["merge-base", "--is-ancestor", "abc123", "HEAD"]
                   ]
      map cmdCwd seen `shouldBe` replicate 2 (Just repoPackages)
      map cmdEnvLossy seen `shouldBe` replicate 2 [("GIT_TERMINAL_PROMPT", Just "0")]

    it "demonstrates set -x traceMiddleware with automatic secret redaction" $ do
      logged <- newIORef ([] :: [Text])
      let sink line = modifyIORef' logged (<> [line])
          runner = traceMiddleware sink (\_ -> pure (Right (okOut "ok\n")))
      runShellT runner $ do
        _ <- tryRun @Text [cmd|git status --short|]
        _ <- tryRun @Text ([cmd|curl -H Bearer:super-secret-token https://example.test|] & secret)
        pure ()
      linesLogged <- readIORef logged
      linesLogged
        `shouldBe` [ "$ git status --short"
                   , "$ curl <redacted>"
                   ]

    it "executes real subprocesses via localProcessRunner (cwd, env, unsetEnv, stdin, check, timeout)" $
      withSystemTempDirectory "shell-spec-" $ \tmpDir -> do
        exe <- getExecutablePath
        canonTmp <- canonicalizePath tmpDir
        runShellT localProcessRunner $ do
          out <- tryRun @Text [cmd|{exe} __hshell_child__ echo hello world|]
          liftIO $ out `shouldBe` Right "hello world"

          pwdOut <- tryRun @Text ([cmd|{exe} __hshell_child__ pwd|] & inDir canonTmp)
          canonPwd <- liftIO $ canonicalizePath (Text.unpack (fromMaybe "" (either (const Nothing) Just pwdOut)))
          liftIO $ canonPwd `shouldBe` canonTmp

          -- End-to-end OsPath output -> inDirOs chaining + NullSeparated [OsPath]
          pwdOs <- tryRun @OsPath ([cmd|{exe} __hshell_child__ pwd|] & inDirText (Text.pack canonTmp))
          case pwdOs of
            Left err -> liftIO $ expectationFailure ("pwdOs failed: " <> show err)
            Right dirOs -> do
              pwdOs2 <- tryRun @OsPath ([cmd|{exe} __hshell_child__ pwd|] & inDirOs dirOs)
              liftIO $ pwdOs2 `shouldBe` Right dirOs

          -- Output-side non-UTF-8 OsPath capture via raw pipe bytes
          let nonUtf8Bytes = BS.pack [0x66, 0x6f, 0x6f, 0xff, 0xfe]
              nonUtf8Os = osFromRawBytes nonUtf8Bytes
          capturedNonUtf8Os <- tryRun @OsPath ([cmd|{exe} __hshell_child__ cat|] & withStdin (nonUtf8Bytes <> "\n"))
          liftIO $ capturedNonUtf8Os `shouldBe` Right nonUtf8Os

          -- Input-side invalid platform OsString fails closed with CmdSpawnError on System.Process
          let invalidOs = mkInvalidPlatformOs
          spawnReject <- tryRun @OsPath [cmd|{exe} __hshell_child__ echo {invalidOs}|]
          liftIO $ case spawnReject of
            Left (CmdSpawnError _ _) -> pure ()
            other -> expectationFailure ("expected fail-closed CmdSpawnError, got: " <> show other)

          nullPaths <- tryRun @(NullSeparated [OsPath]) [cmd|{exe} __hshell_child__ emit-raw null-paths|]
          liftIO $ nullPaths `shouldBe` Right (NullSeparated [osFromText "a\nb", osFromText "c"])

          envOut <-
            tryRun @Text $
              [cmd|{exe} __hshell_child__ env2 SHELL_SPEC_A SHELL_SPEC_B|]
                & withEnv "SHELL_SPEC_A" "alpha"
                & withEnv "SHELL_SPEC_B" "beta"
                & unsetEnv "SHELL_SPEC_B"
          liftIO $ envOut `shouldBe` Right "alpha|unset"

          stdinOut <- tryRun @Text ([cmd|{exe} __hshell_child__ cat|] & withStdin "piped-payload\n")
          liftIO $ stdinOut `shouldBe` Right "piped-payload"

          stdinTextOut <- tryRun @Text ([cmd|{exe} __hshell_child__ cat|] & withStdinText "你好-stdin\n")
          liftIO $ stdinTextOut `shouldBe` Right "你好-stdin"

          -- >256KB bidirectional stdin/stdout round-trip: would deadlock OS pipe buffers if stdin were synchronous
          let bigPayload = BS.replicate (256 * 1024) 0x61
          bigOut <- tryRun @BS.ByteString ([cmd|{exe} __hshell_child__ cat|] & withStdin bigPayload & withTimeout 5)
          liftIO $ bigOut `shouldBe` Right bigPayload

          -- Large stdin into an early-exiting process must absorb broken pipe cleanly
          epipeOk <- tryCheck ([cmd|{exe} __hshell_child__ exit 0|] & withStdin bigPayload & withTimeout 5)
          liftIO $ epipeOk `shouldBe` Right True

          okTrue <- tryCheck [cmd|{exe} __hshell_child__ exit 0|]
          okFalse <- tryCheck [cmd|{exe} __hshell_child__ exit 1|]
          okIgnoredFalse <- tryCheck ([cmd|{exe} __hshell_child__ exit 1|] & ignoreStatus)
          maybeOk <- tryRunMaybe @Text [cmd|{exe} __hshell_child__ echo hi|]
          maybeFail <- tryRunMaybe @Text [cmd|{exe} __hshell_child__ exit 1|]
          liftIO $ okTrue `shouldBe` Right True
          liftIO $ okFalse `shouldBe` Right False
          liftIO $ okIgnoredFalse `shouldBe` Right False
          liftIO $ maybeOk `shouldBe` Right (Just "hi")
          liftIO $ maybeFail `shouldBe` Right Nothing

          timedOut <- tryRun @() ([cmd|{exe} __hshell_child__ sleep 10|] & withTimeout 1)
          liftIO $ case timedOut of
            Left (CmdTimeout _ 1) -> pure ()
            other -> expectationFailure ("expected CmdTimeout 1, got: " <> show other)

    it "supports orthogonal StdioConfig modifiers, runLive, and runInteractive (pure & real subprocesses)" $
      withSystemTempDirectory "shell-stdio-" $ \tmpDir -> do
        exe <- getExecutablePath
        -- Pure verification of orthogonal composition: runLive, runInteractive, inheritStdin/Stdout/Stderr
        let pureWorkflow :: (MonadShell m) => m (Either CmdError ())
            pureWorkflow = runExceptT $ do
              run_ [cmd|step0|]
              runLive [cmd|step1|]
              runInteractive [cmd|step2|]
              run_ ([cmd|step3|] & inheritStdin & inheritStderr)
              run_ ([cmd|step4|] & inheritStdout)
              run_ ([cmd|step5|] & inheritOutput & captureStdio)
            (pureRes, pureSeen) = runPureShell (\_ -> Right (okOut "")) pureWorkflow
        pureRes `shouldBe` Right ()
        map cmdStdio pureSeen
          `shouldBe` [ defaultStdioConfig
                     , StdioConfig False True True
                     , StdioConfig True True True
                     , StdioConfig True False True
                     , StdioConfig False True False
                     , defaultStdioConfig
                     ]

        -- Real subprocesses: inheritStderr and inheritStdin & inheritStderr capture stdout cleanly
        let outFile = tmpDir </> "live-stdin.txt"
            ttyFile = tmpDir </> "tty-stdin.txt"
        res <- sh $ do
          outStderr <- run @CmdOutput ([cmd|{exe} __hshell_child__ out-err captured-out ""|] & inheritStderr)
          outPicker <- run @CmdOutput ([cmd|{exe} __hshell_child__ out-err picked-out ""|] & inheritStdin & inheritStderr)
          runLive [cmd|{exe} __hshell_child__ exit 0|]
          runLive ([cmd|{exe} __hshell_child__ write-stdin {outFile}|] & withStdinText "from-live-stdin")
          runInteractive [cmd|{exe} __hshell_child__ exit 0|]
          runInteractive ([cmd|{exe} __hshell_child__ write-stdin {ttyFile}|] & withStdinText "from-tty-stdin")
          pure (outStderr, outPicker)
        res `shouldBe` Right (CmdOutput 0 "captured-out" BS.empty, CmdOutput 0 "picked-out" BS.empty)
        BS.readFile outFile `shouldReturn` "from-live-stdin"
        BS.readFile ttyFile `shouldReturn` "from-tty-stdin"

        -- Non-zero exit and timeout still work cleanly in InheritOutput and InheritStdio
        liveFail <- sh (runLive [cmd|{exe} __hshell_child__ exit 1|])
        liveFail `shouldSatisfy` isLeft
        ttyFail <- sh (runInteractive [cmd|{exe} __hshell_child__ exit 1|])
        ttyFail `shouldSatisfy` isLeft
        ttyTimeout <- sh (runInteractive ([cmd|{exe} __hshell_child__ sleep 10|] & withTimeout 1))
        case ttyTimeout of
          Left (ShellCmdError (CmdTimeout _ 1)) -> pure ()
          other -> expectationFailure ("expected ShellCmdError (CmdTimeout _ 1) for inheritStdio, got: " <> show other)

    it "supports composable observability middlewares around localProcessRunner" $
      withSystemTempDirectory "shell-obs-" $ \root -> do
        exe <- getExecutablePath
        eventsRef <- newIORef ([] :: [(Text, Int)])
        let exitOf (Left (CmdFailed _ ec _ _)) = ec
            exitOf (Left _) = -1
            exitOf (Right o) = outExitCode o
            auditMiddleware :: Middleware IO
            auditMiddleware next c = do
              res <- next c
              modifyIORef' eventsRef (<> [(renderCmd c, exitOf res)])
              pure res
            runner = composeMiddleware [auditMiddleware] localProcessRunner
        res <- runShellT runner $ do
          a <- tryRun @Text ([cmd|{exe} __hshell_child__ echo observed-shell|] & inDir root & withTimeout 15)
          let bigText = Text.replicate (16 * 1024) "abcdefgh"
          b <- tryRun @Text ([cmd|{exe} __hshell_child__ cat|] & inDir root & withStdinText bigText & withTimeout 15)
          pure (a, b == Right bigText)
        res `shouldBe` (Right "observed-shell", True)
        events <- readIORef eventsRef
        map snd events `shouldBe` [0, 0]
        length events `shouldBe` 2

    it "supports running ShellT inside existing MonadIO stacks via runShell with MonadReader/MonadError passthrough" $
      withSystemTempDirectory "shell-runshell-" $ \root -> do
        exe <- getExecutablePath
        canonRoot <- canonicalizePath root
        let appSuccess :: ReaderT Text (ExceptT Text IO) Text
            appSuccess = runShell $ withCwd canonRoot $ withDefaultTimeout 15 $ do
              tag <- ask
              runWith_ formatCmdError [cmd|{exe} __hshell_child__ exit 0|]
              out <- runWith @Text formatCmdError [cmd|{exe} __hshell_child__ echo {tag}|]
              cwdOut <- runWith @Text formatCmdError [cmd|{exe} __hshell_child__ pwd|]
              pure (out <> "|" <> cwdOut)
            appFail :: ReaderT Text (ExceptT Text IO) ()
            appFail = runShell (runWith_ formatCmdError [cmd|{exe} __hshell_child__ exit 1|])
            directCmdErr :: ExceptT CmdError IO Text
            directCmdErr = runShell $ do
              run_ [cmd|{exe} __hshell_child__ exit 0|]
              run @Text [cmd|{exe} __hshell_child__ echo direct-cmderr|]
        runExceptT (runReaderT appSuccess "from-reader")
          `shouldReturn` Right ("from-reader|" <> Text.pack canonRoot)
        failed <- runExceptT (runReaderT appFail "x")
        failed `shouldSatisfy` isLeft
        runExceptT directCmdErr `shouldReturn` Right "direct-cmderr"
        runShell (tryRun @Text [cmd|{exe} __hshell_child__ echo ok|]) `shouldReturn` Right "ok"
        tryFail <- runShell (tryRun @() [cmd|{exe} __hshell_child__ exit 1|])
        tryFail `shouldSatisfy` isLeft
        -- One-shot shRun executes a single Cmd directly in MonadIO and returns Either CmdError a
        shRun @Text [cmd|{exe} __hshell_child__ echo oneshot|] `shouldReturn` Right "oneshot"
        shRunFail <- shRun @() [cmd|{exe} __hshell_child__ exit 3|]
        case shRunFail of
          Left (CmdFailed _ 3 _ _) -> pure ()
          other -> expectationFailure ("expected CmdFailed 3 from shRun, got: " <> show other)
        -- Custom AppError implementing AsCmdError & AsFsError calls run and Shell.FS directly
        let customErrApp :: ExceptT CustomAppErr IO Text
            customErrApp = runShell $ withCwd canonRoot $ do
              FS.writeText "custom.txt" "via-as-error"
              out <- run @Text [cmd|{exe} __hshell_child__ cat-file custom.txt|]
              pure out
        runExceptT customErrApp `shouldReturn` Right "via-as-error"
        customFsFail <- runExceptT (runShell (withCwd canonRoot (FS.readText "absent.txt")) :: ExceptT CustomAppErr IO Text)
        case customFsFail of
          Left (CustomFsErr err) -> FS.fsOp err `shouldBe` "readText"
          other -> expectationFailure ("expected CustomFsErr, got: " <> show other)
        customCmdFail <- runExceptT (runShell (run_ [cmd|{exe} __hshell_child__ exit 7|]) :: ExceptT CustomAppErr IO ())
        case customCmdFail of
          Left (CustomCmdErr (CmdFailed _ 7 _ _)) -> pure ()
          other -> expectationFailure ("expected CustomCmdErr (CmdFailed _ 7), got: " <> show other)
        -- CmdError, FsError, and ShellError implement Exception with formatted displayException
        let sampleCmdErr = CmdSpawnError "tool" "not found"
            sampleFsErr = FS.FsError "readBytes" (osFromText "missing.txt") "no such file"
            sampleShCmdErr = ShellCmdError sampleCmdErr
            sampleShFsErr = ShellFsError sampleFsErr
        displayException sampleCmdErr `shouldBe` Text.unpack (formatCmdError sampleCmdErr)
        displayException sampleFsErr `shouldBe` Text.unpack (FS.formatFsError sampleFsErr)
        displayException sampleShCmdErr `shouldBe` Text.unpack (formatShellError sampleShCmdErr)
        displayException sampleShFsErr `shouldBe` Text.unpack (formatShellError sampleShFsErr)

    it "preserves lexical precedence (per-command > inner scope > outer scope) across sh and custom mySh" $
      withSystemTempDirectory "shell-scope-" $ \root -> do
        exe <- getExecutablePath
        let dirA = root </> "a"
            dirB = root </> "b"
        createDirectory dirA
        createDirectory dirB
        canonA <- canonicalizePath dirA
        canonB <- canonicalizePath dirB

        -- Real subprocess test using sh $ withCwd ... $ withDefaultEnv ...
        res <-
          sh $
            withCwd canonA $
              withDefaultEnv "SHELL_SCOPE_VAR" "outer" $
                withDefaultTimeout 15 $ do
                  p1 <- run @Text [cmd|{exe} __hshell_child__ pwd|]
                  e1 <- run @Text [cmd|{exe} __hshell_child__ env SHELL_SCOPE_VAR|]
                  (p2, e2, p3, e3) <-
                    withCwd canonB $
                      withDefaultEnv "SHELL_SCOPE_VAR" "inner" $ do
                        innerPwd <- run @Text [cmd|{exe} __hshell_child__ pwd|]
                        innerEnv <- run @Text [cmd|{exe} __hshell_child__ env SHELL_SCOPE_VAR|]
                        overridePwd <- run @Text ([cmd|{exe} __hshell_child__ pwd|] & inDir canonA)
                        overrideEnv <-
                          run @Text
                            ( [cmd|{exe} __hshell_child__ env SHELL_SCOPE_VAR|]
                                & withEnv "SHELL_SCOPE_VAR" "cmd"
                            )
                        pure (innerPwd, innerEnv, overridePwd, overrideEnv)
                  -- Leaving inner scope restores outer cwd & env automatically
                  p4 <- run @Text [cmd|{exe} __hshell_child__ pwd|]
                  e4 <- run @Text [cmd|{exe} __hshell_child__ env SHELL_SCOPE_VAR|]
                  -- withDefaultUnsetEnv removes outer env while per-command withEnv can restore it
                  (u1, u2) <-
                    withDefaultUnsetEnv "SHELL_SCOPE_VAR" $ do
                      unsetVal <- run @Text [cmd|{exe} __hshell_child__ env SHELL_SCOPE_VAR|]
                      resetVal <-
                        run @Text
                          ( [cmd|{exe} __hshell_child__ env SHELL_SCOPE_VAR|]
                              & withEnv "SHELL_SCOPE_VAR" "restored"
                          )
                      pure (unsetVal, resetVal)
                  pure (p1, e1, p2, e2, p3, e3, p4, e4, u1, u2)
        case res of
          Left err -> expectationFailure ("sh scoped test failed: " <> show err)
          Right (p1, e1, p2, e2, p3, e3, p4, e4, u1, u2) -> do
            canonP1 <- canonicalizePath (Text.unpack p1)
            canonP2 <- canonicalizePath (Text.unpack p2)
            canonP3 <- canonicalizePath (Text.unpack p3)
            canonP4 <- canonicalizePath (Text.unpack p4)
            canonP1 `shouldBe` canonA
            e1 `shouldBe` "outer"
            canonP2 `shouldBe` canonB
            e2 `shouldBe` "inner"
            canonP3 `shouldBe` canonA
            e3 `shouldBe` "cmd"
            canonP4 `shouldBe` canonA
            e4 `shouldBe` "outer"
            u1 `shouldBe` "unset"
            u2 `shouldBe` "restored"

        -- Pure custom mySh (ReaderT + ExceptT + ShellT) with withSecretScope & withDefaultTimeout
        seenRef <- newIORef ([] :: [Cmd])
        let mySh :: ReaderT () (ExceptT Text (ShellT IO)) a -> IO (Either Text a)
            mySh action =
              runShellT
                (\c -> modifyIORef' seenRef (<> [c]) >> pure (Right (okOut "ok\n")))
                (runExceptT (runReaderT action ()))
        customRes <-
          mySh $
            withCwd canonA $
              withDefaultTimeout 30 $
                withSecretScope $ do
                  a <- runWith @Text formatCmdError [cmd|curl -H Bearer:tok|]
                  b <- runWith @Text formatCmdError ([cmd|curl -H Bearer:tok2|] & withTimeout 5)
                  pure (a, b)
        customRes `shouldBe` Right ("ok", "ok")
        seen <- readIORef seenRef
        map cmdTimeoutSeconds seen `shouldBe` [Just 30, Just 5]
        map renderCmd seen `shouldBe` ["curl <redacted>", "curl <redacted>"]

  describe "combineOsPath, nested relative withCwd & Shell.FS" $ do
    prop "combineOsPath joins relative paths associatively, overrides on absolute, and preserves raw bytes" $
      \(NonUtf8LineBytes rawSeg) ->
        if Info.os == "mingw32"
          then
            let base = osFromText "C:\\abs\\repo"
                baseSlash = osFromText "C:\\abs\\repo\\"
                rel1 = osFromText "packages"
                rel2 = osFromText "app"
                absDrive = osFromText "D:\\other"
                rooted = osFromText "\\logs"
                driveRel = osFromText "D:logs"
                bareDrive = osFromText "D:"
                absUnc = osFromText "\\\\server\\share"
                invalidWin = mkInvalidPlatformOs
             in combineOsPath base (combineOsPath rel1 rel2) === combineOsPath (combineOsPath base rel1) rel2
                  .&&. combineOsPath base rel1 === combineOsPath baseSlash rel1
                  .&&. combineOsPath base absDrive === absDrive
                  .&&. combineOsPath base rooted === osFromText "C:\\logs"
                  .&&. combineOsPath base driveRel === driveRel
                  .&&. combineOsPath bareDrive rel1 === osFromText "D:packages"
                  .&&. combineOsPath base absUnc === absUnc
                  .&&. combineOsPath base (osFromText "") === base
                  .&&. combineOsPath (osFromText "") rel1 === rel1
                  .&&. isLeft (osToText (combineOsPath base invalidWin))
          else
            let base = osFromText "/abs/repo"
                baseSlash = osFromText "/abs/repo/"
                rel1 = osFromText "packages"
                rel2 = osFromText "app"
                absOverride = osFromText "/tmp/other"
                cleanSeg =
                  let stripped = BS.filter (/= 0x2f) rawSeg
                   in if BS.null stripped then BS.pack [0x61] else stripped
                nonUtf8Seg = osFromRawBytes cleanSeg
             in combineOsPath base (combineOsPath rel1 rel2) === combineOsPath (combineOsPath base rel1) rel2
                  .&&. combineOsPath base rel1 === combineOsPath baseSlash rel1
                  .&&. combineOsPath base absOverride === absOverride
                  .&&. combineOsPath base (osFromText "") === base
                  .&&. combineOsPath (osFromText "") rel1 === rel1
                  .&&. combineOsPath base nonUtf8Seg === osFromRawBytes ("/abs/repo/" <> cleanSeg)

    it "resolves nested relative withCwd and relative inDir against enclosing withCwd scopes" $
      withSystemTempDirectory "shell-relcwd-" $ \root -> do
        exe <- getExecutablePath
        let pkgDir = root </> "packages"
            appDir = pkgDir </> "app"
            otherDir = root </> "other"
        createDirectory pkgDir
        createDirectory appDir
        createDirectory otherDir
        canonRoot <- canonicalizePath root
        canonApp <- canonicalizePath appDir
        canonOther <- canonicalizePath otherDir

        res <-
          sh $
            withCwd canonRoot $
              withCwd "packages" $ do
                curPkg <- currentCwd
                pNested <- withCwd "app" (run @Text [cmd|{exe} __hshell_child__ pwd|])
                pPerCmdRel <- run @Text ([cmd|{exe} __hshell_child__ pwd|] & inDir "app")
                pPerCmdAbs <- run @Text ([cmd|{exe} __hshell_child__ pwd|] & inDir canonOther)
                pScopeAbs <- withCwd canonOther (run @Text [cmd|{exe} __hshell_child__ pwd|])
                pure (curPkg, pNested, pPerCmdRel, pPerCmdAbs, pScopeAbs)
        case res of
          Left err -> expectationFailure ("nested relative withCwd failed: " <> show err)
          Right (curPkg, pNested, pPerCmdRel, pPerCmdAbs, pScopeAbs) -> do
            curPkg `shouldBe` Just (osFromText (Text.pack (canonRoot </> "packages")))
            canonicalizePath (Text.unpack pNested) `shouldReturn` canonApp
            canonicalizePath (Text.unpack pPerCmdRel) `shouldReturn` canonApp
            canonicalizePath (Text.unpack pPerCmdAbs) `shouldReturn` canonOther
            canonicalizePath (Text.unpack pScopeAbs) `shouldReturn` canonOther

    it "executes Shell.FS operations relative to active withCwd with structured FsError handling" $
      withSystemTempDirectory "shell-fs-" $ \root -> do
        exe <- getExecutablePath
        canonRoot <- canonicalizePath root
        -- Run FS and shell commands seamlessly together inside a single sh $ withCwd block
        res <-
          sh $
            withCwd canonRoot $ do
              -- Missing file returns Left FsError via tryFs (never leaks IOException)
              missing <- FS.tryFs (FS.readText "does-not-exist.txt")
              liftIO $ missing `shouldSatisfy` isLeft

              -- Write inside nested relative withCwd and immediately read via child helper
              (catOut, existsFile, existsDir, entries, copiedText, badUtf8Res, existsAfterRemove) <-
                withCwd "packages/app" $ do
                  FS.writeText "VERSION" "1.2.3\n"
                  catVersion <- run @Text [cmd|{exe} __hshell_child__ cat-file VERSION|]
                  ef <- FS.fileExists "VERSION"
                  ed <- FS.dirExists "."
                  FS.createDir "nested/sub"
                  FS.copyFile "VERSION" "nested/sub/VERSION.bak"
                  FS.writeBytes "raw.bin" (BS.pack [0xff, 0xfe, 0x00])
                  badUtf8 <- FS.tryFs (FS.readText "raw.bin")
                  copied <- FS.readText "nested/sub/VERSION.bak"
                  dirEntries <- FS.listDir "."
                  FS.removePath "nested"
                  FS.removePath "never-existed"
                  stillThere <- FS.pathExists "nested"
                  pure (catVersion, ef, ed, dirEntries, copied, badUtf8, stillThere)

              -- Verify absolute path bypasses withCwd
              let absTarget = canonRoot </> "top.txt"
              withCwd "packages/app" $ FS.writeText absTarget "at-root"
              topExists <- FS.fileExists "top.txt"

              pure (catOut, existsFile, existsDir, entries, copiedText, badUtf8Res, existsAfterRemove, topExists)

        case res of
          Left err -> expectationFailure ("Shell.FS sh block failed: " <> show err)
          Right (catOut, existsFile, existsDir, entries, copiedText, badUtf8Res, existsAfterRemove, topExists) -> do
            catOut `shouldBe` "1.2.3"
            existsFile `shouldBe` True
            existsDir `shouldBe` True
            entries `shouldBe` map osFromText ["VERSION", "nested", "raw.bin"]
            copiedText `shouldBe` "1.2.3\n"
            badUtf8Res `shouldSatisfy` isLeft
            existsAfterRemove `shouldBe` False
            topExists `shouldBe` True

        -- Direct FS failure inside sh produces Left (ShellFsError ...)
        fsFailRes <- sh $ withCwd canonRoot $ FS.readText "never-created.txt"
        case fsFailRes of
          Left (ShellFsError err) -> FS.fsOp err `shouldBe` "readText"
          other -> expectationFailure ("expected Left ShellFsError, got: " <> show other)

        -- Verify fsWith maps FsError cleanly into a custom domain error type
        let customApp :: ExceptT Text (ShellT IO) Text
            customApp =
              withCwd canonRoot $
                FS.fsWith FS.formatFsError (FS.readText "missing.txt")
        mappedErr <- runShellT localProcessRunner (runExceptT customApp)
        mappedErr `shouldSatisfy` isLeft

    it "creates and cleans up temporary directories with Shell.FS.withTempDir on normal exit, ShellError, and IO exception" $ do
      exe <- getExecutablePath

      -- Normal exit: dir exists inside block, removed after block
      dirRef1 <- newIORef ("" :: FilePath)
      res1 <- sh $ FS.withTempDir "hshell-test-" $ \tmpDir -> do
        liftIO (writeIORef dirRef1 tmpDir)
        withCwd tmpDir $ do
          FS.writeText "nested/hello.txt" "world"
          run @Text [cmd|{exe} __hshell_child__ cat-file nested/hello.txt|]
      res1 `shouldBe` Right "world"
      d1 <- readIORef dirRef1
      doesDirectoryExist d1 `shouldReturn` False

      -- ExceptT ShellError short-circuit: still cleans up temp dir
      dirRef2 <- newIORef ("" :: FilePath)
      res2 <- sh $ FS.withTempDirOs "hshell-fail-" $ \tmpOs -> do
        liftIO (writeIORef dirRef2 (Text.unpack (osToTextLossy tmpOs)))
        withCwdOs tmpOs $ do
          FS.writeText "marker.txt" "x"
          run_ [cmd|{exe} __hshell_child__ exit 1|]
      res2 `shouldSatisfy` isLeft
      d2 <- readIORef dirRef2
      doesDirectoryExist d2 `shouldReturn` False

      -- Synchronous IO exception: still cleans up temp dir
      dirRef3 <- newIORef ("" :: FilePath)
      exRes <- try @SomeException $
        sh $ FS.withTempDir "hshell-ex-" $ \tmpDir -> do
          liftIO (writeIORef dirRef3 tmpDir)
          liftIO (ioError (userError "abort") :: IO ())
      exRes `shouldSatisfy` isLeft
      d3 <- readIORef dirRef3
      doesDirectoryExist d3 `shouldReturn` False

  describe "Cross-platform non-UTF integration tests (Linux, macOS, Windows)" $ do
    it "handles non-UTF-8 and GBK/CP936 subprocess stdout consistently across platforms" $ do
      exe <- getExecutablePath
      runShellT localProcessRunner $ do
        -- 1. Raw non-UTF-8 bytes [0x66, 0x6f, 0x6f, 0xff, 0xfe, 0x0a]
        badText <- tryRun @Text [cmd|{exe} __hshell_child__ emit-raw non-utf8|]
        badLines <- tryRun @[Text] [cmd|{exe} __hshell_child__ emit-raw non-utf8|]
        rawBytes <- tryRun @BS.ByteString [cmd|{exe} __hshell_child__ emit-raw non-utf8|]
        lossyOut <- tryRun @LossyText [cmd|{exe} __hshell_child__ emit-raw non-utf8|]
        osOut <- tryRun @OsPath [cmd|{exe} __hshell_child__ emit-raw non-utf8|]
        liftIO $ do
          case badText of
            Left (CmdDecodeError _ _) -> pure ()
            other -> expectationFailure ("expected CmdDecodeError for non-UTF-8 Text, got: " <> show other)
          case badLines of
            Left (CmdDecodeError _ _) -> pure ()
            other -> expectationFailure ("expected CmdDecodeError for non-UTF-8 [Text], got: " <> show other)
          rawBytes `shouldBe` Right (BS.pack [0x66, 0x6f, 0x6f, 0xff, 0xfe, 0x0a])
          lossyOut `shouldBe` Right (LossyText "foo\xfffd\xfffd")
          osOut `shouldBe` Right (osFromRawBytes (BS.pack [0x66, 0x6f, 0x6f, 0xff, 0xfe]))

        -- 2. Legacy GBK/CP936 stdout bytes with CRLF ("你好\r\n" in GBK)
        gbkText <- tryRun @Text [cmd|{exe} __hshell_child__ emit-raw gbk|]
        gbkRaw <- tryRun @BS.ByteString [cmd|{exe} __hshell_child__ emit-raw gbk|]
        gbkLossy <- tryRun @LossyText [cmd|{exe} __hshell_child__ emit-raw gbk|]
        liftIO $ do
          case gbkText of
            Left (CmdDecodeError _ _) -> pure ()
            other -> expectationFailure ("expected CmdDecodeError for GBK Text, got: " <> show other)
          gbkRaw `shouldBe` Right (BS.pack [0xc4, 0xe3, 0xba, 0xc3, 0x0d, 0x0a])
          case gbkLossy of
            Right (LossyText txt) -> txt `shouldSatisfy` Text.isInfixOf "\xfffd"
            other -> expectationFailure ("expected LossyText with replacement chars, got: " <> show other)

        -- 3. CRLF line splitting works identically on all platforms
        crlfLines <- tryRun @[Text] [cmd|{exe} __hshell_child__ emit-raw crlf-lines|]
        liftIO $ crlfLines `shouldBe` Right ["one", "two", "three"]

    it "handles invalid platform OsString and NUL inputs safely (POSIX & Windows)" $ do
      exe <- getExecutablePath
      let badOs = mkInvalidPlatformOs
          nulOs = osFromText "foo\0bar"
      osToText badOs `shouldSatisfy` isLeft
      osToTextLossy badOs `shouldSatisfy` Text.isInfixOf "\xfffd"

      runShellT localProcessRunner $ do
        -- Argv rejects invalid platform OsString (non-UTF-8 on POSIX, lone UTF-16 surrogate on Windows)
        rejArg <- tryRun @() [cmd|{exe} __hshell_child__ echo {badOs}|]
        liftIO $ case rejArg of
          Left (CmdSpawnError _ _) -> pure ()
          other -> expectationFailure ("expected CmdSpawnError for invalid OsString arg, got: " <> show other)

        -- Embedded NUL fails closed everywhere (arg, cwd, env, Shell.FS)
        rejNulArg <- tryRun @() [cmd|{exe} __hshell_child__ echo {nulOs}|]
        rejNulCwd <- tryRun @() ([cmd|{exe} __hshell_child__ pwd|] & inDirOs nulOs)
        rejNulEnv <- tryRun @() ([cmd|{exe} __hshell_child__ env BAD|] & withEnvOs (osFromText "BAD") nulOs)
        rejNulFs <- FS.tryFs (FS.readBytesOs nulOs)
        liftIO $ do
          rejNulArg `shouldSatisfy` isLeft
          rejNulCwd `shouldSatisfy` isLeft
          rejNulEnv `shouldSatisfy` isLeft
          rejNulFs `shouldSatisfy` isLeft

        if Info.os == "mingw32"
          then do
            -- Windows: lone UTF-16 surrogate fails closed on cwd, env, and Shell.FS
            rejCwd <- tryRun @() ([cmd|{exe} __hshell_child__ pwd|] & inDirOs badOs)
            rejEnv <- tryRun @() ([cmd|{exe} __hshell_child__ env BAD|] & withEnvOs (osFromText "BAD") badOs)
            rejFs <- FS.tryFs (FS.readBytesOs badOs)
            liftIO $ do
              case rejCwd of
                Left (CmdSpawnError _ _) -> pure ()
                other -> expectationFailure ("expected CmdSpawnError for lone surrogate cwd, got: " <> show other)
              case rejEnv of
                Left (CmdSpawnError _ _) -> pure ()
                other -> expectationFailure ("expected CmdSpawnError for lone surrogate env, got: " <> show other)
              rejFs `shouldSatisfy` isLeft
          else do
            -- POSIX: env round-trips raw non-UTF-8 bytes losslessly via GHC's filesystem encoding
            rawEnv <- tryRun @BS.ByteString ([cmd|{exe} __hshell_child__ env BAD|] & withEnvOs (osFromText "BAD") badOs)
            liftIO $ rawEnv `shouldBe` Right (BS.pack [0x66, 0x6f, 0x6f, 0xff, 0xfe])

    it "round-trips Unicode (CJK) paths, env, and files across platforms (and fails closed for non-ASCII argv under LC_ALL=C)" $
      withSystemTempDirectory "shell-unicode-" $ \root -> do
        exe <- getExecutablePath
        -- Shell.FS, withCwd, and withEnv work with Unicode (CJK) even under Linux LC_ALL=C!
        res <- sh $ withCwd root $ do
          FS.writeText "中文目录/测试.txt" "你好世界\n"
          withCwd "中文目录" $ do
            fromFs <- FS.readText "测试.txt"
            fromEnv <- run @Text ([cmd|{exe} __hshell_child__ env GREETING|] & withEnv "GREETING" "你好")
            pure (fromFs, fromEnv)
        res `shouldBe` Right ("你好世界\n", "你好")

        -- Subprocess argv encoding: succeeds when active foreign encoding supports UTF-8 (or on Windows),
        -- and fails closed with CmdSpawnError under ASCII foreign encoding (e.g. Linux LC_ALL=C).
        canEncodeUtf8Arg <-
          if Info.os == "mingw32"
            then pure True
            else do
              enc <- getForeignEncoding
              r <- try @IOException (Foreign.withCString enc "测试.txt" BS.packCString)
              pure (r == Right (Text.encodeUtf8 "测试.txt"))
        procRes <-
          sh $
            withCwd root $
              withCwd "中文目录" $
                run @Text [cmd|{exe} __hshell_child__ cat-file 测试.txt|]
        if canEncodeUtf8Arg
          then procRes `shouldBe` Right "你好世界"
          else case procRes of
            Left (ShellCmdError (CmdSpawnError _ detail)) ->
              detail `shouldSatisfy` Text.isInfixOf "foreign encoding"
            other ->
              expectationFailure ("expected ShellCmdError (CmdSpawnError ...) under ASCII foreign encoding, got: " <> show other)

    it "captures real on-disk non-UTF-8 Linux filenames losslessly via find -print0, reads them via Shell.FS, and fails closed on argv re-spawn" $
      when (Info.os /= "mingw32") $
        withSystemTempDirectory "shell-linux-nonutf8-" $ \root -> do
          exe <- getExecutablePath
          let pyScript =
                "import os, sys; p = os.fsencode(sys.argv[1]) + b'/bad_\\xff\\xfe.txt'; open(p, 'wb').write(b'ok')" :: Text
          created <- sh $ check [cmd|python3 -c {pyScript} {root}|]
          case created of
            Right True -> do
              -- On Linux (ext4/tmpfs), the raw non-UTF-8 file exists on disk!
              runShellT localProcessRunner $ do
                found <- tryRun @(NullSeparated [OsPath]) [cmd|find {root} -mindepth 1 -maxdepth 1 -print0|]
                let expectedName = osFromRawBytes "bad_\xff\xfe.txt"
                    expectedOs = osFromRawBytes (Text.encodeUtf8 (Text.pack root) <> "/bad_\xff\xfe.txt")
                liftIO $ found `shouldBe` Right (NullSeparated [expectedOs])

                badText <- tryRun @Text [cmd|find {root} -mindepth 1 -maxdepth 1 -print0|]
                liftIO $ case badText of
                  Left (CmdDecodeError _ _) -> pure ()
                  other -> expectationFailure ("expected CmdDecodeError on non-UTF-8 filename, got: " <> show other)

                -- Shell.FS reads, queries, and lists real on-disk non-UTF-8 Linux files losslessly
                -- (even under LC_ALL=C)!
                exists <- FS.fileExistsOs expectedOs
                bytes <- FS.tryFs (FS.readBytesOs expectedOs)
                entries <- FS.tryFs (FS.listDirOs (osFromText (Text.pack root)))
                liftIO $ do
                  exists `shouldBe` True
                  bytes `shouldBe` Right "ok"
                  entries `shouldBe` Right [expectedName]

                -- Passing captured non-UTF-8 OsPath back into System.Process argv still fails closed
                rejSpawn <- tryRun @() [cmd|{exe} __hshell_child__ echo {expectedOs}|]
                liftIO $ case rejSpawn of
                  Left (CmdSpawnError _ _) -> pure ()
                  other -> expectationFailure ("expected CmdSpawnError when spawning non-UTF-8 OsPath, got: " <> show other)
            Right False ->
              -- macOS APFS rejects invalid UTF-8 filenames at the kernel level (EILSEQ);
              -- on Linux this MUST NOT fail.
              when (Info.os == "linux") $
                expectationFailure "Linux filesystem failed to create raw non-UTF-8 filename"
            Left err ->
              when (Info.os == "linux") $
                expectationFailure ("python3 helper failed on Linux: " <> show err)

  describe "Safety, resource-cleanup & edge-case regressions" $ do
    it "drains excess output without deadlocking when exceeding withMaxBytes and truncates to prefix" $ do
      exe <- getExecutablePath
      let bigPayload = BS.replicate (256 * 1024) 0x78 -- 256 KiB of 'x'
      res <-
        sh $
          run @CmdOutput
            ([cmd|{exe} __hshell_child__ cat|] & withStdin bigPayload & withMaxBytes 8 & withTimeout 10)
      res `shouldBe` Right (CmdOutput 0 "xxxxxxxx" BS.empty)
      resZero <-
        sh $
          run @CmdOutput
            ([cmd|{exe} __hshell_child__ cat|] & withStdin bigPayload & withMaxBytes 0 & withTimeout 10)
      resZero `shouldBe` Right (CmdOutput 0 BS.empty BS.empty)

    it "redacts arguments in CmdDecodeError under withSecretScope" $ do
      let secretTok = "SUPER_SECRET_TOKEN_42" :: Text
          (resUtf8, _) =
            runPureShell (\_ -> Right (CmdOutput 0 (BS.pack [0xff, 0xfe]) BS.empty)) $
              withSecretScope (tryRun @Text [cmd|tool --token {secretTok}|])
          (resJson, _) =
            runPureShell (\_ -> Right (CmdOutput 0 "not-json" BS.empty)) $
              withSecretScope (tryRun @Value [cmd|tool --token {secretTok}|])
      case resUtf8 of
        Left (CmdDecodeError rendered _) -> do
          rendered `shouldNotSatisfy` Text.isInfixOf secretTok
          rendered `shouldSatisfy` Text.isInfixOf "<redacted>"
        other -> expectationFailure ("expected redacted CmdDecodeError for UTF-8, got: " <> show other)
      case resJson of
        Left (CmdDecodeError rendered _) -> do
          rendered `shouldNotSatisfy` Text.isInfixOf secretTok
          rendered `shouldSatisfy` Text.isInfixOf "<redacted>"
        other -> expectationFailure ("expected redacted CmdDecodeError for JSON, got: " <> show other)

    it "enforces non-zero exit status in FromResult even for custom runners returning raw CmdOutput" $ do
      let (resUnit, _) = runPureShell (\_ -> Right (CmdOutput 1 "out" "err")) (tryRun @() [cmd|tool|])
          (resText, _) = runPureShell (\_ -> Right (CmdOutput 1 "out" "err")) (tryRun @Text [cmd|tool|])
          (resIgnored, _) =
            runPureShell (\_ -> Right (CmdOutput 1 "out" "err")) $
              tryRun @CmdOutput ([cmd|tool|] & ignoreStatus)
      case resUnit of
        Left (CmdFailed _ 1 "out" "err") -> pure ()
        other -> expectationFailure ("expected CmdFailed for (), got: " <> show other)
      case resText of
        Left (CmdFailed _ 1 "out" "err") -> pure ()
        other -> expectationFailure ("expected CmdFailed for Text, got: " <> show other)
      resIgnored `shouldBe` Right (CmdOutput 1 "out" "err")

    it "rejects empty path in Shell.FS destructive operations instead of deleting active withCwd" $
      withSystemTempDirectory "hshell-empty-rm-" $ \repo -> do
        res <- sh $ withCwd repo $ do
          FS.writeText "sentinel.txt" "keep-me"
          rmRes <- FS.tryFs (FS.removePath "")
          existsEmpty <- FS.pathExists ""
          sentinel <- FS.readText "sentinel.txt"
          pure (rmRes, existsEmpty, sentinel)
        case res of
          Right (Left err, existsEmpty, sentinel) -> do
            FS.fsOp err `shouldBe` "removePath"
            existsEmpty `shouldBe` False
            sentinel `shouldBe` "keep-me"
          other -> expectationFailure ("unexpected empty removePath result: " <> show other)

    it "validates withTempDir prefix, returns absolute path, and sets private 0700 mode on POSIX" $ do
      badSep <- try @IOException (sh $ FS.withTempDir "../escape-" (\_ -> pure ()))
      badSep `shouldSatisfy` isLeft
      badAbs <- try @IOException (sh $ FS.withTempDir "/tmp/escape-" (\_ -> pure ()))
      badAbs `shouldSatisfy` isLeft
      res <- sh $ FS.withTempDir "hshell-priv-" $ \dir -> do
        liftIO $ isAbsolute dir `shouldBe` True
#ifndef mingw32_HOST_OS
        st <- liftIO (getFileStatus dir)
        liftIO $ (fileMode st Bits..&. 0o777) `shouldBe` 0o700
#endif
        pure ()
      res `shouldBe` Right ()

    it "rejects empty and '='-containing environment variable keys" $ do
      exe <- getExecutablePath
      resEq <- shRun @Text ([cmd|{exe} __hshell_child__ env K|] & withEnv "K=x" "y")
      case resEq of
        Left (CmdSpawnError _ detail) -> detail `shouldSatisfy` Text.isInfixOf "'='"
        other -> expectationFailure ("expected CmdSpawnError for '=' in env key, got: " <> show other)
      resEmpty <- shRun @Text ([cmd|{exe} __hshell_child__ env K|] & withEnv "" "y")
      case resEmpty of
        Left (CmdSpawnError _ detail) -> detail `shouldSatisfy` Text.isInfixOf "empty"
        other -> expectationFailure ("expected CmdSpawnError for empty env key, got: " <> show other)

    it "handles edge-case timeouts (<= 0 fails immediately, maxBound does not overflow)" $ do
      exe <- getExecutablePath
      resZero <- shRun @() ([cmd|{exe} __hshell_child__ exit 0|] & withTimeout 0)
      case resZero of
        Left (CmdTimeout _ 0) -> pure ()
        other -> expectationFailure ("expected immediate CmdTimeout 0, got: " <> show other)
      resMax <- shRun @Text ([cmd|{exe} __hshell_child__ echo ok|] & withTimeout maxBound)
      resMax `shouldBe` Right "ok"

    it "preserves sole empty record in byte list decoders and attributes Shell.FS errors accurately" $
      withSystemTempDirectory "hshell-fs-diag-" $ \root -> do
        let c = mkCmd "tool" []
        fromResult @[OsPath] c (Right (CmdOutput 0 "\n" "")) `shouldBe` Right [osFromText ""]
        fromResult @[Text] c (Right (CmdOutput 0 "\n" "")) `shouldBe` Right [""]
        fromResult @(NullSeparated [OsPath]) c (Right (CmdOutput 0 "\0" "")) `shouldBe` Right (NullSeparated [osFromText ""])
        res <- sh $ withCwd root $ do
          cpErr <- FS.tryFs (FS.copyFile "missing-src.txt" "dst/out.txt")
          dstDirCreated <- FS.dirExists "dst"
          pure (cpErr, dstDirCreated)
        case res of
          Right (Left err, dstDirCreated) -> do
            FS.fsOp err `shouldBe` "copyFile"
            osToTextLossy (FS.fsPath err) `shouldSatisfy` Text.isSuffixOf "missing-src.txt"
            dstDirCreated `shouldBe` False
          other -> expectationFailure ("unexpected copyFile missing-src result: " <> show other)

data CustomAppErr
  = CustomCmdErr CmdError
  | CustomFsErr FS.FsError
  deriving (Eq, Show)

instance AsCmdError CustomAppErr where
  fromCmdError = CustomCmdErr

instance FS.AsFsError CustomAppErr where
  fromFsError = CustomFsErr
