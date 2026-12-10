{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Monad (forM_)
import Control.Monad.Except (runExceptT)
import Control.Monad.Reader (runReaderT)
import Control.Monad.Trans.State.Strict (evalState, modify')
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (dropWhileEnd, isInfixOf, isPrefixOf, stripPrefix)
import Data.Text (Text)
import Data.Text qualified as Text
import Effectful (runPureEff)
import Effectful.Error.Static (runErrorNoCallStack)
import EffectfulAdapter qualified
import FirstCommandExample qualified
import LineCount qualified
import OverviewExample qualified
import ReaderAppExample qualified
import ReleaseTagTest qualified
import Shell
import StageFilesExample qualified
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
import TutorialSnippets qualified
import WordFreq qualified
import WorktreeTest qualified
import WriteVersionExample qualified

main :: IO ()
main = hspec $ do
  describe "Shell.Tutorial code-block sync" $ do
    it "keeps every Haskell code block in src/Shell/Tutorial.hs in sync with compiled test/tutorial modules" $ do
      tutorialSrc <- readFile "src/Shell/Tutorial.hs"
      let blocks = extractBirdBlocks tutorialSrc
      blocks `shouldSatisfy` (not . null)
      compiledSources <-
        traverse
          readFile
          [ "test/tutorial/OverviewExample.hs"
          , "test/tutorial/FirstCommandExample.hs"
          , "test/tutorial/WriteVersionExample.hs"
          , "test/tutorial/StageFilesExample.hs"
          , "test/tutorial/EffectfulAdapter.hs"
          , "test/tutorial/WordFreq.hs"
          , "test/tutorial/LineCount.hs"
          , "test/tutorial/ReaderAppExample.hs"
          , "test/tutorial/WorktreeTest.hs"
          , "test/tutorial/ReleaseTagTest.hs"
          , "test/tutorial/TutorialSnippets.hs"
          ]
      let normalizedFiles = map normalizeForMatch compiledSources
      forM_ blocks $ \(startLine, blockLines) ->
        if isNonCompiledBlock blockLines
          then pure ()
          else do
            let needle = normalizeBlockForMatch blockLines
            if any (needle `isInfixOf`) normalizedFiles
              then pure ()
              else
                expectationFailure $
                  "Tutorial.hs code block at line "
                    <> show startLine
                    <> " is out of sync with test/tutorial/*.hs:\n"
                    <> unlines blockLines

  describe "EffectfulAdapter (effectful-core)" $ do
    it "runs fetchHeadEff purely via runShellPure and captures scoped commands" $ do
      let fake c = case cmdArgsLossy c of
            ["fetch", "--no-tags", "origin"] -> Right (CmdOutput 0 "" "")
            ["rev-parse", "FETCH_HEAD"] -> Right (CmdOutput 0 "deadbeef\n" "")
            _ -> Left (CmdSpawnError (renderCmd c) "unexpected command")
          res =
            runPureEff
              . runErrorNoCallStack @EffectfulAdapter.AppErr
              . EffectfulAdapter.runShellPure fake
              $ EffectfulAdapter.fetchHeadEff "/repo"
      case res of
        Left err -> expectationFailure ("expected Right, got Left: " <> show err)
        Right (sha, cmds) -> do
          sha `shouldBe` "deadbeef"
          map cmdArgsLossy cmds
            `shouldBe` [ ["fetch", "--no-tags", "origin"]
                       , ["rev-parse", "FETCH_HEAD"]
                       ]
          map (fmap osToTextLossy . cmdCwd) cmds `shouldBe` [Just "/repo", Just "/repo"]
          map cmdTimeoutSeconds cmds `shouldBe` [Just 30, Just 30]

    it "propagates CmdError into Error AppErr and short-circuits subsequent commands" $ do
      let fake c = case cmdArgsLossy c of
            ["fetch", "--no-tags", "origin"] -> Left (CmdFailed (renderCmd c) 128 "" "fatal: network")
            _ -> Left (CmdSpawnError (renderCmd c) "should not run")
          res =
            runPureEff
              . runErrorNoCallStack @EffectfulAdapter.AppErr
              . EffectfulAdapter.runShellPure fake
              $ EffectfulAdapter.fetchHeadEff "/repo"
      case res of
        Left (EffectfulAdapter.AppCmdErr (CmdFailed _ 128 _ "fatal: network")) -> pure ()
        other -> expectationFailure ("unexpected result: " <> show other)

  describe "ReleaseTagTest" $ do
    it "passes testCleanRepo with expected sha and 4 scoped commands" $ do
      let (res, cmds) = ReleaseTagTest.testCleanRepo
      res `shouldBe` Right "c0ffee1"
      length cmds `shouldBe` 4
      map (fmap osToTextLossy . cmdCwd) cmds `shouldBe` replicate 4 (Just "/repo")
      map cmdTimeoutSeconds cmds `shouldBe` replicate 4 (Just 30)
      forM_ cmds $ \c ->
        cmdEnvLossy c `shouldContain` [("GIT_TERMINAL_PROMPT", Just "0")]

    it "stops before git tag in testDirtyRepo" $ do
      let (res, cmds) = ReleaseTagTest.testDirtyRepo
      res `shouldBe` Left ReleaseTagTest.DirtyWorktree
      length cmds `shouldBe` 2
      map cmdArgsLossy cmds
        `shouldBe` [ ["diff", "--quiet"]
                   , ["diff", "--cached", "--quiet"]
                   ]

  describe "TutorialSnippets & worked examples" $ do
    it "builds expected commands in quotesBracesAndBin" $ do
      let (c1, c2, c3) = TutorialSnippets.quotesBracesAndBin
      cmdArgsLossy c1 `shouldBe` ["{a: .foo}"]
      cmdArgsLossy c2 `shouldBe` [".items[] | {name: .name}"]
      cmdProgramLossy c3 `shouldBe` "/usr/bin/env"
      cmdArgsLossy c3 `shouldBe` ["--version"]

    it "applies pure modifiers in modifierExample" $ do
      let c = TutorialSnippets.modifierExample
      fmap osToTextLossy (cmdCwd c) `shouldBe` Just "/path/to/repo"
      cmdEnvLossy c `shouldBe` [("LC_ALL", Just "C"), ("GIT_DIR", Nothing)]
      cmdTimeoutSeconds c `shouldBe` Just 10
      cmdMaxOutputBytes c `shouldBe` Just (4 * 1024 * 1024)

    it "handles all three branches of repoState via earlyReturn" $ do
      let runPure respond =
            evalState
              (runShellT (\c -> modify' (<> [c]) >> pure (respond c)) (runExceptT @CmdError TutorialSnippets.repoState))
              ([] :: [Cmd])
      runPure (\c -> Left (CmdFailed (renderCmd c) 128 "" "")) `shouldBe` Right "not-a-repo"
      runPure (\_ -> Right (CmdOutput 0 "" "")) `shouldBe` Right "clean"
      runPure
        ( \c -> case cmdArgsLossy c of
            ["rev-parse", "--is-inside-work-tree"] -> Right (CmdOutput 0 "true\n" "")
            ["diff", "--quiet"] -> Left (CmdFailed (renderCmd c) 1 "" "")
            _ -> Left (CmdSpawnError (renderCmd c) "unexpected")
        )
        `shouldBe` Right "dirty"

    it "runs WriteVersionExample.writeVersion in a temporary directory" $
      withSystemTempDirectory "hshell-tutorial-ver-" $ \dir -> do
        r1 <- WriteVersionExample.writeVersion dir "1.0.0"
        case r1 of
          Right (Left _) -> pure ()
          other -> expectationFailure ("expected Right (Left FsError), got: " <> show other)
        r2 <- WriteVersionExample.writeVersion dir "1.1.0"
        r2 `shouldBe` Right (Right "1.0.0\n")

    it "runs ReaderAppExample.App with a fake Runner IO and lexical scoping (no ShellT)" $ do
      seenRef <- newIORef ([] :: [Cmd])
      let fakeRunner :: Runner IO
          fakeRunner c = do
            modifyIORef' seenRef (<> [c])
            pure (Right (CmdOutput 0 "abc123\n" ""))
          action :: ReaderAppExample.App (Either CmdError Text)
          action =
            withCwd "/repo" $
              withDefaultTimeout 15 $
                tryRun @Text (mkCmd "git" ["rev-parse", "HEAD"])
      res <- runReaderT (ReaderAppExample.runApp action) (ReaderAppExample.AppEnv fakeRunner emptyShellScope)
      res `shouldBe` Right "abc123"
      seen <- readIORef seenRef
      map cmdArgsLossy seen `shouldBe` [["rev-parse", "HEAD"]]
      map (fmap osToTextLossy . cmdCwd) seen `shouldBe` [Just "/repo"]
      map cmdTimeoutSeconds seen `shouldBe` [Just 15]

    it "references all compiled example entrypoints" $ do
      -- Keep all worked-example modules linked so GHC compiles and retains them.
      let _ =
            ( OverviewExample.buildWithRev
            , FirstCommandExample.main
            , ReaderAppExample.runProdApp
            , StageFilesExample.stageFiles
            , WordFreq.topWords
            , LineCount.countByExtension
            , WorktreeTest.testCommit
            , TutorialSnippets.firstCommandGhciExprs
            )
      pure () :: IO ()

-- | Extract contiguous Haddock bird-track (@-- > ...@) blocks with their 1-based start line.
extractBirdBlocks :: String -> [(Int, [String])]
extractBirdBlocks = go . zip [1 ..] . lines
 where
  go [] = []
  go ((ln, line) : rest) =
    case birdLine line of
      Just code ->
        let (more, remaining) = spanMaybe (birdLine . snd) rest
         in (ln, code : more) : go remaining
      Nothing -> go rest

  birdLine s =
    case stripPrefix "-- >" s of
      Nothing -> Nothing
      Just "" -> Just ""
      Just (' ' : cs) -> Just cs
      Just _ -> Nothing

  spanMaybe _ [] = ([], [])
  spanMaybe f (x : xs) =
    case f x of
      Just y ->
        let (ys, rest) = spanMaybe f xs
         in (y : ys, rest)
      Nothing -> ([], x : xs)

-- | Blocks in Tutorial.hs that are intentionally not standalone Haskell source
-- (interactive POSIX GHCi transcript, precedence diagram, Unix shell pipeline).
isNonCompiledBlock :: [String] -> Bool
isNonCompiledBlock ls =
  case ls of
    [] -> True
    (firstLine : _) ->
      "ghci>" `isPrefixOf` firstLine
        || firstLine == "per-command modifier > inner scope > outer scope"
        || firstLine == "tr -cs A-Za-z '\\n' | tr A-Z a-z | sort | uniq -c | sort -rn | sed ${1}q"

-- | Normalize a code block from Tutorial.hs for verbatim substring comparison
-- against compiled test/tutorial/*.hs files (trimming only outer blank lines,
-- common leading indentation, and module-name / pragma headers where a snippet
-- lives inside a wrapper module).
normalizeBlockForMatch :: [String] -> String
normalizeBlockForMatch =
  normalizeForMatch
    . unlines
    . dropModuleHeader
 where
  dropModuleHeader ls =
    case dropWhile isHeaderLine ls of
      [] -> ls
      rest -> rest

  isHeaderLine l =
    null (Text.unpack (Text.strip (Text.pack l)))
      || "{-# LANGUAGE" `isPrefixOf` l
      || "module Main " `isPrefixOf` l

normalizeForMatch :: String -> String
normalizeForMatch =
  unlines
    . map (dropWhile (== ' ') . dropWhileEnd (== ' '))
    . filter (not . all (== ' '))
    . lines
