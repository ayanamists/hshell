{-# LANGUAGE OverloadedStrings, QuasiQuotes #-}

module LineCount (countByExtension) where

import Control.Monad (foldM)
import Data.ByteString.Char8 qualified as BS
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Ord (Down (..))
import Data.Text qualified as Text
import Shell
import Shell.FS qualified as FS
import Shell.Process (ShellError, sh)
import System.FilePath (takeExtension)

countByExtension :: FilePath -> IO (Either ShellError [(String, Int)])
countByExtension repo = sh $ withCwd repo $ do
  NullSeparated files <- run @(NullSeparated [OsPath]) [cmd|git ls-files -z|]
  counts <- foldM addFile Map.empty files
  pure (sortOn (Down . snd) (Map.toList counts))
 where
  addFile acc path = either (const acc) (\bs -> Map.insertWith (+) ext (BS.count '\n' bs) acc) <$> FS.tryFs (FS.readBytesOs path)
   where ext = takeExtension (Text.unpack (osToTextLossy path))
