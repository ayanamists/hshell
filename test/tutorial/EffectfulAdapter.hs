{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeFamilies #-}

module EffectfulAdapter (
  AppErr (..),
  ShellEff (..),
  runShellWith,
  runShellPure,
  shEff,
  fetchHeadEff,
) where

import Control.Monad.Except (ExceptT, runExceptT)
import Data.Text (Text)
import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, IOE, liftIO, (:>))
import Effectful.Dispatch.Dynamic (interpret_, reinterpret_, send)
import Effectful.Error.Static (Error, throwError)
import Effectful.State.Static.Local (modify, runState)
import Shell

newtype AppErr = AppCmdErr CmdError
  deriving (Eq, Show)

-- Adapter using effectful-core:
data ShellEff :: Effect where
  ExecCmd :: Cmd -> ShellEff m (Either CmdError CmdOutput)

type instance DispatchOf ShellEff = Dynamic

runShellWith :: (IOE :> es) => Runner IO -> Eff (ShellEff : es) a -> Eff es a
runShellWith runner = interpret_ $ \case
  ExecCmd c -> liftIO (runner c)

runShellPure
  :: (Cmd -> Either CmdError CmdOutput)
  -> Eff (ShellEff : es) a
  -> Eff es (a, [Cmd])
runShellPure respond = reinterpret_ (runState @[Cmd] []) $ \case
  ExecCmd c -> modify (<> [c]) >> pure (respond c)

shEff
  :: (ShellEff :> es, Error AppErr :> es, Show AppErr)
  => ExceptT CmdError (ShellT (Eff es)) a
  -> Eff es a
shEff action =
  runShellT (send . ExecCmd) (runExceptT action)
    >>= either (throwError . AppCmdErr) pure

fetchHeadEff :: (ShellEff :> es, Error AppErr :> es, Show AppErr) => FilePath -> Eff es Text
fetchHeadEff repo = shEff $ withCwd repo $ withDefaultTimeout 30 $ do
  run_ [cmd|git fetch --no-tags origin|]
  run @Text [cmd|git rev-parse FETCH_HEAD|]
