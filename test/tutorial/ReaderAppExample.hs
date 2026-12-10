{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module ReaderAppExample (
  AppEnv (..),
  App (..),
  runProdApp,
) where

import Control.Monad.IO.Class (MonadIO (..))
import Control.Monad.Reader (MonadReader (..), ReaderT (..), asks)
import Shell
import Shell.Process (localProcessRunner)

data AppEnv = AppEnv
  { envRunner     :: Runner IO
  , envShellScope :: ShellScope
  }

newtype App a = App { runApp :: ReaderT AppEnv IO a }
  deriving newtype (Functor, Applicative, Monad, MonadIO, MonadReader AppEnv)

instance MonadShell App where
  execCmdRaw c      = asks envRunner >>= \r -> liftIO (r c)
  askShellScope     = asks envShellScope
  localShellScope f = local (\e -> e{envShellScope = f (envShellScope e)})

-- In Main (or tests, swap localProcessRunner for a fake Runner IO):
runProdApp :: App a -> IO a
runProdApp app = runReaderT (runApp app) (AppEnv localProcessRunner emptyShellScope)
