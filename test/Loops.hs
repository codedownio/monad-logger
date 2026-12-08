-- | Loops written against an abstract monad, so they reach the
-- 'Applicative' and 'Monad' methods through instance dictionaries rather
-- than being specialised to a concrete type at the call site.
module Loops
  ( thenLoop
  , apThenLoop
  , foreverLoop
  , Done (..)
  ) where

import Control.Exception (Exception, throwIO)
import Control.Monad (forever, when)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.IORef (IORef, modifyIORef', readIORef)

data Done = Done
  deriving Show

instance Exception Done

step :: MonadIO m => IORef Int -> m Int
step ref = liftIO (modifyIORef' ref (subtract 1) >> readIORef ref)

-- | Recurses through '>>' until the counter reaches zero.
thenLoop :: MonadIO m => IORef Int -> m ()
thenLoop ref = step ref >>= \n -> when (n > 0) (step ref >> thenLoop ref)

-- | Recurses through '*>' until the counter reaches zero.
apThenLoop :: MonadIO m => IORef Int -> m ()
apThenLoop ref = step ref >>= \n -> when (n > 0) (step ref *> apThenLoop ref)

-- | Runs 'forever' until the counter reaches zero, then throws 'Done'.
foreverLoop :: MonadIO m => IORef Int -> m ()
foreverLoop ref = forever $ step ref >>= \n -> when (n <= 0) (liftIO (throwIO Done))
