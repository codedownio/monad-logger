-- | Each loop runs a million iterations in a thread whose stack is capped
-- at 1MB (see @-with-rtsopts@ in package.yaml). A loop that runs in
-- constant stack finishes; one that keeps a frame per iteration dies with
-- a stack overflow.
module Main (main) where

import Control.Exception (SomeException, fromException, try)
import Control.Monad (forM, unless)
import Control.Monad.Logger (LoggingT, runLoggingT)
import Control.Monad.Trans.Reader (ReaderT, runReaderT)
import Data.IORef (newIORef)
import System.Exit (exitFailure)

import Loops

iterations :: Int
iterations = 1000000

discardLogs :: LoggingT IO a -> IO a
discardLogs = flip runLoggingT (\_ _ _ _ -> return ())

underReader :: ReaderT () (LoggingT IO) a -> IO a
underReader = discardLogs . flip runReaderT ()

check :: String -> IO () -> IO Bool
check name action = try action >>= \result -> case result of
  Right () -> pass
  Left e
    | Just Done <- fromException e -> pass
    | otherwise -> do
        putStrLn ("FAIL " ++ name ++ ": " ++ show (e :: SomeException))
        return False
  where
    pass = putStrLn ("ok   " ++ name) >> return True

main :: IO ()
main = do
  results <- forM cases $ \(name, run) -> newIORef iterations >>= check name . run
  unless (and results) exitFailure
  where
    cases =
      [ ("LoggingT IO, >>", discardLogs . thenLoop)
      , ("LoggingT IO, *>", discardLogs . apThenLoop)
      , ("LoggingT IO, forever", discardLogs . foreverLoop)
      , ("ReaderT r (LoggingT IO), >>", underReader . thenLoop)
      , ("ReaderT r (LoggingT IO), *>", underReader . apThenLoop)
      , ("ReaderT r (LoggingT IO), forever", underReader . foreverLoop)
      ]
