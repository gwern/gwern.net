{-# LANGUAGE OverloadedStrings #-}
-- | Several commands in 1 executable, like BusyBox (see gwernnet.cabal for why): it runs the command whose name it was called
-- by, usually an installed hard link. Called by any other name, eg. `gw-tools`, its first argument is the command;
-- `--list` prints them all, which is how `build-tools.sh` knows what to install.
module Dispatch (dispatch) where

import qualified Data.Text as T (Text, pack, unlines, unpack)
import qualified Data.Text.IO as TIO (hPutStr, putStr)
import System.Environment (getProgName, withArgs, withProgName)
import System.Exit (ExitCode(ExitFailure), exitWith)
import System.IO (stderr)

import Boundary (getArgsT)

dispatch :: [(T.Text, IO ())] -> IO ()
dispatch commands = do
  name <- T.pack <$> getProgName -- OK: argv
  args <- getArgsT
  case (lookup name commands, args) of
    (Just command, _) -> command
    (_, ["--list"])   -> TIO.putStr names
    (_, first:rest) | Just command <- lookup first commands ->
      withProgName (T.unpack first) $ withArgs (map T.unpack rest) command -- OK: argv
    _ -> do TIO.hPutStr stderr (name <> ": not a command. Run it as, or with the first argument, 1 of:\n" <> names)
            exitWith (ExitFailure 2)
  where names = T.unlines $ map fst commands
