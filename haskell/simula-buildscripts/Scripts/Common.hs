-- | What the tasks have in common: they run in the root of the repository, which is the
-- directory they are started in (`just` runs its recipes in the directory of the Justfile).
module Scripts.Common
  ( run,
    replaceWith,
    contains,
  )
where

import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import System.Exit (ExitCode)
import System.Posix.Process (executeFile)
import System.Process (proc, waitForProcess, withCreateProcess)

-- | Runs the command, and gives its exit code.
run :: FilePath -> [String] -> IO ExitCode
run program arguments = withCreateProcess (proc program arguments) (\_ _ _ handle -> waitForProcess handle)

-- | Becomes the command: for a program which is used by hand (the game, the editor, ghcid),
-- which then has the terminal and the signals as if it was run by itself.
replaceWith :: FilePath -> [String] -> IO a
replaceWith program arguments = executeFile program True arguments Nothing

-- | Whether the text is in the bytes, which need not be text (the output of the engine).
contains :: String -> ByteString.ByteString -> Bool
contains needle = ByteString.isInfixOf (Char8.pack needle)
