-- | fuzzel, the launcher, and the client which it starts in the tests.
module Simula.E2E.Launcher
  ( missingLauncher,
    wevEntry,
    launches,
  )
where

import Simula.E2E.Game (missingTools)

-- | Whether fuzzel and wev are there.
missingLauncher :: IO (Maybe String)
missingLauncher = missingTools ["fuzzel", "wev"]

-- | The entry of the applications which fuzzel finds in XDG_DATA_HOME: wev, which writes what it
-- hears to the file, a line at a time (fuzzel gives the program no output of its own).
wevEntry :: Int -> FilePath -> String
wevEntry number output = unlines ["[Desktop Entry]", "Type=Application", "Name=wevtest" ++ show number, "Exec=sh -c \"stdbuf -oL wev >" ++ output ++ " 2>&1\""]

-- | How many times a launcher starts a client in a row.
launches :: Int
launches = 5
