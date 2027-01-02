-- | Checks that the keys of a keyboard reach the game on the headless display server
-- (`just test-keys`).
--
-- The engine tells nothing of the keys there: a keyboard is made with uinput and presses Super,
-- Shift and Escape, which quits the game, and the game has to quit with the exit code 0.
-- It needs a seat which no compositor holds (a tty, say), write access to /dev/uinput and the
-- patched Godot (GODOT=<that godot>), and is skipped, with the reason, without them.
-- Do not run it on a desktop: the keyboard is a real one for the compositor of the desktop.
module Scripts.TestKeys (main) where

import Control.Concurrent (threadDelay)
import Control.Exception (Exception, finally, throwIO, try)
import Control.Monad (forM_, unless, when)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Either (fromRight)
import Data.List (isInfixOf)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Evdev.Codes (Key)
import Evdev.Codes qualified as Codes
import Evdev.Uinput (DeviceOpts (..), EventData (..), KeyEvent (..), defaultDeviceOpts, newDevice, writeBatch)
import Scripts.Common (contains)
import System.Directory (copyFile, getTemporaryDirectory, removeFile)
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (IOMode (..), hClose, withFile)
import System.Posix.Files (fileAccess)
import System.Posix.Signals (sigKILL, signalProcessGroup)
import System.Posix.Temp (mkstemp)
import System.Process (CreateProcess (..), ProcessHandle, StdStream (..), createProcess, getPid, getProcessExitCode, proc, waitForProcess)

-- | Why the test did not pass: it cannot run here, which is not a failure, or it ran, and what
-- it checks is not so.
data Outcome = Skipped String | Failed String
  deriving (Show)

instance Exception Outcome

-- | Makes a keyboard and presses Super, Shift and Escape, once the game has the keyboard.
pressKeys :: FilePath -> IO ()
pressKeys logFile = do
  let pressed = [Codes.KeyLeftmeta, Codes.KeyLeftshift, Codes.KeyEsc]
  -- udev takes a device for a keyboard (ID_INPUT_KEYBOARD), which libinput needs, only if it has
  -- the keys of a real one, not just the three which are pressed
  keyboard <- newDevice (Char8.pack "simula-test-keys") defaultDeviceOpts {keys = realKeys}
  -- libinput hears of the new device through udev, which takes a while: wait until the log of
  -- the game says that it has the keyboard
  let wait' 0 = pure ()
      wait' n = do
        contents <- ByteString.readFile logFile
        unless (contains "simula-test-keys: device is a keyboard" contents) (threadDelay 100000 >> wait' (n - 1 :: Int))
  wait' 100
  threadDelay 500000
  forM_ pressed $ \key -> writeBatch keyboard [KeyEvent key Pressed] >> threadDelay 50000
  forM_ (reverse pressed) $ \key -> writeBatch keyboard [KeyEvent key Released] >> threadDelay 50000
  threadDelay 500000

-- | The keys of the codes 1 to 248 which have a name, as a real keyboard has.
realKeys :: [Key]
realKeys = [key | key <- [minBound .. maxBound], fromEnum key >= 1, fromEnum key <= 248]

-- | Waits up to the seconds for the text to appear in the log, while the game runs.
waitFor :: ProcessHandle -> FilePath -> String -> Int -> IO Bool
waitFor game logFile needle seconds = go (seconds * 10)
  where
    go 0 = pure False
    go n = do
      contents <- ByteString.readFile logFile
      finished <- isJust <$> getProcessExitCode game
      if contains needle contents
        then pure True
        else if finished then pure False else threadDelay 100000 >> go (n - 1 :: Int)

-- | Keeps the log of the game, and says what it tells of the keyboard and of the seat.
explainFailure :: FilePath -> IO ()
explainFailure logFile = do
  temporary <- fromMaybe "/tmp" <$> lookupEnv "TMPDIR"
  let kept = temporary </> "simula-test-keys.log"
  copyFile logFile kept
  lines' <- lines . Char8.unpack <$> ByteString.readFile kept
  let interesting = ["simula-test-keys", "device key", "[libseat]", "Quit is pressed"]
      told = [(number, line) | (number, line) <- zip [1 :: Int ..] lines', any (`isInfixOf` line) interesting]
  putStrLn ("--- the whole log of the game is in " ++ kept ++ " ---")
  putStrLn "--- what the log says of the keyboard which the test made, and of the seat ---"
  forM_ (lastOf 30 told) $ \(number, line) -> putStrLn (show number ++ ":" ++ line)
  putStrLn "--- end of the log of the game ---"
  putStrLn (unlinesWithout (lastOf 15 lines'))
  where
    lastOf n xs = drop (length xs - n) xs
    unlinesWithout = foldr (\line rest -> if null rest then line else line ++ "\n" ++ rest) ""

-- | Starts the game in a process group of its own, which is killed as a whole: libseat forks an
-- embedded seatd from the game, which a kill of the game alone would leave behind.
start :: FilePath -> IO ProcessHandle
start logFile = do
  inherited <- getEnvironment
  -- HSLIBINPUT_DEBUG: the log of libseat and libinput tells what became of the keyboard
  let set = [("SIMULA_DEBUG", "keys"), ("HSLIBINPUT_DEBUG", "1")]
      environment = set ++ filter ((`notElem` map fst set) . fst) inherited
  godot <- fromMaybe "godot" <$> lookupEnv "GODOT"
  withFile logFile WriteMode $ \output -> do
    (_, _, _, handle) <-
      createProcess
        (proc godot ["--display-driver", "headless", "--rendering-driver", "vulkan", "--path", "./godot", "--xr-mode", "off", "--quit-after", "100000"])
          { env = Just environment,
            std_out = UseHandle output,
            std_err = UseHandle output,
            new_session = True
          }
    pure handle

check :: FilePath -> IO ()
check logFile = do
  writable <- fromRight False <$> (try (fileAccess "/dev/uinput" False True False) :: IO (Either IOError Bool))
  unless writable $ throwIO (Skipped "/dev/uinput cannot be written, so no keyboard can be made")
  displays <- mapM lookupEnv ["WAYLAND_DISPLAY", "DISPLAY"]
  when (any (maybe False (not . null)) displays) $
    throwIO (Skipped "a display is set (WAYLAND_DISPLAY or DISPLAY): this is a desktop, whose compositor would take the keys; run it on a tty")

  game <- start logFile
  ( do
      listening <- waitFor game logFile "Listening on" 30
      unless listening $ throwIO (Failed "the game does not listen")
      contents <- lines . Char8.unpack <$> ByteString.readFile logFile
      let refused = filter ("Could not open a seat" `isInfixOf`) contents
      unless (null refused) $ throwIO (Skipped ("no seat can be opened: " ++ joinLines refused))
      reading <- waitFor game logFile "The keyboards of the seat are read with libinput" 5
      unless reading $ throwIO (Failed "the game does not read the keyboards of the seat")
      pressKeys logFile
      let waitForQuit 0 = pure ()
          waitForQuit n = do
            finished <- isJust <$> getProcessExitCode game
            unless finished (threadDelay 100000 >> waitForQuit (n - 1 :: Int))
      waitForQuit 100
      quit <- getProcessExitCode game
      case quit of
        Nothing -> throwIO (Failed "the game is still running 10 seconds after Super, Shift and Escape")
        Just (ExitFailure code) -> throwIO (Failed ("the game quit with the exit code " ++ show code))
        Just ExitSuccess -> do
          logged <- ByteString.readFile logFile
          unless (contains "Quit is pressed" logged) $ throwIO (Failed "the game quit, but not by Quit")
    )
    `finally` do
      running <- isNothing <$> getProcessExitCode game
      when running $ do
        -- The game leads a session of its own, so its process group has its number
        getPid game >>= mapM_ (\pid -> try (signalProcessGroup sigKILL pid) :: IO (Either IOError ()))
        _ <- waitForProcess game
        pure ()
  where
    joinLines = foldr1 (\line rest -> line ++ "\n" ++ rest)

main :: IO ExitCode
main = do
  temporary <- getTemporaryDirectory
  (logFile, handle) <- mkstemp (temporary </> "tmp")
  hClose handle
  (`finally` (try (removeFile logFile) :: IO (Either IOError ()))) $ do
    result <- try (check logFile)
    case result of
      Left (Skipped reason) -> do
        putStrLn ("test-keys: skipped: " ++ reason)
        pure ExitSuccess
      Left (Failed reason) -> do
        putStrLn ("test-keys: FAILED: " ++ reason)
        explainFailure logFile
        pure (ExitFailure 1)
      Right () -> do
        putStrLn "test-keys: ok: Super, Shift and Escape quit the game with the exit code 0"
        pure ExitSuccess
