-- | Shows the windows of real Wayland clients with a real GPU, and checks that they are drawn
-- (`just smoke-gpu`).
--
-- It opens a window of the game on the desktop and needs a GPU, so it cannot run in CI. Clients:
-- foot (shared memory), vkcube (a DMA-BUF of Vulkan), es2gears_wayland (a DMA-BUF of OpenGL ES),
-- and both again with the DMA-BUFs copied through the CPU. Each is recorded as a sequence of PNG
-- files, and the pictures are compared: with a window and without, and, for the clients which
-- move, now and a little later. A window which does not move has to say in the log why not.
--
-- Without a host display (on a tty, say) the plugin starts the game on the headless display
-- server, which needs a Godot patched to take a rendering driver. Run it with GODOT=<that godot>
-- GODOT_ARGS="--rendering-driver vulkan"; the clipboard errors which the headless display server
-- logs are not counted as errors.
module Scripts.SmokeGpu (main) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket)
import Control.Monad (when)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isPrefixOf, isSuffixOf, sort)
import Data.Maybe (fromMaybe, isNothing, listToMaybe)
import Scripts.Common (contains)
import System.Directory (createDirectory, findExecutable, getTemporaryDirectory, listDirectory, removeDirectoryRecursive)
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (IOMode (..), withFile)
import System.Posix.Signals (sigINT, sigKILL, signalProcess)
import System.Posix.Temp (mkdtemp)
import System.Process (CreateProcess (..), ProcessHandle, StdStream (..), createProcess, getPid, getProcessExitCode, proc, terminateProcess, waitForProcess)

-- | The clients which the test starts.
clients :: [String]
clients = ["foot", "vkcube", "es2gears_wayland"]

-- | What the test needs all the way through: the Godot to run, with its arguments, and the
-- count of the failures.
data Context = Context
  { godot :: FilePath,
    godotArguments :: [String],
    failures :: IORef Int
  }

ok :: String -> IO ()
ok message = putStrLn ("[SMOKE-GPU] ok: " ++ message)

failed :: Context -> String -> IO ()
failed context message = do
  putStrLn ("[SMOKE-GPU] FAILED: " ++ message)
  modifyIORef' (failures context) (+ 1)

check :: Context -> Bool -> String -> String -> IO Bool
check context condition passed failedWith = do
  if condition then ok passed else failed context failedWith
  pure condition

-- | The newest picture of a recording, and the one the given number of pictures before it.
frame :: FilePath -> Int -> IO (Maybe FilePath)
frame directory count = do
  names <- listDirectory directory
  let pictures = sort [directory </> name | name <- names, "frame" `isPrefixOf` name, ".png" `isSuffixOf` name]
  pure $ case pictures of
    [] -> Nothing
    _ | length pictures >= count -> Just (pictures !! (length pictures - count))
    first : _ -> Just first

same :: Maybe FilePath -> Maybe FilePath -> IO Bool
same (Just first) (Just second) = (==) <$> ByteString.readFile first <*> ByteString.readFile second
same _ _ = pure False

-- | Whether the picture of a recording has changed: the newest is compared with some which are
-- older. A window which is copied through the CPU is updated rarely, so two pictures which are
-- close may be the same.
changes :: FilePath -> IO Bool
changes directory = do
  newest <- frame directory 1
  olders <- mapM (frame directory) [15, 30, 60, 90]
  or <$> mapM (fmap not . same newest) olders

-- | Waits up to the seconds for the text to appear in the file.
waitFor :: String -> FilePath -> Int -> IO Bool
waitFor needle path seconds = go (seconds * 10)
  where
    go 0 = pure False
    go n = do
      contents <- ByteString.readFile path
      if contains needle contents then pure True else threadDelay 100000 >> go (n - 1 :: Int)

lineCount :: FilePath -> IO Int
lineCount path = Char8.count '\n' <$> ByteString.readFile path

-- | Looks for errors of the engine in the first lines of a log.
clean :: FilePath -> Int -> IO Bool
clean logFile lines' = do
  contents <- ByteString.readFile logFile
  pure (not (any isError (take lines' (Char8.lines contents))))
  where
    isError line
      | Char8.pack "ERROR: Clipboard is not supported by this display server" `ByteString.isPrefixOf` line = False
      | otherwise = any ((`ByteString.isPrefixOf` line) . Char8.pack) ["ERROR", "SCRIPT ERROR"]

-- | Starts the game, which records its pictures into the directory and writes its log there.
-- The entries of SIMULA_DEBUG are set if they are given, and left as they are if not.
startGame :: Context -> FilePath -> Int -> Maybe String -> IO ProcessHandle
startGame context directory quitAfter debug = do
  inherited <- getEnvironment
  let set = ("DEBUG", "1") : [("SIMULA_DEBUG", entries) | Just entries <- [debug]]
      environment = set ++ filter ((`notElem` map fst set) . fst) inherited
  withFile (directory </> "godot.log") WriteMode $ \output -> do
    (_, _, _, handle) <-
      createProcess
        (proc (godot context) (godotArguments context ++ ["--path", "./godot", "--xr-mode", "off", "--write-movie", directory </> "frame.png", "--fixed-fps", "30", "--quit-after", show quitAfter]))
          { env = Just environment,
            std_out = UseHandle output,
            std_err = UseHandle output
          }
    pure handle

-- | Stops a process: with an interrupt and some time to quit by itself if polite, and then for good.
stop :: ProcessHandle -> Bool -> IO ()
stop process polite = do
  running <- isNothing <$> getProcessExitCode process
  when (polite && running) $ do
    signalTo sigINT
    let wait' 0 = pure ()
        wait' n = do
          finished <- getProcessExitCode process
          when (isNothing finished) (threadDelay 100000 >> wait' (n - 1 :: Int))
    wait' 50
  stillRunning <- isNothing <$> getProcessExitCode process
  when stillRunning (signalTo sigKILL)
  _ <- waitForProcess process
  pure ()
  where
    signalTo signal = getPid process >>= mapM_ (signalProcess signal)

-- | Without a client: starts, listens and quits on its own.
baseline :: Context -> FilePath -> IO (Maybe FilePath)
baseline context work = do
  let directory = work </> "baseline"
      logFile = directory </> "godot.log"
  createDirectory directory
  game <- startGame context directory 90 Nothing
  code <- waitForProcess game
  _ <- check context (code == ExitSuccess) "baseline: the game quits on its own" "baseline: the game does not quit with exit code 0"
  contents <- ByteString.readFile logFile
  _ <- check context (contains "Listening on" contents) "baseline: the compositor listens" "baseline: the compositor does not listen"
  lines' <- lineCount logFile
  noErrors <- clean logFile lines'
  _ <- check context noErrors "baseline: no errors" "baseline: errors in the log"
  frame directory 1

-- | Whether a window is in motion: it has to (Yes), it does not (No), or it may not, and then
-- the log has to say why (Explained).
data Moves = Yes | No | Explained

-- | With a client: the name, whether the DMA-BUFs are copied, how the window is told to be
-- shown, whether it moves, and the client.
scenario :: Context -> FilePath -> Maybe FilePath -> String -> Bool -> String -> Moves -> [String] -> IO ()
scenario context work empty name copied kind moves client = do
  let directory = work </> name
      logFile = directory </> "godot.log"
  createDirectory directory
  game <- startGame context directory 100000 (Just (if copied then "dmabuf=copy" else ""))
  listening <- waitFor "Listening on" logFile 30
  if not listening
    then do
      failed context (name ++ ": the compositor does not listen")
      stop game False
    else do
      contents <- ByteString.readFile logFile
      let socket = fromMaybe "" (listToMaybe [s | line <- Char8.lines contents, Just s <- [socketOf (Char8.unpack line)]])
      inherited <- getEnvironment
      program <- withFile (directory </> "client.log") WriteMode $ \output -> do
        (_, _, _, handle) <-
          createProcess
            (proc "timeout" ("90" : client))
              { env = Just (("WAYLAND_DISPLAY", socket) : filter ((/= "WAYLAND_DISPLAY") . fst) inherited),
                std_out = UseHandle output,
                std_err = UseHandle output
              }
        pure handle
      shown <- waitFor "Window 1:" logFile 30
      -- Lets the window be drawn for a while
      when shown (threadDelay (4 * 1000000))
      lines' <- lineCount logFile
      stop game True
      terminateProcess program
      _ <- waitForProcess program

      logged <- Char8.unpack <$> ByteString.readFile logFile
      _ <- check context (any (isShown kind) (lines logged)) (name ++ ": the window is shown " ++ kind) (name ++ ": the window is not shown " ++ kind)
      noErrors <- clean logFile lines'
      _ <- check context noErrors (name ++ ": no errors") (name ++ ": errors in the log")
      newest <- frame directory 1
      same' <- same newest empty
      _ <- check context (not same') (name ++ ": the picture has the window") (name ++ ": the picture is the same as without a window")
      case moves of
        Yes -> do
          changed <- changes directory
          _ <- check context changed (name ++ ": the picture changes") (name ++ ": the picture does not change")
          pure ()
        No -> pure ()
        -- A window which does not change has to say why in the log
        Explained -> do
          changed <- changes directory
          if changed
            then ok (name ++ ": the picture changes")
            else
              if "cannot be copied" `isIn` logged
                then ok (name ++ ": the picture does not change, and the log says why")
                else failed context (name ++ ": the picture does not change, and the log does not say why")
  where
    -- "[WAYLAND] Listening on wayland-2. Run a client with ..."
    socketOf line = case [rest | rest <- suffixes line, "Listening on " `isPrefixOf` rest] of
      rest : _ -> Just (takeWhile (/= '.') (drop (length "Listening on ") rest))
      [] -> Nothing
    -- "Window 1: ", anything, then " pixels " and how the window is shown
    isShown kind' line = or [(" pixels " ++ kind') `isIn` drop (length "Window 1: ") rest | rest <- suffixes line, "Window 1: " `isPrefixOf` rest]
    isIn needle haystack = any (needle `isPrefixOf`) (suffixes haystack)
    suffixes text = case text of
      [] -> [[]]
      _ : rest -> text : suffixes rest

-- | The arguments of GODOT_ARGS, split as a shell splits words: at blanks, except in quotes.
shellWords :: String -> [String]
shellWords = go Nothing
  where
    go current text = case text of
      [] -> finish current
      c : rest
        | c `elem` " \t\n" -> finish current ++ go Nothing rest
        | c == '\'' -> let (quoted, rest') = break (== '\'') rest in go (Just (fromMaybe "" current ++ quoted)) (drop 1 rest')
        | c == '"' -> let (quoted, rest') = doubleQuoted rest in go (Just (fromMaybe "" current ++ quoted)) rest'
        | c == '\\', next : rest' <- rest -> go (Just (fromMaybe "" current ++ [next])) rest'
        | otherwise -> go (Just (fromMaybe "" current ++ [c])) rest
    finish = maybe [] pure
    doubleQuoted text = case text of
      [] -> ([], [])
      '"' : rest -> ([], rest)
      '\\' : next : rest | next `elem` "\\\"$`" -> let (quoted, rest') = doubleQuoted rest in (next : quoted, rest')
      c : rest -> let (quoted, rest') = doubleQuoted rest in (c : quoted, rest')

main :: IO ExitCode
main = do
  missing <- filter (isNothing . snd) <$> mapM (\tool -> (,) tool <$> findExecutable tool) clients
  case missing of
    (tool, _) : _ -> do
      putStrLn ("smoke-gpu: " ++ tool ++ " is not found; enter the development shell")
      pure (ExitFailure 1)
    [] -> do
      godot' <- fromMaybe "godot" <$> lookupEnv "GODOT"
      arguments <- maybe [] shellWords <$> lookupEnv "GODOT_ARGS"
      count <- newIORef 0
      let context = Context godot' arguments count
      temporary <- getTemporaryDirectory
      bracket (mkdtemp (temporary </> "smoke-gpu")) removeDirectoryRecursive $ \work -> do
        empty <- baseline context work
        scenario context work empty "foot" False "in shared memory" No ["foot", "-e", "sh", "-c", "ls --color=always /; sleep 60"]
        scenario context work empty "vkcube" False "as a DMA-BUF" Yes ["vkcube"]
        scenario context work empty "es2gears" False "as a DMA-BUF" Yes ["es2gears_wayland"]
        scenario context work empty "es2gears-copy" True "in shared memory" Yes ["es2gears_wayland"]
        scenario context work empty "vkcube-copy" True "in shared memory" Explained ["vkcube"]
      total <- readIORef count
      if total == 0
        then putStrLn "[SMOKE-GPU] PASS" >> pure ExitSuccess
        else putStrLn ("[SMOKE-GPU] FAIL (" ++ show total ++ ")") >> pure (ExitFailure 1)
