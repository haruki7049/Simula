-- | The clients of our own which the tests build (@e2e/DndClient.hsc@, @e2e/X11TypeClient.hsc@),
-- and what the client of drag and drop says.
module Simula.E2E.Clients
  ( buildDndClient,
    buildX11TypeClient,
    withDndClient,
    eventuallyOutput,
  )
where

import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (SomeException, bracket, try)
import Control.Monad (forM_, unless, void)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Simula.E2E.Game (Simula, clientEnvironment, repositoryRoot)
import System.Directory (createDirectoryIfMissing, doesFileExist, findExecutable, getTemporaryDirectory)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (IOMode (..), hGetLine, hIsEOF, openFile)
import System.Process
  ( CreateProcess (env, std_err, std_in, std_out),
    StdStream (CreatePipe, UseHandle),
    createProcess,
    proc,
    readProcessWithExitCode,
    terminateProcess,
    waitForProcess,
  )
import Test.Hspec (Expectation, expectationFailure)

-- | Builds the client of the tests of drag and drop (@DndClient.hsc@), which needs hsc2hs and ghc,
-- the scanner of Wayland and its protocols; or says what it lacks.
buildDndClient :: IO (Either String FilePath)
buildDndClient = do
  built <- try buildDndClient'
  pure $ case built of
    Right result -> result
    Left (failure :: SomeException) -> Left ("the client of the tests of drag and drop could not be built: " ++ show failure)

buildDndClient' :: IO (Either String FilePath)
buildDndClient' = do
  tools <- mapM (\tool -> (,) tool <$> findExecutable tool) ["ghc", "hsc2hs", "pkg-config", "wayland-scanner"]
  case [tool | (tool, Nothing) <- tools] of
    absent@(_ : _) -> pure (Left ("not found: " ++ unwords absent ++ " (enter the development shell)"))
    [] -> do
      temporary <- getTemporaryDirectory
      -- Out of the repository, which may not be written (the sandbox of Nix)
      let directory = temporary </> "simula-e2e-dnd-client"
      createDirectoryIfMissing True directory
      (code, protocols, _) <- readProcessWithExitCode "pkg-config" ["--variable=pkgdatadir", "wayland-protocols"] ""
      let xml = filter (/= '\n') protocols </> "stable" </> "xdg-shell" </> "xdg-shell.xml"
      found <- doesFileExist xml
      if code /= ExitSuccess || not found
        then pure (Left "the protocols of Wayland (wayland-protocols) were not found")
        else do
          (header, _, _) <- readProcessWithExitCode "wayland-scanner" ["client-header", xml, directory </> "xdg-shell-client-protocol.h"] ""
          (glue, _, _) <- readProcessWithExitCode "wayland-scanner" ["private-code", xml, directory </> "xdg-shell-protocol.c"] ""
          if header /= ExitSuccess || glue /= ExitSuccess
            then pure (Left "wayland-scanner failed on xdg-shell.xml")
            else buildHaskellClient directory "DndClient" "wayland-client" [directory </> "xdg-shell-protocol.c"]

-- | Builds the client of the tests of the types of X11 windows (@X11TypeClient.hsc@), which needs hsc2hs
-- and ghc and xcb; or says what it lacks.
buildX11TypeClient :: IO (Either String FilePath)
buildX11TypeClient = do
  built <- try $ do
    tools <- mapM (\tool -> (,) tool <$> findExecutable tool) ["ghc", "hsc2hs", "pkg-config"]
    case [tool | (tool, Nothing) <- tools] of
      absent@(_ : _) -> pure (Left ("not found: " ++ unwords absent ++ " (enter the development shell)"))
      [] -> do
        temporary <- getTemporaryDirectory
        let directory = temporary </> "simula-e2e-x11-type-client"
        createDirectoryIfMissing True directory
        buildHaskellClient directory "X11TypeClient" "xcb" []
  pure $ case built of
    Right result -> result
    Left (failure :: SomeException) -> Left ("the client of the tests of X11 windows could not be built: " ++ show failure)

-- | Makes @e2e/<name>.hsc@ into a program in the directory: hsc2hs reads the layouts of the structs from
-- the headers of the library (which pkg-config finds), and ghc compiles the result with the C files, if there
-- are any, and links the library. The directory is on the path of the headers, for what the scanner made
-- in it. The package environment of the user is left out, so that only the libraries of ghc are seen.
buildHaskellClient :: FilePath -> String -> String -> [FilePath] -> IO (Either String FilePath)
buildHaskellClient directory name library cSources = do
  root <- repositoryRoot
  (_, cflags, _) <- readProcessWithExitCode "pkg-config" ["--cflags", library] ""
  (_, libs, _) <- readProcessWithExitCode "pkg-config" ["--libs", library] ""
  let flags = words cflags ++ ["-I" ++ directory]
      generated = directory </> (name ++ ".hs")
      client = directory </> name
  (preprocessed, _, preprocessError) <-
    readProcessWithExitCode "hsc2hs" (["--cflag=" ++ flag | flag <- flags] ++ [root </> "haskell" </> "simula" </> "e2e" </> (name ++ ".hsc"), "-o", generated]) ""
  if preprocessed /= ExitSuccess
    then pure (Left ("hsc2hs failed on " ++ name ++ ": " ++ preprocessError))
    else do
      (compiled, _, err) <-
        readProcessWithExitCode "ghc" (["-package-env", "-", "-O0", "-outputdir", directory </> "objects", generated] ++ cSources ++ ["-o", client, "-optc-Wno-discarded-qualifiers"] ++ ["-optc" ++ flag | flag <- flags] ++ ["-optl" ++ flag | flag <- words libs]) ""
      pure $
        if compiled == ExitSuccess
          then Right client
          else Left ("the client " ++ name ++ " did not build: " ++ err)

-- | Runs the client of drag and drop while the action runs, and gives the action what it has said so
-- far (the latest line first).
withDndClient :: Simula -> FilePath -> [String] -> (IORef [String] -> IO a) -> IO a
withDndClient simula client arguments action = do
  environment <- clientEnvironment simula
  nowhere <- openFile "/dev/null" ReadWriteMode
  said <- newIORef []
  bracket
    (createProcess (proc client arguments) {env = Just environment, std_in = UseHandle nowhere, std_out = CreatePipe, std_err = UseHandle nowhere})
    (\(_, _, _, handle) -> terminateProcess handle >> void (waitForProcess handle))
    ( \(_, out, _, _) -> do
        forM_ out $ \h -> void . forkIO $ do
          let go = do
                finished <- hIsEOF h
                unless finished $ do
                  line <- hGetLine h
                  atomicModifyIORef' said (\old -> (line : old, ()))
                  go
          go
        action said
    )

-- | Waits until the client of drag and drop has said the line.
eventuallyOutput :: IORef [String] -> String -> Expectation
eventuallyOutput said line = go (100 :: Int)
  where
    go n = do
      lines' <- readIORef said
      if line `elem` lines'
        then pure ()
        else
          if n == 0
            then expectationFailure ("the client did not say " ++ show line ++ "; it said " ++ show (reverse lines'))
            else threadDelay (200 * 1000) >> go (n - 1)
