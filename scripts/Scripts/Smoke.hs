-- | Builds the scene without a headset or a window, and checks it (`just smoke`).
--
-- The output is checked too, as Godot also exits with 0 when the extension fails to load.
module Scripts.Smoke (main) where

import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Scripts.Common (contains)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.IO (Handle, hClose, hFlush, hIsEOF, hPutStrLn, stderr, stdout)
import System.Process (CreateProcess (..), StdStream (..), createPipe, proc, waitForProcess, withCreateProcess)

main :: IO ExitCode
main = do
  inherited <- getEnvironment
  let environment = ("SIMULA_DEBUG", "smoke") : filter ((/= "SIMULA_DEBUG") . fst) inherited
  -- The output and the errors of the game go to one pipe
  (reading, writing) <- createPipe
  let game =
        (proc "godot" ["--headless", "--xr-mode", "off", "--path", "./godot", "--quit-after", "1000"])
          { env = Just environment,
            std_out = UseHandle writing,
            std_err = UseHandle writing
          }
  (lines', status) <- withCreateProcess game $ \_ _ _ handle -> do
    hClose writing
    -- The output goes to the terminal as it comes, and is kept to be checked
    kept <- echo reading []
    code <- waitForProcess handle
    pure (kept, code)
  case status of
    ExitFailure code -> do
      hPutStrLn stderr ("smoke: the game quit with the exit code " ++ show code)
      pure (ExitFailure 1)
    ExitSuccess
      | not (any (contains "[SMOKE] PASS") lines') -> do
          hPutStrLn stderr "smoke: the output does not say [SMOKE] PASS"
          pure (ExitFailure 1)
      | otherwise -> pure ExitSuccess

-- | Writes every line of the handle to the terminal as it comes, and gives them all.
echo :: Handle -> [ByteString.ByteString] -> IO [ByteString.ByteString]
echo handle kept = do
  finished <- hIsEOF handle
  if finished
    then pure (reverse kept)
    else do
      line <- Char8.hGetLine handle
      Char8.putStrLn line
      hFlush stdout
      echo handle (line : kept)
