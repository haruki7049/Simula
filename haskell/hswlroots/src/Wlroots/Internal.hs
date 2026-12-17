-- | Helpers which the modules of the bindings share. Not exported by the package.
module Wlroots.Internal
  ( guarded,
    containerOf,
  )
where

import Control.Exception (SomeException, try)
import Foreign.Ptr (Ptr, plusPtr)
import System.IO (hPutStrLn, stderr)

-- | Runs a callback which C calls, and gives the fallback if it throws: a Haskell
-- exception cannot cross into C. The exception is reported on the standard error.
guarded :: String -> a -> IO a -> IO a
guarded name fallback action =
  try action >>= \result -> case result of
    Right value -> pure value
    Left exception -> do
      hPutStrLn stderr ("[hswlroots] " ++ name ++ " failed: " ++ show (exception :: SomeException))
      pure fallback

-- | The struct which a member lives in, given the pointer to the member and its offset:
-- the @wl_container_of@ of libwayland, which is a macro.
containerOf :: Ptr member -> Int -> Ptr container
containerOf member offset = member `plusPtr` negate offset
