-- | The size and the scale which a window starts at.
module Simula.E2E.WindowSpec (spec) where

import Data.List (isInfixOf)
import Simula.E2E.Configurations (resolutionConfiguration, scaleConfiguration)
import Simula.E2E.Game (eventuallyLogged, logOf, needs, runningIn, withClient, withSimula, withSimulaConfigured)
import Test.Hspec (Spec, describe, it, shouldNotSatisfy)

-- | The tests, given what the tests of the game lack, if they lack something.
spec :: Maybe String -> Spec
spec missing = do
  describe "the default resolution of a window" $ do
    runningIn (withSimulaConfigured (Just resolutionConfiguration) <$ needs missing) $
      it "starts a window at the size of the configuration" $ \simula -> do
        eventuallyLogged simula "[CONFIG] The windows start at 800 by 600"
        withClient "wev" simula $
          -- wev draws its window at the size which it is told, and its own size is 640 by 480
          eventuallyLogged simula ": 800x600 pixels in shared memory"
    runningIn (withSimula <$ needs missing) $
      it "leaves the size to the client without the configuration" $ \simula ->
        withClient "wev" simula $ do
          eventuallyLogged simula ": 640x480 pixels in shared memory"
          logOf simula >>= (`shouldNotSatisfy` ("windows start" `isInfixOf`))

  describe "the default scale of a window" $ do
    runningIn (withSimulaConfigured (Just scaleConfiguration) <$ needs missing) $
      it "starts a window at the scale of the configuration" $ \simula -> do
        eventuallyLogged simula "[CONFIG] The windows start at a scale of 2.0"
        withClient "wev" simula $ do
          eventuallyLogged simula " starts at a scale of 2.0"
          -- The scale is of how large it is shown, not of how many pixels it has
          eventuallyLogged simula ": 640x480 pixels in shared memory"
    runningIn (withSimula <$ needs missing) $
      it "does not scale a window without the configuration" $ \simula ->
        withClient "wev" simula $ do
          eventuallyLogged simula ": 640x480 pixels in shared memory"
          logOf simula >>= (`shouldNotSatisfy` ("starts at a scale" `isInfixOf`))
