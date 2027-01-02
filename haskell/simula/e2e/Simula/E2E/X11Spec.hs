-- | The windows of X11 clients, which the X server of Simula (Xwayland) serves.
module Simula.E2E.X11Spec (spec) where

import Control.Monad (forM_)
import Data.List (isInfixOf, isPrefixOf)
import Simula.E2E.Clients (buildX11TypeClient)
import Simula.E2E.Clipboard (copy, eventuallyCarried, eventuallyPastes, paste)
import Simula.E2E.Configurations (resolutionConfiguration, xwaylandOffConfiguration)
import Simula.E2E.Game (alongWith, eventuallyLogged, eventuallyLoggedWhere, logOf, needs, runningIn, withSimula, withSimulaConfigured)
import Simula.E2E.X11 (eventuallyX11Windows, missingX11, withX11Client, withX11Program, withX11Server, x11Copy, x11Display, x11Paste, x11Windows)
import Test.Hspec (Spec, describe, it, runIO, shouldNotSatisfy)

-- | The tests, given what the tests of the game lack, if they lack something.
spec :: Maybe String -> Spec
spec missing =
  describe "the windows of X11 clients" $ do
    -- The X server of Simula (Xwayland) and a client of it are needed besides what the rest needs
    lacking <- runIO (maybe (missingX11 missing) (pure . Just) missing)
    -- A client of our own, which opens a managed window of the type it is told
    typeClient <- runIO buildX11TypeClient
    let withTypeClient = needs lacking >> (`alongWith` withSimula) <$> typeClient
    runningIn (withSimula <$ needs lacking) $
      it "shows the window of an X11 client" $ \simula -> do
        display <- x11Display simula
        withX11Client simula display $ do
          eventuallyLogged simula "[XWAYLAND] The X server is running"
          eventuallyLogged simula "is an X11 window"
          -- The window is shown with what the client drew, which Xwayland hands over as a DMA-BUF
          -- if the GPU takes it, and in shared memory if not
          eventuallyLoggedWhere simula "a window with pixels of the X11 client" $ \contents ->
            any (\line -> "[WAYLAND] Window " `isPrefixOf` line && any (`isInfixOf` line) [" pixels as a DMA-BUF", " pixels in shared memory"]) (lines contents)
    runningIn (withSimula <$ needs lacking) $ do
      -- The X server starts when the first client connects, and its window manager takes
      -- the selections a moment later; a copy is looked at for a while before it is given up on
      it "pastes in an X11 client the text which a Wayland client copied" $ \simula -> do
        display <- x11Display simula
        withX11Server simula display $ do
          copy simula "from a Wayland client"
          eventuallyPastes (x11Paste simula display) "from a Wayland client"
      it "keeps the characters which are not ASCII between the two" $ \simula -> do
        display <- x11Display simula
        withX11Server simula display $ do
          eventuallyCarried (x11Copy simula display "日本語 ünï") (paste simula) "日本語 ünï"
          copy simula "ça va ✓"
          eventuallyPastes (x11Paste simula display) "ça va ✓"
    runningIn (withSimulaConfigured (Just resolutionConfiguration) <$ needs lacking) $
      it "starts the window of an X11 client at the size of the configuration" $ \simula -> do
        display <- x11Display simula
        withX11Client simula display $ do
          eventuallyLogged simula "is asked to start at 800 by 600"
          -- The X server has the window at that size, not at the one its client chose
          eventuallyX11Windows simula display "800x600"
    runningIn (withSimula <$ needs lacking) $
      it "leaves the size of the window of an X11 client to it without the configuration" $ \simula -> do
        display <- x11Display simula
        withX11Client simula display $ do
          eventuallyLogged simula "is an X11 window"
          logOf simula >>= (`shouldNotSatisfy` ("is asked to start at" `isInfixOf`))
          -- It stays at the size its client chose
          eventuallyX11Windows simula display "xmessage"
          tree <- x11Windows simula display
          tree `shouldNotSatisfy` ("800x600" `isInfixOf`)
    runningIn withTypeClient $
      it "puts a managed window whose type is a popup on its window" $ \(simula, client) -> do
        display <- x11Display simula
        withX11Client simula display $ do
          eventuallyLogged simula "is an X11 window \"Xmessage\""
          withX11Program simula display client ["popup"] $
            eventuallyLoggedWhere simula "a popup by its type, on the window of the first client" $ \contents ->
              any (\line -> "\"typeclient\"" `isInfixOf` line && ", a popup by its type" `isInfixOf` line && ", on window " `isInfixOf` line) (lines contents)
    runningIn withTypeClient $
      it "leaves a dialog in front of the player, as a window" $ \(simula, client) -> do
        display <- x11Display simula
        withX11Client simula display $ do
          eventuallyLogged simula "is an X11 window \"Xmessage\""
          withX11Program simula display client ["dialog"] $ do
            eventuallyLogged simula "is an X11 window \"typeclient\""
            contents <- logOf simula
            let lines' = [line | line <- lines contents, "\"typeclient\"" `isInfixOf` line, "is an X11 window" `isInfixOf` line]
            lines' `shouldNotSatisfy` null
            forM_ lines' $ \line -> do
              line `shouldNotSatisfy` (", a popup by its type" `isInfixOf`)
              line `shouldNotSatisfy` (", on window " `isInfixOf`)
    runningIn (withSimulaConfigured (Just xwaylandOffConfiguration) <$ needs lacking) $
      it "serves no X11 client when _xwayland is off" $ \simula -> do
        eventuallyLogged simula "[XWAYLAND] _xwayland is off in the configuration"
        logOf simula >>= (`shouldNotSatisfy` ("X11 clients are served on" `isInfixOf`))
