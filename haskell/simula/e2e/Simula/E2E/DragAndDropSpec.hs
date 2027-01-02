-- | Drag and drop between Wayland clients.
module Simula.E2E.DragAndDropSpec (spec) where

import Data.List (isInfixOf, isPrefixOf)
import Simula.E2E.Clients (buildDndClient, eventuallyOutput, withDndClient)
import Simula.E2E.Game (alongWith, eventuallyLogged, eventuallyLoggedWhere, needs, runningIn, withSimulaEnvironment)
import Test.Hspec (Spec, describe, it, runIO)

-- | The tests, given what the tests of the game lack, if they lack something.
spec :: Maybe String -> Spec
spec missing =
  describe "drag and drop" $ do
    -- A client of our own, which drags and drops on itself, is built here. The left button is
    -- pressed and let go of by the game itself (the entry @button@ of SIMULA_DEBUG), as there is
    -- no device to do it, once the pointer is over the window of the client.
    built <- runIO buildDndClient
    let withGame buttons = needs missing >> (\client -> alongWith client (withSimulaEnvironment [("SIMULA_DEBUG", buttons)] Nothing)) <$> built
    runningIn (withGame "button=1+3") $
      it "drops text which a Wayland client drags" $ \(simula, client) ->
        withDndClient simula client [] $ \output -> do
          eventuallyOutput output "READY"
          eventuallyOutput output "STARTED"
          eventuallyLogged simula "[DRAG] A drag started"
          eventuallyOutput output "ENTERED"
          eventuallyOutput output "DROPPED dragged from a Wayland client"
          eventuallyOutput output "FINISHED"
    runningIn (withGame "button=2+6") $
      it "shows the icon of a drag while it goes on, and takes it away after" $ \(simula, client) ->
        withDndClient simula client ["icon"] $ \output -> do
          eventuallyOutput output "STARTED"
          -- The window of the client and the icon are two windows with pixels
          eventuallyLoggedWhere simula "two windows with pixels (the client, and the icon of the drag)" $ \contents ->
            length (filter (\line -> "[WAYLAND] Window " `isPrefixOf` line && " pixels in shared memory" `isInfixOf` line) (lines contents)) >= 2
          eventuallyOutput output "DROPPED dragged from a Wayland client"
          eventuallyLogged simula "[DRAG] The icon of the drag is gone"
    runningIn (withGame "button=1+3") $
      it "cancels a drag which is let go of over no window" $ \(simula, client) ->
        withDndClient simula client ["away"] $ \output -> do
          eventuallyOutput output "ENTERED"
          -- The window takes no input from here on, so the pointer is over none
          eventuallyLogged simula "[DEBUG] The left button is let go of"
          eventuallyOutput output "CANCELLED"
          eventuallyOutput output "LEFT"
