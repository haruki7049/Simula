module Simula.BenchSpec (spec) where

import Data.List (isInfixOf, nub)
import Data.Maybe (listToMaybe)
import Simula.Bench
  ( Client
      ( Chromium,
        ChromiumBurst,
        Firefox,
        FirefoxBurst,
        Foot,
        FootBlank,
        FootMany,
        FootManyStill,
        FootStill,
        Vkcube
      ),
    Event (..),
    Phase (Phase, phaseClient, phaseDistance, phaseName),
    Row
      ( rowFpsAverage,
        rowFpsLowest,
        rowFrameWorst,
        rowPhase,
        rowSamples,
        rowScale,
        rowStalled
      ),
    Sample (Sample),
    advance,
    begin,
    burstLaunchSeconds,
    burstLaunches,
    chromiumBurstPage,
    chromiumPage,
    clientCommand,
    clientMoves,
    clientRestarts,
    clientWindows,
    currentPhase,
    describePhase,
    describeSample,
    describeTotals,
    doneLine,
    gridOffsets,
    isVrReady,
    minimumPresents,
    parseContextSwitches,
    parseProcessStat,
    parseSample,
    parseTotals,
    problems,
    renderTable,
    renderTotals,
    scenario,
    skippedSamples,
    stalledSeconds,
    summarize,
  )
import Test.Hspec
  ( Spec,
    describe,
    it,
    shouldBe,
    shouldNotSatisfy,
    shouldSatisfy,
  )

-- | All the events of a measurement which is let run for good, a second at a time
allEvents :: [Phase] -> [Event]
allEvents phases = go (0 :: Int) (begin phases)
  where
    go n progress
      | n >= 100000 = []
      | otherwise = let (progress', events) = advance 1 progress in events ++ (if Finished `elem` events then [] else go (n + 1) progress')

sample :: String -> Int -> [(String, Double)] -> Sample
sample = Sample

spec :: Spec
spec = describe "Bench" $ do
  describe "scenario" $ do
    it "begins with the game and no window" $
      take 1 scenario `shouldBe` [Phase "idle" Nothing Nothing 8]
    it "measures both clients near, at the distance windows are opened at, and far" $
      [phaseName p | p <- scenario] `shouldBe` ["idle", "foot-near", "foot-mid", "foot-far", "still-near", "still-mid", "still-far", "blank-near", "blank-mid", "blank-far", "many-near", "many-mid", "manystill-near", "manystill-mid", "vkcube-near", "vkcube-mid", "vkcube-far", "chromium-near", "chromium-mid", "chromium-far", "burst-near", "firefox-near", "firefoxburst-near"]
    it "puts the windows nearer in the first phase of a client than in the last" $
      [phaseDistance p | p <- scenario, phaseClient p == Just Foot] `shouldBe` [Just 0.6, Just 1.5, Just 3.0]

  describe "advance" $ do
    it "begins the first phase at once" $
      snd (advance 0.016 (begin scenario)) `shouldBe` map Began (take 1 scenario)
    it "begins every phase once, in order" $
      [phaseName p | Began p <- allEvents scenario] `shouldBe` map phaseName scenario
    it "starts a client with its first phase, and keeps it for the phases which follow" $
      [c | StartClient c <- allEvents scenario] `shouldBe` [Foot, FootStill, FootBlank, FootMany, FootManyStill, Vkcube, Chromium, ChromiumBurst, Firefox, FirefoxBurst]
    it "closes the windows each time another client takes the place of one" $
      length [() | CloseClients <- allEvents scenario] `shouldBe` 9
    it "closes the windows before it starts the next client" $ do
      let events = allEvents scenario
          position event = length (takeWhile (/= event) events)
      position CloseClients < position (StartClient FootStill) `shouldBe` True
    it "says it is finished once, and after all the phases" $ do
      let events = allEvents scenario
      length [() | Finished <- events] `shouldBe` 1
      last events `shouldBe` Finished
    it "lets a phase last as long as it says" $ do
      let a = Phase "a" Nothing Nothing 3
          b = Phase "b" Nothing Nothing 2
          (begun, firstEvents) = advance 0 (begin [a, b])
          (afterTwo, noEvents) = advance 2 begun
          (afterThree, more) = advance 1 afterTwo
      firstEvents `shouldBe` [Began a]
      noEvents `shouldBe` []
      currentPhase afterTwo `shouldBe` Just a
      currentPhase afterThree `shouldBe` Just b
      more `shouldBe` [Began b]
    it "has no phase before it begins, and after it is over" $ do
      let only = Phase "a" Nothing Nothing 1
          (begun, _) = advance 0 (begin [only])
          (over, events) = advance 1 begun
      currentPhase (begin scenario) `shouldBe` Nothing
      currentPhase over `shouldBe` Nothing
      events `shouldBe` [Finished]
      snd (advance 1 over) `shouldBe` []

  describe "clientCommand" $ do
    it "starts Chromium on Wayland, with a profile of its own which is thrown away" $ do
      let (program, arguments) = clientCommand Chromium
          script = concat arguments
      program `shouldBe` "sh"
      script `shouldSatisfy` isInfixOf "--ozone-platform=wayland"
      script `shouldSatisfy` isInfixOf "--user-data-dir="
      script `shouldSatisfy` isInfixOf "rm -rf"
    it "puts the page of Chromium in an address without a character which the shell or the address would take for its own" $
      filter (`elem` ("#%\"'$`\\" :: String)) (withoutEscapedPercents (chromiumPage ++ chromiumBurstPage)) `shouldBe` ""
    it "starts the browser with the page which draws in bursts again and again, and lets each start end by itself" $ do
      let script = concat (snd (clientCommand ChromiumBurst))
      script `shouldSatisfy` isInfixOf ("seq 1 " ++ show burstLaunches)
      script `shouldSatisfy` isInfixOf ("timeout -s TERM " ++ show burstLaunchSeconds)
      script `shouldSatisfy` isInfixOf "done"
    it "starts Chromium with the page which draws in bursts, and not with the other" $ do
      concat (snd (clientCommand ChromiumBurst)) `shouldSatisfy` isInfixOf chromiumBurstPage
      concat (snd (clientCommand Chromium)) `shouldNotSatisfy` isInfixOf chromiumBurstPage

  describe "clientMoves" $
    it "tells the terminals which stop from the ones which draw all the time" $
      map clientMoves [Foot, FootStill, FootBlank, FootMany, FootManyStill, Vkcube, Chromium, ChromiumBurst, Firefox, FirefoxBurst] `shouldBe` [True, False, False, True, False, True, True, True, True, True]

  describe "clientRestarts" $
    it "tells the client which is started again and again from the others" $
      map clientRestarts [Foot, Vkcube, Chromium, ChromiumBurst, Firefox, FirefoxBurst] `shouldBe` [False, False, False, True, False, True]

  describe "clientWindows" $
    it "tells how many windows a client opens" $
      map clientWindows [Foot, FootStill, FootBlank, FootMany, FootManyStill, Vkcube, Chromium, ChromiumBurst, Firefox, FirefoxBurst] `shouldBe` [1, 1, 1, 4, 4, 1, 1, 1, 1, 1]

  describe "gridOffsets" $ do
    it "puts a single window in the middle" $
      gridOffsets 1 1.5 `shouldBe` [(0, 0)]
    it "puts four windows in a grid of two columns, the first at the upper left" $ do
      let offsets = gridOffsets 4 1.5
      length offsets `shouldBe` 4
      -- left, right, left, right; upper, upper, lower, lower
      map (signum . fst) offsets `shouldBe` [-1, 1, -1, 1]
      map (signum . snd) offsets `shouldBe` [1, 1, -1, -1]
    it "is centered, so that the windows are as high above the middle as below it" $ do
      let offsets = gridOffsets 4 1.5
      sum (map fst offsets) `shouldSatisfy` (\x -> abs x < 1.0e-5)
      sum (map snd offsets) `shouldSatisfy` (\x -> abs x < 1.0e-5)
    it "puts the windows as far from each other as a share of the distance" $ do
      let firstX distance = maybe 0 (abs . fst) (listToMaybe (gridOffsets 4 distance))
      firstX 3 `shouldSatisfy` (\x -> abs (x - 3 * firstX 1) < 1.0e-5)
    it "has a place for every window, and for none when there is none" $ do
      length (gridOffsets 3 1) `shouldBe` 3
      length (gridOffsets 0 1) `shouldBe` 1

  describe "isVrReady" $ do
    it "knows the line which the game writes when the headset has started" $
      isVrReady "[VR] Initialized VR interface." `shouldBe` True
    it "does not take the line of a headset which failed, or any other" $ do
      isVrReady "[VR] Failed to initialize VR interface." `shouldBe` False
      isVrReady "[VR] Not launching VR." `shouldBe` False
      isVrReady "WARNING: OpenXR was requested but failed to start." `shouldBe` False

  describe "the lines of the log" $ do
    it "reads back a sample" $ do
      let line = describeSample "foot-near" 4 [("fps", 119.6), ("render_gpu_avg_ms", 0.25)]
      parseSample line `shouldBe` Just (sample "foot-near" 4 [("fps", 119.6), ("render_gpu_avg_ms", 0.25)])
    it "does not take a line which is not a sample" $ do
      parseSample "[PERF] scale 1, 1.0 s: frames 120" `shouldBe` Nothing
      map (parseSample . describePhase) scenario `shouldBe` map (const Nothing) scenario
      parseSample doneLine `shouldBe` Nothing
      parseSample "" `shouldBe` Nothing
    it "does not take a sample without a scale or a phase" $ do
      parseSample "[BENCH] sample phase=idle fps=60.0" `shouldBe` Nothing
      parseSample "[BENCH] sample scale=1 fps=60.0" `shouldBe` Nothing
    it "tells a phase with its distance" $
      describePhase (Phase "foot-near" (Just Foot) (Just 0.6) 15) `shouldSatisfy` ("name=foot-near distance=0.6 seconds=15.0" `isInfixOf`)

  describe "the totals of a run" $ do
    it "reads what describeTotals has written" $
      parseTotals (describeTotals 2 [("gc_ms", 12.5), ("alloc_mib", 300)]) `shouldBe` Just (2, [("gc_ms", 12.5), ("alloc_mib", 300)])
    it "does not take any other line for it" $
      parseTotals "[BENCH] done" `shouldBe` Nothing
    it "puts a dash where a run lacks a number" $ do
      let table = renderTotals [(1, [("gc_ms", 1)]), (2, [("gc_ms", 2), ("gcs", 3)])]
      table `shouldSatisfy` ("-" `isInfixOf`)
      lines table `shouldSatisfy` ((== 3) . length)

  describe "the numbers the system gives of a process" $ do
    it "reads the time and the faults of /proc/<pid>/stat, whatever is in the name" $
      parseProcessStat "42 (a b) c) S 1 2 3 4 5 6 70 8 90 10 1100 1200 0 0" `shouldBe` Just (1100, 1200, 70, 90)
    it "reads how often the process was put aside" $
      parseContextSwitches "Name:\tgodot\nvoluntary_ctxt_switches:\t12\nnonvoluntary_ctxt_switches:\t3\n" `shouldBe` Just (12, 3)
    it "does not read what is not there" $
      parseContextSwitches "Name:\tgodot\n" `shouldBe` Nothing

  describe "summarize" $ do
    let seconds scale name fpsValues = [sample name scale [("fps", f), ("frame_worst_ms", 1000 / f), ("presents", 1)] | f <- fpsValues]
    it "leaves out the first seconds of a phase" $ do
      let rows = summarize (seconds 1 "foot-near" [10, 10, 10, 10, 120, 120])
      map rowSamples rows `shouldBe` [2]
      map rowFpsAverage rows `shouldBe` [120]
    it "tells the lowest rate and the longest frame" $ do
      let rows = summarize (seconds 1 "idle" (replicate skippedSamples 1 ++ [100, 80, 120]))
      map rowFpsLowest rows `shouldBe` [80]
      map rowFrameWorst rows `shouldBe` [1000 / 80]
    it "makes a row for every phase of every scale, in the order they come" $ do
      let rows = summarize (seconds 1 "idle" [1] ++ seconds 1 "foot-near" [1] ++ seconds 4 "idle" [1])
      [(rowScale r, rowPhase r) | r <- rows] `shouldBe` [(1, "idle"), (1, "foot-near"), (4, "idle")]
    it "has a row of zeros for a phase which has too few seconds" $
      map rowFpsAverage (summarize (seconds 1 "idle" [60, 60])) `shouldBe` [0]

  describe "problems" $ do
    let phases = [Phase "idle" Nothing Nothing 8, Phase "foot-near" (Just Foot) (Just 0.6) 15]
        fine scale name count = [Sample name scale [("fps", 120), ("presents", 60), ("windows", 1)] | _ <- [1 .. skippedSamples + count]]
    it "finds nothing wrong with a complete measurement" $
      problems phases (summarize (fine 1 "idle" 5 ++ fine 1 "foot-near" 11)) `shouldBe` []
    it "finds a phase which has too few seconds" $
      problems phases (summarize (fine 1 "idle" 5 ++ fine 1 "foot-near" 3)) `shouldSatisfy` any ("foot-near" `isInfixOf`)
    it "finds a client which showed no window" $ do
      let noWindow = [Sample "foot-near" 1 [("fps", 120), ("presents", 0), ("windows", 0)] | _ <- [1 .. skippedSamples + 11]]
      problems phases (summarize (fine 1 "idle" 5 ++ noWindow)) `shouldSatisfy` any ("has no window" `isInfixOf`)
    it "finds a client which moves and stopped drawing for some seconds, though it drew before and after" $ do
      let drawing = [Sample "foot-near" 1 [("fps", 120), ("presents", 60), ("windows", 1)] | _ <- [1 .. 6 :: Int]]
          stopped = [Sample "foot-near" 1 [("fps", 120), ("presents", 0), ("windows", 1)] | _ <- [1 .. stalledSeconds]]
          rows = summarize (fine 1 "idle" 5 ++ [Sample "foot-near" 1 [("fps", 120), ("presents", 60), ("windows", 1)] | _ <- [1 .. skippedSamples]] ++ drawing ++ stopped ++ drawing)
      map rowStalled rows `shouldBe` [0, stalledSeconds]
      problems phases rows `shouldSatisfy` any ("stopped drawing" `isInfixOf`)
    it "does not take one second without a frame, as when a client is started again, for a stop" $ do
      let gap = [Sample "foot-near" 1 [("fps", 120), ("presents", 0), ("windows", 1)] | _ <- [1 .. stalledSeconds - 1]]
          drawing = [Sample "foot-near" 1 [("fps", 120), ("presents", 60), ("windows", 1)] | _ <- [1 .. 6 :: Int]]
      problems phases (summarize (fine 1 "idle" 5 ++ fine 1 "foot-near" 0 ++ [Sample "foot-near" 1 [("fps", 120), ("presents", 60), ("windows", 1)] | _ <- [1 .. skippedSamples]] ++ drawing ++ gap ++ drawing)) `shouldBe` []
    it "does not take the short times without a window of a client which is started again and again for a missing window" $ do
      let restarting = [Phase "idle" Nothing Nothing 8, Phase "burst-near" (Just ChromiumBurst) (Just 0.6) 15]
          mostly = [Sample "burst-near" 1 [("fps", 120), ("presents", 30), ("windows", 0.9)] | _ <- [1 .. skippedSamples + 10]]
      problems restarting (summarize (fine 1 "idle" 5 ++ mostly)) `shouldBe` []
      problems phases (summarize (fine 1 "idle" 5 ++ [Sample "foot-near" 1 [("fps", 120), ("presents", 30), ("windows", 0.9)] | _ <- [1 .. skippedSamples + 11]])) `shouldSatisfy` any ("has no window" `isInfixOf`)
    it "finds a client which showed hardly any windows, as one which does not move does" $ do
      let hardly = [Sample "foot-near" 1 [("fps", 120), ("presents", 1), ("windows", 1)] | _ <- [1 .. skippedSamples + 11]]
      problems phases (summarize (fine 1 "idle" 5 ++ hardly)) `shouldSatisfy` any ("1.0 frames of windows each second" `isInfixOf`)
    it "finds a client which opened fewer windows than it should" $ do
      let manyPhases = [Phase "idle" Nothing Nothing 8, Phase "many-near" (Just FootMany) (Just 0.6) 15]
          many shown = [Sample "many-near" 1 [("fps", 120), ("presents", 480), ("windows", shown)] | _ <- [1 .. skippedSamples + 11]]
      problems manyPhases (summarize (fine 1 "idle" 5 ++ many 4)) `shouldBe` []
      problems manyPhases (summarize (fine 1 "idle" 5 ++ many 2)) `shouldSatisfy` any ("only 2.0 of its 4 windows" `isInfixOf`)
    it "does not ask a client which stops for frames of windows, but for a window" $ do
      let stillPhases = [Phase "idle" Nothing Nothing 8, Phase "still-near" (Just FootStill) (Just 0.6) 15]
          still shown = [Sample "still-near" 1 [("fps", 120), ("presents", 0), ("windows", shown)] | _ <- [1 .. skippedSamples + 11]]
      problems stillPhases (summarize (fine 1 "idle" 5 ++ still 1)) `shouldBe` []
      problems stillPhases (summarize (fine 1 "idle" 5 ++ still 0)) `shouldSatisfy` any ("has no window" `isInfixOf`)
    it "takes a client which shows as many as the minimum" $ do
      let enough = [Sample "foot-near" 1 [("fps", 120), ("presents", minimumPresents), ("windows", 1)] | _ <- [1 .. skippedSamples + 11]]
      problems phases (summarize (fine 1 "idle" 5 ++ enough)) `shouldBe` []
    it "does not ask a window of the phase with no client" $ do
      let none = [Sample "idle" 1 [("fps", 120), ("presents", 0), ("windows", 0)] | _ <- [1 .. skippedSamples + 5]]
      problems phases (summarize (none ++ fine 1 "foot-near" 11)) `shouldBe` []
    it "finds a phase which was not measured at a scale which was" $
      problems phases (summarize (fine 1 "idle" 5 ++ fine 1 "foot-near" 11 ++ fine 4 "idle" 5)) `shouldSatisfy` any ("foot-near was not measured" `isInfixOf`)

  describe "renderTable" $ do
    it "has a header and a row for every phase" $ do
      let rows = summarize [Sample "idle" 1 [("fps", 120)] | _ <- [1 .. skippedSamples + 2]]
          table = lines (renderTable rows)
      length table `shouldBe` 2
      take 1 table `shouldSatisfy` all ("fps avg" `isInfixOf`)
    it "aligns the columns" $ do
      let rows = summarize ([Sample "idle" 1 [("fps", 120)] | _ <- [1 .. skippedSamples + 1]] ++ [Sample "vkcube-near" 4 [("fps", 7)] | _ <- [1 .. skippedSamples + 1]])
          table = lines (renderTable rows)
      map length table `shouldSatisfy` (\lengths -> length (nub lengths) == 1)

-- | The text without the percent signs which are written as @%25@, which an address takes for one.
withoutEscapedPercents :: String -> String
withoutEscapedPercents ('%' : '2' : '5' : rest) = withoutEscapedPercents rest
withoutEscapedPercents (c : rest) = c : withoutEscapedPercents rest
withoutEscapedPercents [] = []
