-- | A measurement which runs by itself (@bench@ in @SIMULA_DEBUG@, and @cabal bench@ which runs the game
-- with it). The compositor starts clients, puts their windows at distances in front of the head
-- and tells the log which phase it is in, with a line of numbers for every second (see
-- "Simula.Wayland.Perf"); this module holds what does not need the game: the phases, the lines
-- of the log, and the table which is made of them.
module Simula.Bench
  ( -- * The phases
    Client (..),
    clientCommand,
    chromiumPage,
    chromiumBurstPage,
    firefoxLaunch,
    firefoxBurstLaunches,
    firefoxBurstLaunchSeconds,
    stalledSeconds,
    burstLaunches,
    burstLaunchSeconds,
    clientMoves,
    clientRestarts,
    clientWindows,
    gridOffsets,
    Phase (..),
    scenario,
    skippedSamples,
    minimumPresents,

    -- * Running them
    Progress,
    begin,
    advance,
    Event (..),
    currentPhase,

    -- * The log
    vrReadyLine,
    isVrReady,
    benchPrefix,
    describePhase,
    describeSample,
    doneLine,
    Sample (..),
    parseSample,
    describeTotals,
    parseTotals,
    parseProcessStat,
    parseContextSwitches,

    -- * The table
    Row (..),
    summarize,
    renderTable,
    renderTotals,
    problems,
  )
where

import Data.List (group, isInfixOf, nub, sortOn, stripPrefix)
import Data.Maybe (isJust, mapMaybe)
import Numeric (showFFloat)
import Text.Read (readMaybe)

-- | A client which gives the compositor something to show.
data Client
  = -- | A terminal which prints without a stop, so that all of its window changes every frame (shared memory)
    Foot
  | -- | Four terminals at once, each of which draws all the time: what a few large windows which
    -- all change every frame cost together (shared memory)
    FootMany
  | -- | Four terminals which print once and then stop: a few large windows which do not change, as
    -- when one of them is used and the rest are left open. What they cost is what drawing them costs, and
    -- not what copying them costs.
    FootManyStill
  | -- | A terminal which prints once and then stops, so that its window does not change after that
    -- (shared memory); with it, the cost of showing a window which does not move is told from the
    -- cost of copying one which does
    FootStill
  | -- | A terminal which shows nothing: its window is of one color and does not change, and its
    -- buffer is as large as that of 'FootStill'. With it, what the picture holds is told from how
    -- large the window is: the pixels of a blank window cost as many to sample, but are easy to
    -- encode for a headset which is streamed to.
    FootBlank
  | -- | A turning cube which draws with the GPU (a DMA-BUF). It draws at the size it is given, whatever
    -- the scale of the output is.
    Vkcube
  | -- | A browser (Chromium, on Wayland) which shows a page with a square that turns all the time, so
    -- that its window changes every frame. It draws with the GPU (a DMA-BUF), and, like a client of
    -- Electron such as Discord, commits its buffers with explicit synchronization.
    Chromium
  | -- | The same browser with a page which draws in bursts: its square turns for half a second and
    -- then stays still for half a second, again and again. A client of this kind (a page which loads,
    -- Discord) has times in which it commits a buffer every frame and times in which it commits none,
    -- and was seen to stop drawing in the game after such a time. It is started again and again, as
    -- the stop does not come every time (see 'burstLaunches').
    ChromiumBurst
  | -- | Firefox, on Wayland, with the page of 'Chromium': a window of a browser with its tabs and bars,
    -- whose content is drawn on a subsurface (a DMA-BUF) and the rest in shared memory. A window of
    -- the player's browser was seen to show nothing new while it heard the keys, so this tells whether
    -- a browser of this kind goes on to be shown.
    Firefox
  | -- | Firefox with the page of 'ChromiumBurst', started again and again (see 'firefoxBurstLaunches')
    FirefoxBurst
  deriving (Eq, Show)

-- | The program and the arguments which start the client.
clientCommand :: Client -> (FilePath, [String])
clientCommand Foot = ("foot", ["-e", "sh", "-c", "while :; do printf '\\033[H'; seq 1 200; done"])
clientCommand FootMany =
  ( "sh",
    [ "-c",
      "for i in 1 2 3 4; do foot -e sh -c \"while :; do printf '\\\\033[H'; seq 1 200; done\" & done; wait"
    ]
  )
clientCommand FootManyStill =
  ( "sh",
    [ "-c",
      "for i in 1 2 3 4; do foot -e sh -c \"seq 1 200; sleep 100000\" & done; wait"
    ]
  )
clientCommand FootStill = ("foot", ["-e", "sh", "-c", "seq 1 200; sleep 100000"])
clientCommand FootBlank = ("foot", ["-e", "sh", "-c", "sleep 100000"])
clientCommand Vkcube = ("vkcube", [])
clientCommand Chromium =
  ( "sh",
    [ "-c",
      "dir=$(mktemp -d) && "
        ++ chromiumLaunch chromiumPage
        ++ "; status=$?; rm -rf \"$dir\"; exit $status"
    ]
  )
clientCommand ChromiumBurst =
  ( "sh",
    [ "-c",
      "for i in $(seq 1 "
        ++ show burstLaunches
        ++ "); do dir=$(mktemp -d); timeout -s TERM "
        ++ show burstLaunchSeconds
        ++ " "
        ++ chromiumLaunch chromiumBurstPage
        ++ "; rm -rf \"$dir\"; done"
    ]
  )

clientCommand Firefox =
  ( "sh",
    [ "-c",
      "dir=$(mktemp -d) && "
        ++ firefoxLaunch chromiumPage
        ++ "; status=$?; rm -rf \"$dir\"; exit $status"
    ]
  )
clientCommand FirefoxBurst =
  ( "sh",
    [ "-c",
      "for i in $(seq 1 "
        ++ show firefoxBurstLaunches
        ++ "); do dir=$(mktemp -d); timeout -s TERM "
        ++ show firefoxBurstLaunchSeconds
        ++ " "
        ++ firefoxLaunch chromiumBurstPage
        ++ "; rm -rf \"$dir\"; done"
    ]
  )

-- | How many times 'FirefoxBurst' starts the browser, and for how many seconds each time. Firefox
-- takes a few seconds to show its window, so the time is longer than that of Chromium.
firefoxBurstLaunches, firefoxBurstLaunchSeconds :: Int
firefoxBurstLaunches = 15
firefoxBurstLaunchSeconds = 8

-- | The command which starts Firefox with the page, in the profile in @$dir@: the one of the player is
-- left alone and no other instance of the browser takes the window over.
firefoxLaunch :: String -> String
firefoxLaunch page =
  "env MOZ_ENABLE_WAYLAND=1 firefox --no-remote --profile \"$dir\" \"data:text/html,"
    ++ page
    ++ "\""

-- | How many times 'ChromiumBurst' starts the browser, and for how many seconds each time. It stops
-- drawing now and then right after it starts (about one start in ten, in what was measured), so it is
-- started again and again, and the benchmark tells when one of them does not draw (see 'problems').
burstLaunches, burstLaunchSeconds :: Int
burstLaunches = 40
burstLaunchSeconds = 4

-- | The command which starts Chromium with the page, in the profile in @$dir@: the one of the user is
-- left alone and no other instance of the browser takes the window over; as an application, it has no
-- tabs or bars, and the page is in the address (no hashes, percent signs or quotes in it, which the
-- address or the shell would take for their own).
chromiumLaunch :: String -> String
chromiumLaunch page =
  "chromium --ozone-platform=wayland --user-data-dir=\"$dir\" --no-first-run --no-default-browser-check --disable-extensions --app=\"data:text/html,"
    ++ page
    ++ "\""

-- | The page which 'ChromiumBurst' shows: the square turns during the first half of every second, and
-- stays where it is during the second half, so that nothing is drawn then. A percent sign of the style
-- is written as @%25@, as the address needs.
chromiumBurstPage :: String
chromiumBurstPage =
  "<style>body{margin:0;background:black}div{width:300px;height:300px;margin:200px;background:lime;animation-name:r;animation-duration:1s;animation-timing-function:linear;animation-iteration-count:infinite}@keyframes r{0%25{transform:rotate(0deg)}50%25{transform:rotate(180deg)}100%25{transform:rotate(180deg)}}</style><div></div>"

-- | The page which 'Chromium' shows: a green square which turns without a stop.
chromiumPage :: String
chromiumPage =
  "<style>body{margin:0;background:black}div{width:300px;height:300px;margin:200px;background:lime;animation-name:r;animation-duration:4s;animation-timing-function:linear;animation-iteration-count:infinite}@keyframes r{to{transform:rotate(360deg)}}</style><div></div>"

-- | Whether the window of the client changes all the time, so that it has to be copied every frame.
clientMoves :: Client -> Bool
clientMoves FootStill = False
clientMoves FootManyStill = False
clientMoves FootBlank = False
clientMoves _ = True

-- | Whether the client is started again and again, so that it has no window for a short time now and then.
clientRestarts :: Client -> Bool
clientRestarts ChromiumBurst = True
clientRestarts FirefoxBurst = True
clientRestarts _ = False

-- | How many windows the client opens.
clientWindows :: Client -> Int
clientWindows FootMany = 4
clientWindows FootManyStill = 4
clientWindows _ = 1

-- | Where the windows of a phase go, as how far to the right and how far upward of the middle of the
-- view, in meters, given how many windows there are and how far from the head they are put: in a
-- grid of two columns. The windows are as far from each other as a share of their distance, so
-- that they are as close in the view whatever the distance is, and overlap when they are near.
gridOffsets :: Int -> Float -> [(Float, Float)]
gridOffsets count distance
  | count <= 1 = [(0, 0)]
  | otherwise =
      [ ( (fromIntegral (index `mod` 2) * 2 - 1) * halfWidth,
          ((fromIntegral rows - 1) / 2 - fromIntegral (index `div` 2)) * 2 * halfHeight
        )
      | index <- [0 .. count - 1]
      ]
  where
    rows = (count + 1) `div` 2 :: Int
    halfWidth = 0.27 * distance
    halfHeight = 0.17 * distance

-- | A stretch of the measurement: which client runs, how far from the head its windows are, and
-- for how many seconds.
data Phase = Phase
  { phaseName :: String,
    phaseClient :: Maybe Client,
    -- | The distance in meters in front of the head to which the windows are put, if they are
    phaseDistance :: Maybe Float,
    phaseSeconds :: Double
  }
  deriving (Eq, Show)

-- | What is measured: the game with no window, and then every client near, at the distance
-- windows are opened at, and far.
scenario :: [Phase]
scenario =
  Phase "idle" Nothing Nothing 8
    : [ Phase (clientName client ++ "-" ++ label) (Just client) (Just distance) (secondsOf client)
      | client <- [Foot, FootStill, FootBlank, FootMany, FootManyStill, Vkcube, Chromium, ChromiumBurst, Firefox, FirefoxBurst],
        (label, distance) <- distancesOf client
      ]
  where
    -- A few windows are put near, where they overlap, and at the usual distance
    -- The distance does not matter to the stop of the browser, so it is measured near only, for long
    distancesOf ChromiumBurst = [("near", 0.6)]
    distancesOf Firefox = [("near", 0.6)]
    distancesOf FirefoxBurst = [("near", 0.6)]
    distancesOf FootMany = [("near", 0.6), ("mid", 1.5)]
    distancesOf FootManyStill = [("near", 0.6), ("mid", 1.5)]
    distancesOf _ = [("near", 0.6), ("mid", 1.5), ("far", 3.0)]
    -- Long enough for a few tens of starts, and shorter than the starts there are, so that the browser
    -- is there until the phase ends
    secondsOf ChromiumBurst = 120
    secondsOf Firefox = 30
    secondsOf FirefoxBurst = 120
    secondsOf _ = 15
    clientName Foot = "foot"
    clientName FootStill = "still"
    clientName FootBlank = "blank"
    clientName FootMany = "many"
    clientName FootManyStill = "manystill"
    clientName Vkcube = "vkcube"
    clientName Chromium = "chromium"
    clientName ChromiumBurst = "burst"
    clientName Firefox = "firefox"
    clientName FirefoxBurst = "firefoxburst"

-- | How many of the first seconds of a phase are left out of its numbers: a client takes some
-- time to appear, and its window to be drawn.
skippedSamples :: Int
skippedSamples = 4

-- | How many frames of windows a client has to show each second, on the average, for what it
-- costs to be measured: a client which shows hardly any is not a load, and its phase says
-- nothing. A terminal which prints without a stop shows one every frame.
minimumPresents :: Double
minimumPresents = 10

-- | How many seconds in a row without a frame of windows make a client which moves one which has
-- stopped drawing. A client which is started again shows nothing for a second at the most.
stalledSeconds :: Int
stalledSeconds = 2

-- | Where the measurement is: the phases to come, and how long the present one has lasted.
data Progress = Progress
  { progressNext :: [Phase],
    progressCurrent :: Maybe (Phase, Double)
  }
  deriving (Eq, Show)

-- | The beginning, with the phases.
begin :: [Phase] -> Progress
begin phases = Progress phases Nothing

-- | The phase which is on.
currentPhase :: Progress -> Maybe Phase
currentPhase = fmap fst . progressCurrent

-- | What the compositor is to do.
data Event
  = -- | A phase has begun
    Began Phase
  | -- | The windows of the clients are to be closed
    CloseClients
  | StartClient Client
  | -- | Everything has been measured
    Finished
  deriving (Eq, Show)

-- | Lets the seconds pass. A phase ends when its time is up, and the next begins; it brings
-- another client if it needs one. Once the last has ended, 'Finished' comes once.
advance :: Double -> Progress -> (Progress, [Event])
advance seconds progress = case progressCurrent progress of
  Nothing -> start progress Nothing
  Just (phase, spent)
    | spent + seconds < phaseSeconds phase -> (progress {progressCurrent = Just (phase, spent + seconds)}, [])
    | otherwise -> start progress (Just phase)
  where
    start current before = case progressNext current of
      [] -> case before of
        Nothing -> (current, [])
        Just _ -> (Progress [] Nothing, [Finished])
      next : rest ->
        ( Progress rest (Just (next, 0)),
          clientChange (before >>= phaseClient) (phaseClient next) ++ [Began next]
        )
    -- Another client replaces the one which runs; the same one goes on
    clientChange old new
      | old == new = []
      | otherwise = [CloseClients | isJust old] ++ map StartClient (maybe [] pure new)

-- Lines of the log ------------------------------------------------------------

-- | The line which the game writes when the headset has started (see "Simula").
vrReadyLine :: String
vrReadyLine = "[VR] Initialized VR interface"

-- | Whether the line of the log says that the headset has started.
isVrReady :: String -> Bool
isVrReady line = vrReadyLine `isInfixOf` line

-- | What the lines of the measurement start with, so that the program which reads the log knows them.
benchPrefix :: String
benchPrefix = "[BENCH] "

-- | The line which tells that a phase has begun.
describePhase :: Phase -> String
describePhase phase =
  benchPrefix
    ++ "phase name="
    ++ phaseName phase
    ++ " distance="
    ++ maybe "none" show (phaseDistance phase)
    ++ " seconds="
    ++ show (phaseSeconds phase)

-- | The line for a second of a phase: the numbers (see 'Simula.Wayland.Perf.perfNumbers'), given the scale.
describeSample :: String -> Int -> [(String, Double)] -> String
describeSample name scale numbers =
  benchPrefix ++ "sample phase=" ++ name ++ " scale=" ++ show scale ++ concat [' ' : key ++ "=" ++ showFFloat (Just 3) value "" | (key, value) <- numbers]

-- | The line which tells that there is nothing more to measure.
doneLine :: String
doneLine = benchPrefix ++ "done"

-- | The line for what the whole run came to, which the runtime system of Haskell has counted (see
-- "GHC.Stats"), given the scale. The same words as the numbers of a second.
describeTotals :: Int -> [(String, Double)] -> String
describeTotals scale numbers =
  benchPrefix ++ "totals scale=" ++ show scale ++ concat [' ' : key ++ "=" ++ showFFloat (Just 3) value "" | (key, value) <- numbers]

-- | Reads a line which 'describeTotals' has made: the scale and the numbers. Nothing for any other line.
parseTotals :: String -> Maybe (Int, [(String, Double)])
parseTotals line = do
  rest <- stripPrefix (benchPrefix ++ "totals ") (dropWhile (/= '[') line)
  fields <- mapM pair (words rest)
  scale <- lookup "scale" fields >>= readMaybe
  pure (scale, [(key, value) | (key, text) <- fields, key /= "scale", Just value <- [readMaybe text]])
  where
    pair word = case break (== '=') word of
      (key, '=' : value) | not (null key) -> Just (key, value)
      _ -> Nothing

-- | What the system says of a process in @/proc/<pid>/stat@: the user and system time in clock
-- ticks, and the page faults which did not read the disk and which did. The name of the process
-- (in parentheses) may hold spaces, so the fields are counted from the last parenthesis.
parseProcessStat :: String -> Maybe (Int, Int, Int, Int)
parseProcessStat text = case words (afterLastParenthesis text) of
  fields | length fields >= 13 -> do
    minor <- readMaybe (fields !! 7)
    major <- readMaybe (fields !! 9)
    user <- readMaybe (fields !! 11)
    system <- readMaybe (fields !! 12)
    pure (user, system, minor, major)
  _ -> Nothing
  where
    afterLastParenthesis t = reverse (takeWhile (/= ')') (reverse t))

-- | What the system says in @/proc/<pid>/status@ of how often the process was put aside: the
-- times it gave up the processor itself, and the times it was made to.
parseContextSwitches :: String -> Maybe (Int, Int)
parseContextSwitches text = (,) <$> field "voluntary_ctxt_switches:" <*> field "nonvoluntary_ctxt_switches:"
  where
    field name = case [rest | line <- lines text, Just rest <- [stripPrefix name line]] of
      (rest : _) -> readMaybe (filter (/= ' ') (filter (/= '\t') rest))
      [] -> Nothing

-- | A second of a phase.
data Sample = Sample
  { samplePhase :: String,
    sampleScale :: Int,
    sampleNumbers :: [(String, Double)]
  }
  deriving (Eq, Show)

-- | Reads a line of the log which 'describeSample' has made. Nothing for any other line.
parseSample :: String -> Maybe Sample
parseSample line = do
  rest <- stripPrefix (benchPrefix ++ "sample ") (dropWhile (/= '[') line)
  fields <- mapM pair (words rest)
  phase <- lookup "phase" fields
  scale <- lookup "scale" fields >>= readMaybe
  pure (Sample phase scale [(key, value) | (key, text) <- fields, key `notElem` ["phase", "scale"], Just value <- [readMaybe text]])
  where
    pair word = case break (== '=') word of
      (key, '=' : value) | not (null key) -> Just (key, value)
      _ -> Nothing

-- The table -------------------------------------------------------------------

-- | What a phase came to, at a scale.
data Row = Row
  { rowScale :: Int,
    rowPhase :: String,
    -- | How many seconds are counted
    rowSamples :: Int,
    rowFpsAverage :: Double,
    rowFpsLowest :: Double,
    -- | The longest frame of all of them, in milliseconds
    rowFrameWorst :: Double,
    -- | The frame which only a twentieth, and a hundredth, of the frames of a second are slower than,
    -- in milliseconds, averaged over the seconds of the phase
    rowFrameP95 :: Double,
    rowFrameP99 :: Double,
    rowGpuAverage :: Double,
    rowGpuWorst :: Double,
    rowWorkAverage :: Double,
    -- | The pixels which were copied through the CPU each second, in MiB
    rowCopyMib :: Double,
    -- | How many frames of windows were shown each second, on the average
    rowPresents :: Double,
    -- | How many windows of clients were there, on the average
    rowShown :: Double,
    -- | The milliseconds the garbage collector took each second, and the MiB allocated each second;
    -- 0 when the runtime system did not count
    rowGcMs :: Double,
    rowAllocMib :: Double,
    -- | The most seconds in a row in which no frame of windows was shown
    rowStalled :: Int
  }
  deriving (Eq, Show)

-- | Makes a row for every phase of every scale, in the order they first come in. The first
-- 'skippedSamples' seconds of a phase are left out.
summarize :: [Sample] -> [Row]
summarize samples =
  [ row scale name (drop skippedSamples [s | s <- samples, sampleScale s == scale, samplePhase s == name])
  | (scale, name) <- nub [(sampleScale s, samplePhase s) | s <- samples]
  ]
  where
    row scale name used =
      Row
        { rowScale = scale,
          rowPhase = name,
          rowSamples = length used,
          rowFpsAverage = mean (values "fps" used),
          rowFpsLowest = lowest (values "fps" used),
          rowFrameWorst = highest (values "frame_worst_ms" used),
          rowFrameP95 = mean (values "frame_p95_ms" used),
          rowFrameP99 = mean (values "frame_p99_ms" used),
          rowGpuAverage = mean (values "render_gpu_avg_ms" used),
          rowGpuWorst = highest (values "render_gpu_worst_ms" used),
          rowWorkAverage = mean (values "work_avg_ms" used),
          rowCopyMib = mean (values "copy_mib" used),
          rowPresents = mean (values "presents" used),
          rowShown = mean (values "windows" used),
          rowGcMs = mean (values "gc_ms" used),
          rowAllocMib = mean (values "alloc_mib" used),
          rowStalled = longestZeros (values "presents" used)
        }
    values key = mapMaybe (lookup key . sampleNumbers)
    -- The most numbers in a row which are zero
    longestZeros xs = maximum (0 : [length run | run <- group (map (== 0) xs), and run])
    mean [] = 0
    mean xs = sum xs / fromIntegral (length xs)
    lowest [] = 0
    lowest xs = minimum xs
    highest [] = 0
    highest xs = maximum xs

-- | What is wrong with the measurement, in words: a phase which has too few seconds, or a client
-- which has no window, or one which moves and showed too few frames. A table which has any of these cannot be trusted.
problems :: [Phase] -> [Row] -> [String]
problems phases rows =
  concat
    [ [ "scale " ++ show (rowScale row) ++ ", " ++ rowPhase row ++ ": only " ++ show (rowSamples row) ++ " seconds are counted, " ++ show wanted ++ " were to be"
      | rowSamples row < wanted
      ]
        ++ [ "scale "
               ++ show (rowScale row)
               ++ ", "
               ++ rowPhase row
               ++ ": the client has "
               ++ ( if rowShown row < 1
                      then
                        "no window"
                      else
                        "only "
                          ++ showFFloat (Just 1) (rowShown row) ""
                          ++ " of its "
                          ++ show (clientWindows client)
                          ++ " windows"
                  )
           | rowSamples row > 0,
             Just client <- [phaseClient phase],
             rowShown row < fromIntegral (clientWindows client) * (if clientRestarts client then 0.5 else 1) - 0.05
           ]
        ++ [ "scale " ++ show (rowScale row) ++ ", " ++ rowPhase row ++ ": the client stopped drawing: it showed no frame of windows for " ++ show (rowStalled row) ++ " seconds in a row, though its window changes all the time"
           | Just client <- [phaseClient phase],
             clientMoves client,
             rowStalled row >= stalledSeconds
           ]
        ++ [ "scale " ++ show (rowScale row) ++ ", " ++ rowPhase row ++ ": the client showed " ++ showFFloat (Just 1) (rowPresents row) "" ++ " frames of windows each second, and at least " ++ show (round minimumPresents :: Int) ++ " are needed for it to be a load"
           | Just client <- [phaseClient phase],
             clientMoves client,
             rowSamples row > 0,
             rowPresents row < minimumPresents
           ]
    | row <- rows,
      phase <- take 1 [p | p <- phases, phaseName p == rowPhase row],
      -- A second in a minute may be lost, as the game does not tell the seconds to the dot
      let wanted = max 1 (floor (phaseSeconds phase) - skippedSamples - 1 - floor (phaseSeconds phase) `div` 60)
    ]
    ++ [ "scale " ++ show scale ++ ": " ++ name ++ " was not measured"
       | scale <- nub (map rowScale rows),
         name <- map phaseName phases,
         (scale, name) `notElem` [(rowScale r, rowPhase r) | r <- rows]
       ]

-- | The table as text, a row for every phase of every scale.
renderTable :: [Row] -> String
renderTable rows = unlines (map line (header : map cells (sortOn rowScale' rows)))
  where
    rowScale' = rowScale
    header = ["scale", "phase", "secs", "fps avg", "fps low", "frame p95 ms", "frame p99 ms", "frame worst ms", "gpu avg ms", "gpu worst ms", "work avg ms", "copy MiB/s", "frames/s", "windows", "gc ms/s", "alloc MiB/s"]
    cells r =
      [ show (rowScale r),
        rowPhase r,
        show (rowSamples r),
        one (rowFpsAverage r),
        one (rowFpsLowest r),
        one (rowFrameP95 r),
        one (rowFrameP99 r),
        one (rowFrameWorst r),
        one (rowGpuAverage r),
        one (rowGpuWorst r),
        one (rowWorkAverage r),
        one (rowCopyMib r),
        one (rowPresents r),
        one (rowShown r),
        one (rowGcMs r),
        one (rowAllocMib r)
      ]
    one value = showFFloat (Just 1) value ""
    widths = [maximum (map length column) | column <- columns (header : map cells rows)]
    columns table = [map (!! i) table | i <- [0 .. length header - 1]]
    line cellsOfRow = unwords [pad width cell | (width, cell) <- zip widths cellsOfRow]
    pad width cell = replicate (width - length cell) ' ' ++ cell

-- | What every run came to as a whole, a row for every scale and a column for every name which
-- any of them has, in the order they first come in. A run which lacks one has a dash there.
renderTotals :: [(Int, [(String, Double)])] -> String
renderTotals runs = unlines (map line (header : map cells runs))
  where
    names = nub (concatMap (map fst . snd) runs)
    header = "scale" : names
    cells (scale, numbers) = show scale : [maybe "-" (\value -> showFFloat (Just 1) value "") (lookup name numbers) | name <- names]
    widths = [maximum (map length column) | column <- [map (!! i) (header : map cells runs) | i <- [0 .. length header - 1]]]
    line cellsOfRow = unwords [replicate (width - length cell) ' ' ++ cell | (width, cell) <- zip widths cellsOfRow]
