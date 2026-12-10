-- | What the compositor costs, counted while the game runs so that the log can tell
-- it once a second (@perf@ in @SIMULA_DEBUG@). A window with more pixels, which is
-- what a larger @_outputScale@ makes, has more to copy and to show.
module Simula.Wayland.Perf
  ( Perf,
    emptyPerf,
    noteFrame,
    noteWork,
    notePresent,
    notePixelCopy,
    noteImport,
    noteRendered,
    noteMemory,
    noteWindows,
    reportInterval,
    reportDue,
    describePerf,
    perfNumbers,
  )
where

import Numeric (showFFloat)

-- | How many times something took how long, in milliseconds.
data Stat = Stat
  { statCount :: Int,
    statTotal :: Double,
    statWorst :: Double
  }
  deriving (Eq, Show)

noStat :: Stat
noStat = Stat 0 0 0

addStat :: Double -> Stat -> Stat
addStat ms (Stat count total worst) = Stat (count + 1) (total + ms) (max worst ms)

-- | What has been counted since the last report.
data Perf = Perf
  { -- | The seconds which the frames add up to
    perfElapsed :: Double,
    -- | The time between frames, as the engine tells it
    perfFrames :: Stat,
    -- | What the compositor does in a frame, all of it
    perfWork :: Stat,
    -- | Showing a frame of a window, which is a copy of its pixels or the import of its DMA-BUF
    perfPresents :: Stat,
    -- | The copies of pixels through the CPU
    perfCopies :: Stat,
    -- | The bytes those copies moved
    perfBytes :: Int,
    -- | The DMA-BUFs which were shown without a copy
    perfImports :: Int,
    -- | What the engine says rendering the frame took on the CPU, and on the GPU
    perfRenderCpu :: Stat,
    perfRenderGpu :: Stat,
    -- | The video memory and the memory of textures which the engine uses, in bytes, as
    -- they were when they were last asked
    perfVideoMemory :: Int,
    perfTextureMemory :: Int,
    -- | How many windows of clients were shown when last asked
    perfWindows :: Int
  }
  deriving (Eq, Show)

emptyPerf :: Perf
emptyPerf = Perf 0 noStat noStat noStat noStat 0 0 noStat noStat 0 0 0

-- | A frame of the given length in seconds has passed.
noteFrame :: Double -> Perf -> Perf
noteFrame seconds perf = perf {perfElapsed = perfElapsed perf + seconds, perfFrames = addStat (seconds * 1000) (perfFrames perf)}

-- | The compositor took the given milliseconds in a frame.
noteWork :: Double -> Perf -> Perf
noteWork ms perf = perf {perfWork = addStat ms (perfWork perf)}

-- | Showing a frame of a window took the given milliseconds.
notePresent :: Double -> Perf -> Perf
notePresent ms perf = perf {perfPresents = addStat ms (perfPresents perf)}

-- | A copy of pixels through the CPU took the given milliseconds and moved the bytes.
notePixelCopy :: Double -> Int -> Perf -> Perf
notePixelCopy ms bytes perf = perf {perfCopies = addStat ms (perfCopies perf), perfBytes = perfBytes perf + bytes}

-- | A DMA-BUF was shown without a copy.
noteImport :: Perf -> Perf
noteImport perf = perf {perfImports = perfImports perf + 1}

-- | The engine says that rendering a frame took the milliseconds on the CPU and on the GPU.
-- The GPU time is of a frame a little before this one, and 0 when the engine cannot tell it.
noteRendered :: Double -> Double -> Perf -> Perf
noteRendered cpu gpu perf = perf {perfRenderCpu = addStat cpu (perfRenderCpu perf), perfRenderGpu = addStat gpu (perfRenderGpu perf)}

-- | The engine uses the bytes of video memory, and the bytes of memory for textures, now.
noteMemory :: Int -> Int -> Perf -> Perf
noteMemory video textures perf = perf {perfVideoMemory = video, perfTextureMemory = textures}

-- | The compositor shows the given number of windows of clients now.
noteWindows :: Int -> Perf -> Perf
noteWindows count perf = perf {perfWindows = count}

-- | How many seconds of frames make a report.
reportInterval :: Double
reportInterval = 1

-- | Whether enough has been counted to report.
reportDue :: Perf -> Bool
reportDue perf = perfElapsed perf >= reportInterval

-- | What has been counted, as numbers with names, for a program which reads them (see
-- "Simula.Bench"). The times are in milliseconds, the memory in MiB.
perfNumbers :: Perf -> [(String, Double)]
perfNumbers perf =
  [ ("fps", fps (perfFrames perf)),
    ("frame_avg_ms", average (perfFrames perf)),
    ("frame_worst_ms", statWorst (perfFrames perf)),
    ("work_avg_ms", average (perfWork perf)),
    ("work_worst_ms", statWorst (perfWork perf)),
    ("presents", fromIntegral (statCount (perfPresents perf))),
    ("copy_avg_ms", average (perfCopies perf)),
    ("copy_mib", fromIntegral (perfBytes perf) / 1048576),
    ("imports", fromIntegral (perfImports perf)),
    ("render_cpu_avg_ms", average (perfRenderCpu perf)),
    ("render_gpu_avg_ms", average (perfRenderGpu perf)),
    ("render_gpu_worst_ms", statWorst (perfRenderGpu perf)),
    ("video_mib", fromIntegral (perfVideoMemory perf) / 1048576),
    ("texture_mib", fromIntegral (perfTextureMemory perf) / 1048576),
    ("windows", fromIntegral (perfWindows perf))
  ]
  where
    average (Stat count total _)
      | count == 0 = 0
      | otherwise = total / fromIntegral count
    fps (Stat count total _)
      | total <= 0 = 0
      | otherwise = fromIntegral count * 1000 / total

-- | The line of the log for what has been counted, given the scale of the output.
describePerf :: Int -> Perf -> String
describePerf scale perf =
  "[PERF] scale "
    ++ show scale
    ++ ", "
    ++ one (perfElapsed perf)
    ++ " s: frames "
    ++ stat (perfFrames perf)
    ++ ", fps "
    ++ one (fps (perfFrames perf))
    ++ "; compositor "
    ++ stat (perfWork perf)
    ++ "; presents "
    ++ stat (perfPresents perf)
    ++ "; copies "
    ++ stat (perfCopies perf)
    ++ ", "
    ++ one (fromIntegral (perfBytes perf) / 1048576 :: Double)
    ++ " MiB; DMA-BUFs imported "
    ++ show (perfImports perf)
    ++ "; render cpu "
    ++ stat (perfRenderCpu perf)
    ++ ", gpu "
    ++ stat (perfRenderGpu perf)
    ++ "; memory video "
    ++ one (mebibytes (perfVideoMemory perf))
    ++ " MiB, textures "
    ++ one (mebibytes (perfTextureMemory perf))
    ++ " MiB"
  where
    mebibytes bytes = fromIntegral bytes / 1048576 :: Double
    one value = showFFloat (Just 1) value ""
    -- "30 (avg 0.4 ms, worst 3.1 ms)"; nothing to average when there were none
    stat (Stat count total worst)
      | count == 0 = "0"
      | otherwise = show count ++ " (avg " ++ one (total / fromIntegral count) ++ " ms, worst " ++ one worst ++ " ms)"
    fps (Stat count total _)
      | total <= 0 = 0
      | otherwise = fromIntegral count * 1000 / total
