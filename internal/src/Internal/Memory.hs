module Internal.Memory where

import GHC.Stats (GCDetails (..), RTSStats (..), getRTSStats, getRTSStatsEnabled)
import System.Mem (performMajorGC)
import Types.Api (MemoryUsage (..), memoryUsageZero)

-- | Run the garbage collector and snapshot some memory usage using the provided projection.
--
-- This needs the process to be run with @+RTS -T -RTS@.
-- Otherwise, it will return zero.
memoryIfEnabled :: (RTSStats -> MemoryUsage) -> IO MemoryUsage
memoryIfEnabled use =
  getRTSStatsEnabled >>= \case
    False ->
      pure memoryUsageZero
    True -> do
      performMajorGC
      use <$> getRTSStats

-- | Run the garbage collector and snapshot the current memory usage.
--
-- TODO Reuse at all use sites. Those don't perform GC, so might be desynced.
-- Check if GC at the given frequency is a perf issue as well
memoryUsage :: IO MemoryUsage
memoryUsage =
  memoryIfEnabled \ rtsStats ->
    MemoryUsage {
      allocated = rtsStats.gc.gcdetails_mem_in_use_bytes,
      live = rtsStats.gc.gcdetails_live_bytes
    }

-- | Run the garbage collector and snapshot the maximum memory usage.
maxMemoryUsage :: IO MemoryUsage
maxMemoryUsage =
  memoryIfEnabled \ rtsStats ->
    MemoryUsage {
      allocated = rtsStats.max_mem_in_use_bytes,
      live = rtsStats.max_live_bytes
    }
