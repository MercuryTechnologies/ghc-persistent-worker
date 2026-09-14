-- | Incremental recompilation analysis: source diffing, module graph diffing and the staleness closure.
--
-- * 'computeUnitDiff' hashes the sources of a unit and diffs them against the digests of the previous build.
-- * 'moduleGraphDelta' finds modules whose dependency edges changed.
-- * 'staleClosure' computes everything downstream of the changed modules.
module GhcServer.Build.Diff where

import Control.Monad (when)
import Control.Monad.Trans.Except (runExceptT)
import qualified Data.Aeson as Aeson
import Data.Aeson (FromJSON (..), ToJSON (..))
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import qualified Data.Set as Set
import Data.Set (Set)
import GHC.Fingerprint (getFileHash)
import GHC.Generics (Generic)
import GhcServer.Build.Schedule (ModuleInfo (..), ModuleKey (..), resolveFromCachedUnit)
import GhcServer.Cache (loadCachedUnit)
import GhcServer.Data.Unit (Unit (..), UnitCache (..), unitSources)
import Internal.Error (throwText)
import System.Directory.OsPath (doesFileExist, getFileSize, getModificationTime, removeFile)
import System.OsPath (OsPath)
import System.OsPath.Extra (fromOsPath)
import Types.Api (UnitName (..))

-- | Digest of a single source file, stored in the per-unit digest record.
--
-- The modification time gates hashing: if it matches the stored one, the stored digest is reused.
-- Otherwise the file is hashed, so a touch without an edit invalidates nothing.
data SourceDigest =
  SourceDigest {
    -- | Modification time at hashing time, only compared for equality.
    mtime :: String,
    -- | Content digest in the form @md5:size@.
    digest :: String
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

-- | Per-unit digest record: one entry per source file, keyed by absolute path.
type DigestRecord = Map FilePath SourceDigest

-- | The analysis result for one unit, computed before the unit's metadata task runs.
data UnitDiff =
  UnitDiff {
    -- | The unit the analysis was run for.
    unit :: Unit,
    -- | Source files whose content changed or that are new.
    changed :: Set OsPath,
    -- | Fresh digests for all of the unit's sources.
    newDigests :: DigestRecord,
    -- | The unit's module graph from before the metadata refresh.
    -- Empty for units that have never been built.
    oldModules :: Map ModuleKey ModuleInfo,
    -- | The digest record of the previous successful build.
    oldDigests :: DigestRecord,
    -- | Whether the metadata step has to run for this unit.
    runMeta :: Bool,
    -- | Whether the unit's entire module set is stale.
    forceAll :: Bool
  }

-- | Hash a single source file, reusing the stored digest when the mtime is unchanged.
digestSource :: DigestRecord -> OsPath -> IO (FilePath, SourceDigest)
digestSource old src = do
  currentMtime <- show <$> getModificationTime src
  case Map.lookup key old of
    Just stored | stored.mtime == currentMtime -> pure (key, stored)
    _ -> do
      hash <- getFileHash (fromOsPath src)
      size <- getFileSize src
      pure (key, SourceDigest {mtime = currentMtime, digest = show hash ++ ":" ++ show size})
  where
    key = fromOsPath src

-- | Compute fresh digests for a unit's sources and the set of paths whose content changed.
--
-- A source counts as changed when it has no stored digest or when its digest differs.
digestSources :: DigestRecord -> [OsPath] -> IO (Set OsPath, DigestRecord)
digestSources old srcs = do
  entries <- traverse (digestSource old) srcs
  let
    fresh = Map.fromList entries
    changedPaths = Set.fromList
      [ src
      | src <- srcs
      , let key = fromOsPath src
      , ((.digest) <$> Map.lookup key old) /= ((.digest) <$> Map.lookup key fresh)
      ]
  pure (changedPaths, fresh)

-- | Load the unit's digest record from the previous successful build, if present.
loadDigestRecord :: UnitCache -> IO DigestRecord
loadDigestRecord cache =
  doesFileExist cache.sourceDigestsPath >>= \case
    False -> pure Map.empty
    True ->
      Aeson.eitherDecodeFileStrict' (fromOsPath cache.sourceDigestsPath) >>= \case
        Left _ -> pure Map.empty
        Right record -> pure record

-- | Persist a unit's digest record for the next build.
writeDigestRecord :: UnitCache -> DigestRecord -> IO ()
writeDigestRecord cache record =
  Aeson.encodeFile (fromOsPath cache.sourceDigestsPath) record

-- | Analyze a unit: diff its sources against the stored digests and load its previous module graph.
--
-- @rebuild@ discards the stored digests, so every source counts as changed.
computeUnitDiff :: OsPath -> Bool -> Bool -> Unit -> IO UnitDiff
computeUnitDiff outputDir rebuild forceAll unit = do
  when rebuild do
    exists <- doesFileExist unit.cache.sourceDigestsPath
    when exists (removeFile unit.cache.sourceDigestsPath)
  old <- if rebuild then pure Map.empty else loadDigestRecord unit.cache
  (changed, newDigests) <- digestSources old (unitSources unit)
  cached <- doesFileExist unit.cache.cachedUnitPath
  oldModules <- if cached
    then runExceptT (loadCachedUnit unit.cache) >>= \case
      Left err -> throwText err
      Right cu -> pure (maybe Map.empty (resolveFromCachedUnit unit.name outputDir) cu)
    else pure Map.empty
  pure UnitDiff {
    unit,
    changed,
    newDigests,
    oldModules,
    oldDigests = old,
    runMeta = rebuild || not cached || not (Set.null changed),
    forceAll
  }

-- | Modules whose dependency edges differ between the old and the refreshed module graph.
-- This includes new modules.
--
-- Removed modules are not reported, since their dependents have changed edges themselves.
moduleGraphDelta :: Map ModuleKey ModuleInfo -> Map ModuleKey ModuleInfo -> Set ModuleKey
moduleGraphDelta old new =
  Set.fromList
    [ key
    | (key, info) <- Map.toList new
    , ((.deps) <$> Map.lookup key old) /= Just info.deps
    ]

-- | Downstream closure of a set of modules over the module graph.
--
-- Returns the seeds plus every module that transitively depends on a seed.
staleClosure :: Set ModuleKey -> Map ModuleKey ModuleInfo -> Set ModuleKey
staleClosure seeds allModules =
  go seeds (Set.toList seeds)
  where
    reverseEdges :: Map ModuleKey [ModuleKey]
    reverseEdges =
      Map.fromListWith (++)
        [ (dep, [key])
        | (key, info) <- Map.toList allModules
        , dep <- Set.toList info.deps
        ]

    go acc [] = acc
    go acc (k : ks) =
      let
        dependents = [d | d <- Map.findWithDefault [] k reverseEdges, not (Set.member d acc)]
      in go (foldr Set.insert acc dependents) (dependents ++ ks)

-- | Map changed source paths to module keys.
changedModuleKeys :: Set OsPath -> Map ModuleKey ModuleInfo -> Set ModuleKey
changedModuleKeys changedPaths modules =
  Map.keysSet (Map.filter (\ info -> Set.member info.source changedPaths) modules)

-- | Commit the digest records of a batch's units.
--
-- Modules that compiled successfully have their fresh digest committed.
-- Stale modules that failed keep their previous digest, so they are retried on the next request.
--
-- A unit whose metadata task failed is skipped entirely.
commitDigests ::
  Map UnitName UnitDiff ->
  -- | Units whose metadata task itself failed.
  Set UnitName ->
  -- | Every module known to the build.
  Map ModuleKey ModuleInfo ->
  -- | Modules whose compile task completed successfully.
  Set ModuleKey ->
  -- | The stale modules, which were scheduled to compile.
  Set ModuleKey ->
  IO ()
commitDigests diffs metaFailedUnits modules compiledModules stale =
  sequence_
    [ writeDigestRecord d.unit.cache (record d name)
    | (name, d) <- Map.toList diffs
    , not (Set.member name metaFailedUnits)
    ]
  where
    record d name = Map.union (Map.withoutKeys d.newDigests (failedFiles name)) d.oldDigests

    failedFiles name =
      Set.fromList
        [ fromOsPath info.source
        | key <- Set.toList stale
        , key.unit == name
        , not (Set.member key compiledModules)
        , Just info <- [Map.lookup key modules]
        ]

