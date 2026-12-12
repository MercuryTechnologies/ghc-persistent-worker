{-# LANGUAGE CPP #-}

-- | The worker's settings: the features in a set, the functions that read and change one, the
-- defaults, and the names the CLI parses.
module SettingsTest (test_settings) where

import Data.Either (isLeft)
import Data.Foldable (for_)
import qualified Data.Set as Set
import Data.Text (Text)
import Hedgehog (assert, (===))
import Internal.Compat.Linkables (support_Linkables)
import Test.Run (unitTest)
import Test.Tasty (TestTree, testGroup)
import Types.FeatureFlags (Feature (..), allFeatures, parseFeatureFlag)
import Types.Settings (
  Settings (..),
  defaultSettings,
  featureOn,
  parseByteSize,
  setFeature,
  toggleFlag,
  )

-- | Every feature with the name the CLI's @--enable@ and @--disable@ take, as the worker
-- accepted them before 'Settings'.
cliNames :: [(Text, Feature)]
cliNames =
  [
    ("fixed-nodes-cache", FeatureFixedNodesCache),
    ("flag-parser", FeatureFlagParser),
    ("concurrent-init-units", FeatureConcurrentInitUnits),
    ("instrument", FeatureInstrument),
    ("lazy-byte-code", FeatureLazyByteCode),
    ("incr-mod-graph", FeatureIncrModGraph),
    ("gbc", FeatureGbc),
    ("concurrent-lazy-byte-code", FeatureConcurrentLazyByteCode)
  ]

-- | Each name parses to its feature, every feature has a name, and anything else is refused.
test_parseFeatureFlag :: TestTree
test_parseFeatureFlag =
  unitTest "feature names" do
    for_ cliNames \ (name, feature) ->
      parseFeatureFlag name === Right feature
    Set.fromList (snd <$> cliNames) === Set.fromList allFeatures
    assert (isLeft (parseFeatureFlag "incremental-build-plan"))
    assert (isLeft (parseFeatureFlag "Instrument"))

-- | The defaults are those of the record 'Settings' replaced: the lazy bytecode loader only
-- with linkables.
test_defaults :: TestTree
test_defaults =
  unitTest "defaults" do
    defaultSettings.features === Set.fromList (
      [FeatureFixedNodesCache, FeatureConcurrentInitUnits, FeatureIncrModGraph]
      ++
      [FeatureLazyByteCode | support_Linkables]
#if defined(GBC)
      ++
      [FeatureGbc]
#endif
      )
    defaultSettings.lazyByteCodeCacheLimit === Nothing

-- | 'setFeature' and 'toggleFlag' change only the feature they name, and 'featureOn' sees the
-- change.
test_access :: TestTree
test_access =
  unitTest "reading and changing a feature" do
    for_ allFeatures \ feature -> do
      let others s = Set.delete feature s.features
          on = setFeature feature True defaultSettings
          off = setFeature feature False defaultSettings
      featureOn feature on === True
      featureOn feature off === False
      others on === others defaultSettings
      others off === others defaultSettings
      featureOn feature (toggleFlag feature defaultSettings)
        === not (featureOn feature defaultSettings)
      toggleFlag feature (toggleFlag feature defaultSettings) === defaultSettings
      setFeature feature True on === on
      let limited x = x {lazyByteCodeCacheLimit = Just 1}
      limited (setFeature feature False on) === limited off

-- | @--max-bytecode@: a number with an optional @k@, @M@ or @G@.
test_parseByteSize :: TestTree
test_parseByteSize =
  unitTest "--max-bytecode sizes" do
    parseByteSize "500" === Right 500
    parseByteSize "2k" === Right 2000
    parseByteSize "3M" === Right 3000000
    parseByteSize "1G" === Right 1000000000
    assert (isLeft (parseByteSize "2K"))
    assert (isLeft (parseByteSize "k"))
    assert (isLeft (parseByteSize ""))
    assert (isLeft (parseByteSize "1.5M"))

test_settings :: TestTree
test_settings =
  testGroup "settings" [
    test_parseFeatureFlag,
    test_defaults,
    test_access,
    test_parseByteSize
  ]
