{-# LANGUAGE CPP #-}

module Internal.AbiHash where

import Control.Monad.IO.Class (MonadIO (liftIO))
import GHC.Driver.Config.Logger (initLogFlags)
import GHC.Driver.Env (HscEnv (..))
import GHC.Driver.Session (targetProfile)
import GHC.Iface.Binary (CheckHiWay (IgnoreHiWay), TraceBinIFace (QuietBinIFace), readBinIface)
import GHC.Unit.Module.ModIface (ModIface, mi_mod_hash)
import GHC.Utils.Fingerprint (Fingerprint)
import GHC.Utils.Logger (LogFlags (..), log_default_dump_context)
import GHC.Utils.Outputable (ppr, renderWithContext)
import System.FilePath (dropExtension)

#if !MIN_VERSION_GLASGOW_HASKELL(9,14,0,0)

import GHC.Unit.Module.ModIface (mi_final_exts)

#endif

data AbiHash =
  AbiHash {
    path :: String,
    hash :: String
  }
  deriving stock (Eq, Show)

-- | The hash of the interface's whole ABI.
ifaceModHash :: ModIface -> Fingerprint
#if MIN_VERSION_GLASGOW_HASKELL(9,14,0,0)
ifaceModHash = mi_mod_hash
#else
ifaceModHash = mi_mod_hash . mi_final_exts
#endif

showAbiHash :: HscEnv -> ModIface -> String
showAbiHash HscEnv {hsc_dflags} iface =
  dump hsc_dflags (ifaceModHash iface)
  where
    dump dflags = renderWithContext (log_default_dump_context (initLogFlags dflags)) . ppr

readAbiHash ::
  MonadIO m =>
  HscEnv ->
  Maybe String ->
  m (Maybe (ModIface, AbiHash))
readAbiHash hsc_env@HscEnv {hsc_dflags, hsc_NC} (Just path) = do
  let hi_file = dropExtension path
  iface <- liftIO $ readBinIface (targetProfile hsc_dflags) hsc_NC IgnoreHiWay QuietBinIFace hi_file
  pure (Just (iface, AbiHash {path, hash = showAbiHash hsc_env iface}))

readAbiHash _ _ = pure Nothing
