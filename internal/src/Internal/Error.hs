module Internal.Error where

import Control.Exception (AsyncException (..), Exception (..), SomeException, throwIO)
import qualified Control.Monad.Catch as MC
import Control.Monad.Catch (MonadThrow, throwM)
import Control.Monad.IO.Class (MonadIO, liftIO)
import qualified Data.Text as Text
import Data.Text (Text)
import GHC (DynFlags, Ghc, GhcException (..), GhcMonad, getSessionDynFlags, noSrcSpan, printException)
import GHC.Data.Bag (listToBag)
import GHC.Data.FastString (mkFastString)
import GHC.Driver.Config.Diagnostic (initDiagOpts)
import GHC.Driver.DynFlags (HasDynFlags (..))
import GHC.Driver.Env (HscEnv (..))
import GHC.Driver.Errors.Types (DriverMessage (..), DriverMessages, GhcMessage (..))
import GHC.Types.Error (
  DiagnosticReason (..),
  Messages,
  MsgEnvelope,
  mkMessages,
  mkPlainDiagnostic,
  mkSimpleUnknownDiagnostic,
  noHints,
  singleMessage,
  )
import GHC.Types.SourceError (SourceError)
import GHC.Types.SrcLoc (mkGeneralSrcSpan)
import GHC.Utils.Error (mkPlainMsgEnvelope)
import GHC.Utils.Outputable (Outputable (..), SDoc, text)
import Internal.Compat.Gbc (throwErrorsFor)
import Prelude hiding (log)
import Types.Log (Logger (..))

handleExceptions :: Logger -> a -> Ghc a -> Ghc a
handleExceptions logger errResult =
  MC.handle \ e -> do
    handler e
    pure errResult
  where
    handler exception
      | Just (se :: SourceError) <- fromException exception
      = printException se

      | Just UserInterrupt <- fromException exception
      = liftIO $ throwIO UserInterrupt

      | otherwise
      = do
        fm (show (Panic (show exception)))
        liftIO $ throwIO exception

    fm = liftIO . logger.fatal . text

throwErrorsWithContext ::
  MonadIO m =>
  HasDynFlags m =>
  (a -> GhcMessage) ->
  Messages a ->
  m b
throwErrorsWithContext toMessage errs = do
  dflags <- getDynFlags
  throwErrorsFor dflags (toMessage <$> errs)

eitherMessages ::
  MonadIO m =>
  HasDynFlags m =>
  (a -> GhcMessage) ->
  Either (Messages a) b ->
  m b
eitherMessages toMessage = \case
  Right b -> pure b
  Left errs -> throwErrorsWithContext toMessage errs

eitherMessagesIO ::
  HscEnv ->
  (a -> GhcMessage) ->
  Either (Messages a) b ->
  IO b
eitherMessagesIO hsc_env toMessage = \case
  Right b -> pure b
  Left errs -> throwErrorsFor hsc_env.hsc_dflags (toMessage <$> errs)

noteGhc ::
  MonadIO m =>
  String ->
  Maybe a ->
  m a
noteGhc msg =
  maybe (liftIO (throwIO (Panic msg))) pure

notePpr ::
  MonadIO m =>
  Outputable doc =>
  String ->
  doc ->
  Maybe a ->
  m a
notePpr msg doc =
  maybe (liftIO (throwIO (PprPanic msg (ppr doc)))) pure

listToMessages :: [MsgEnvelope a] -> Messages a
listToMessages = mkMessages . listToBag

unknownMessage ::
  DiagnosticReason ->
  Maybe String ->
  DynFlags ->
  SDoc ->
  MsgEnvelope DriverMessage
unknownMessage reason location dflags doc =
  mkPlainMsgEnvelope diagOpts (maybe noSrcSpan (mkGeneralSrcSpan . mkFastString) location) msg
  where
    msg =
      DriverUnknownMessage $
      mkSimpleUnknownDiagnostic $
      mkPlainDiagnostic reason noHints $
      doc

    diagOpts = initDiagOpts dflags

unknownMessages ::
  DiagnosticReason ->
  Maybe String ->
  DynFlags ->
  SDoc ->
  DriverMessages
unknownMessages reason location dflags doc =
  singleMessage (unknownMessage reason location dflags doc)

unknownError ::
  Maybe String ->
  DynFlags ->
  SDoc ->
  MsgEnvelope DriverMessage
unknownError = unknownMessage ErrorWithoutFlag

unknownErrors ::
  Maybe String ->
  DynFlags ->
  SDoc ->
  DriverMessages
unknownErrors = unknownMessages ErrorWithoutFlag

-- | Throw a single GHC driver error.
--
-- A convenience wrapper around @unknownErrors@ that uses @worker@ as the source location and provides @DynFlags@.
-- Intended to be the standard interface for reporting errors occurring in worker logic, to be evolved.
workerError ::
  GhcMonad m =>
  SDoc ->
  m a
workerError reason = do
  dflags <- getSessionDynFlags
  throwErrorsFor dflags (GhcDriverMessage <$> unknownErrors (Just "worker") dflags reason)

workerErrorIO ::
  HscEnv ->
  SDoc ->
  IO a
workerErrorIO hsc_env reason =
  throwErrorsFor hsc_env.hsc_dflags (GhcDriverMessage <$> unknownErrors (Just "worker") hsc_env.hsc_dflags reason)

eitherWorkerError ::
  GhcMonad m =>
  Either SDoc a ->
  m a
eitherWorkerError =
  either workerError pure

throwText :: MonadIO m => Text -> m a
throwText err =
  liftIO $ throwIO $ userError (Text.unpack err)

throwTextLeft :: MonadIO m => Either Text a -> m a
throwTextLeft =
  either throwText pure

nonAsync ::
  MonadThrow m =>
  (Text -> m a) ->
  SomeException ->
  m a
nonAsync handler e =
  case fromException @AsyncException e of
    Just _ -> throwM e
    Nothing -> handler (Text.pack (displayException e))
