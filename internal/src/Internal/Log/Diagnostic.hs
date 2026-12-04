module Internal.Log.Diagnostic where

import qualified Data.Text as Text
import GHC (Severity (..), SrcSpan)
import GHC.Types.Error (MessageClass (..), getCaretDiagnostic, mkLocMessageWarningGroups)
import GHC.Utils.Logger (LogFlags (..))
import GHC.Utils.Outputable (
  SDoc,
  blankLine,
  empty,
  getPprStyle,
  renderWithContext,
  setStyleColoured,
  withPprStyle,
  ($+$),
  )
import Prelude hiding (log)
import Types.Log (GhcLogMessage (..), LogLevel (..))

decorateDiagnostic ::
  LogFlags ->
  MessageClass ->
  SrcSpan ->
  SDoc ->
  IO SDoc
decorateDiagnostic flags msg_class srcSpan msg = do
  caretDiagnostic <-
    if log_show_caret flags
    then getCaretDiagnostic msg_class srcSpan
    else pure empty
  pure $ getPprStyle \ style ->
    withPprStyle (setStyleColoured True style) (message $+$ caretDiagnostic $+$ blankLine)
  where
    message = mkLocMessageWarningGroups (log_show_warn_groups flags) msg_class srcSpan msg

-- | Render a GHC message, mostly resembling the native GHC action.
renderLogMessage ::
  LogFlags ->
  MessageClass ->
  SrcSpan ->
  SDoc ->
  IO (Maybe GhcLogMessage)
renderLogMessage flags msg_class srcSpan msg =
  case msg_class of
    MCOutput -> info
    MCDump -> info
    MCInteractive -> info
    MCInfo -> info
    MCFatal -> atLevel LogFatal
    MCDiagnostic SevIgnore _ _ -> pure Nothing
    MCDiagnostic severity _ code -> do
      decorated <- decorateDiagnostic flags msg_class srcSpan msg
      pure $ Just GhcLogMessage {
        rendered = render decorated,
        diagnostic = Just (severity, code),
        level = LogInfo
      }
  where
    info = atLevel LogInfo

    atLevel level = pure (Just (GhcLogMessage {rendered, diagnostic = Nothing, level}))

    rendered = render msg

    render = Text.pack . renderWithContext (log_default_user_context flags)
