module Internal.Log.Diagnostic where

import qualified Data.Text as Text
import Data.Text (Text)
import GHC (SrcSpan)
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

renderLogMessage :: LogFlags -> SDoc -> Text
renderLogMessage flags =
  Text.pack . renderWithContext (log_default_user_context flags)
