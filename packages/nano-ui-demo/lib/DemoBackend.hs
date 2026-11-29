-- | Backend capabilities that the widget sampler ("Demo") depends on: font
-- listing and switching, bundled data files, file dialogs, and frame
-- diagnostics. Native SDL and browser builds each provide a 'DemoPlatform'
-- value so "Demo" compiles once and is shared by both.
module DemoBackend
  ( DemoPlatform (..)
  ) where

import Data.ByteString qualified as BS
import Data.Text (Text)
import NanoUI (ExplainedNode, NanoUI, Var)

-- | Platform-specific pieces injected into "Demo".
data DemoPlatform = DemoPlatform
  { dpBackendLabel :: !Text
  , dpFontFamilies :: !(NanoUI [Text])
  , dpSetUiFontFamily :: !(Text -> NanoUI ())
  , dpReadDataFile :: !(FilePath -> IO BS.ByteString)
  , dpFileDialogSection :: !(Var Text -> NanoUI ())
  , dpDebugStats :: !(NanoUI ())
  , dpDiagnosticsRows :: !(NanoUI ())
  , dpFormatExplainRows :: !(Maybe ExplainedNode -> [(Text, Text)])
  }
