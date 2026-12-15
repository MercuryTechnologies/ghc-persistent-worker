-- | Shared option readers.
module GhcServer.Optparse where

import Options.Applicative (ReadM, str)
import System.OsPath (OsPath)
import System.OsPath.Extra (toOsPath)

-- | Read a file system path.
readPath :: ReadM OsPath
readPath = toOsPath <$> str
