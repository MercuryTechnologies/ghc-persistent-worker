{-# OPTIONS_GHC -Wno-orphans #-}

module System.OsPath.Extra
  ( OsPathDecodingException (..)
  , OsPathEncodingException (..)
  , fromOsPath
  , pathText
  , toOsPath
  , encodeUtf
  , decodeUtf
  , fromUtf8Bytes
  , module OsPathReexport
  ) where

import Control.Exception (Exception, SomeException, throw)
import Control.Monad.Catch (MonadThrow, throwM)
import Data.Aeson (FromJSON (..), FromJSONKey, ToJSON (..), ToJSONKey, Value (..), withText)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Short as ShortByteString
import System.OsString.Internal.Types (OsString (..), PosixString (..))
import qualified Data.Text as T
import qualified Data.Text as Text
import Data.Text (Text)
import qualified System.OsPath as OsPath (decodeUtf, encodeUtf)
import System.OsPath as OsPathReexport hiding (decodeUtf, encodeUtf)

data OsPathDecodingException = OsPathDecodingException OsPath SomeException
  deriving stock (Show)

instance Exception OsPathDecodingException where

data OsPathEncodingException = OsPathEncodingException String SomeException
  deriving stock (Show)

instance Exception OsPathEncodingException where

-- | Like 'decodeUtf' but throws an exception instead of returning an Either
-- and the exception provides the filepath as context.
fromOsPath :: OsPath -> String
fromOsPath = either throw id . decodeUtf

pathText :: OsPath -> Text
pathText = Text.pack . fromOsPath

-- | Like 'encodeUtf' but throws an exception instead of returning an Either
-- and the exception provides the filepath as context.
toOsPath :: String -> OsPath
toOsPath = either throw id . encodeUtf

-- | An 'OsPath' from a path's UTF-8 bytes, without decoding them.
-- On POSIX an 'OsPath' is its bytes, so this is a copy, and it equals
-- @toOsPath@ of the decoded 'String'.
fromUtf8Bytes :: ByteString -> OsPath
fromUtf8Bytes = OsString . PosixString . ShortByteString.toShort

-- | Like 'encodeUtf' but provides the filepath in exceptions
encodeUtf :: MonadThrow m => String -> m OsPath
encodeUtf p = either (throwM . OsPathEncodingException p) pure (OsPath.encodeUtf p)

-- | Like 'decodeUtf' but provides the filepath in exceptions
decodeUtf :: MonadThrow m => OsPath -> m String
decodeUtf p = either (throwM . OsPathDecodingException p) pure (OsPath.decodeUtf p)

instance ToJSON OsPath where
  toEncoding = toEncoding . fromOsPath
  toJSON = String . T.pack . fromOsPath

instance FromJSON OsPath where
  parseJSON = withText "OsPath" $ \t ->
    either (fail . ("FromJSON OsPath: " ++) . show) pure (OsPath.encodeUtf (T.unpack t))

instance ToJSONKey OsPath

instance FromJSONKey OsPath
