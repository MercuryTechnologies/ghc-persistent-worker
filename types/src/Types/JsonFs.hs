-- | Names that GHC keeps as 'FastString's, such as module names and unit ids,
-- as JSON strings.
module Types.JsonFs where

import Data.Aeson (
  FromJSON (..),
  FromJSONKey (..),
  FromJSONKeyFunction (..),
  ToJSON (..),
  ToJSONKey (..),
  withArray,
  withText,
  )
import Data.Coerce (Coercible, coerce)
import Data.Foldable (toList)
import Data.Functor.Contravariant (contramap)
import Data.String (IsString (..))
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import GHC.Data.FastString (FastString, bytesFS, mkFastString, mkFastStringByteString)
import GHC.Utils.Outputable (showPprUnsafe)

newtype JsonFs a =
  JsonFs { raw :: a }
  deriving stock (Eq, Ord)

instance Coercible a FastString => Show (JsonFs a) where
  show = showPprUnsafe @FastString . coerce

jsonFsFromText ::
  Coercible a FastString =>
  Text ->
  JsonFs a
jsonFsFromText =
  JsonFs . coerce . mkFastStringByteString . encodeUtf8

jsonFsToText ::
  Coercible a FastString =>
  JsonFs a ->
  Text
jsonFsToText =
  decodeUtf8 . bytesFS . coerce

jsonFsFromString ::
  Coercible a FastString =>
  String ->
  JsonFs a
jsonFsFromString =
  JsonFs . coerce . mkFastString

instance Coercible a FastString => IsString (JsonFs a) where
  fromString = jsonFsFromString

instance Coercible a FastString => FromJSON (JsonFs a) where
  parseJSON = withText "JsonFs" (pure . jsonFsFromText)

instance Coercible a FastString => ToJSON (JsonFs a) where
  toJSON = toJSON . jsonFsToText

instance Coercible a FastString => ToJSONKey (JsonFs a) where
  toJSONKey = contramap jsonFsToText toJSONKey

instance Coercible a FastString => FromJSONKey (JsonFs a) where
  fromJSONKey =
    FromJSONKeyText jsonFsFromText

  fromJSONKeyList =
    FromJSONKeyValue (withArray "JsonFs" (traverse (withText "JsonFs" (pure . jsonFsFromText)) . toList))

