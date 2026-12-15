module TestUtil
  ( encodeWith
  , decodeAs
  , columns
  , throwsWith
  , isLeftWith
  ) where

import Control.Exception (Exception, try)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Vector (Vector)
import Data.Vector qualified as Vector
import Database.Poseidon.FromField
import Database.Poseidon.FromRow (Column (..))
import Database.Poseidon.Oid (Oid)
import PostgreSQL.Binary.Encoding qualified as E
import Test.Hspec

-- | The binary format of a value, from a postgresql-binary encoder.
encodeWith :: (a -> E.Encoding) -> a -> Maybe ByteString
encodeWith encode = Just . E.encodingBytes . encode

-- | Decode a value of the given type with the 'FromField' instance.
decodeAs :: FromField a => Oid -> Maybe ByteString -> Either Text a
decodeAs = decodeField fieldDecoder

-- | Columns named and typed as given.
columns :: [(Text, Oid)] -> Vector Column
columns cs = Vector.fromList [Column i name oid | (i, (name, oid)) <- zip [0 ..] cs]

-- | The action throws an exception of this type, satisfying the predicate.
throwsWith :: Exception e => IO a -> (e -> Bool) -> Expectation
throwsWith action predicate =
  try action >>= \case
    Left e
      | predicate e -> pure ()
      | otherwise -> expectationFailure ("unexpected exception: " <> show e)
    Right _ -> expectationFailure "no exception was thrown"

-- | A 'Left' whose message contains the text.
isLeftWith :: Show a => Text -> Either Text a -> Expectation
isLeftWith fragment = \case
  Left msg
    | fragment `Text.isInfixOf` msg -> pure ()
    | otherwise -> expectationFailure ("unexpected error: " <> Text.unpack msg)
  Right a -> expectationFailure ("expected an error, got " <> show a)
