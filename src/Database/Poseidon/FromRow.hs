{-# LANGUAGE DataKinds #-}
{-# LANGUAGE UndecidableInstances #-}

-- |
-- Module      : Database.Poseidon.FromRow
-- Copyright   : (c) 2019-2026 Florian Grignon
-- License     : BSD-3-Clause
--
-- Mapping of rows to Haskell values.
--
-- A record maps its fields to the columns of the same name, whatever their
-- order. The mapping is strict: a missing column, a column left over, or two
-- columns of the same name are errors, reported before any row is decoded.
--
-- @
-- data User = User {id :: Int64, name :: Text, email :: Maybe Text}
--   deriving stock (Generic, Show)
--   deriving anyclass FromRow
--
-- users <- 'Database.Poseidon.fetchAll' db \"SELECT id, name, email FROM users\" () :: IO [User]
-- @
--
-- Tuples and constructors without field names map columns by position.
-- With prefixed field names, give the column of each field:
--
-- @
-- data User = User {userId :: Int64, userName :: Text}
--   deriving stock Generic
--
-- instance FromRow User where
--   rowDecoder = 'genericRowDecoder' 'defaultRowOptions' {'fieldToColumn' = 'snakeCase' . drop 4}
-- @
--
-- or write the decoder by hand, with 'column' (by name) and 'nextColumn' (by
-- position):
--
-- @
-- instance FromRow User where
--   rowDecoder = User \<$\> 'column' \"id\" \<*\> 'column' \"name\"
-- @
module Database.Poseidon.FromRow
  ( FromRow (..)
  , RowDecoder

    -- * Building decoders
  , column
  , columnWith
  , nextColumn
  , nextColumnWith

    -- * Generic decoders
  , RowOptions (..)
  , ColumnMatching (..)
  , defaultRowOptions
  , genericRowDecoder
  , snakeCase
  , GFromRow (..)

    -- * Running decoders
  , Column (..)
  , RowGetter
  , planRow
  , resultColumns
  , decodeRows
  , decodeRow
  ) where

import Control.Exception (throwIO)
import Control.Monad (forM, when)
import Data.ByteString (ByteString)
import Data.Char (isUpper, toLower)
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Text.Encoding.Error qualified as Text
import Data.Vector (Vector)
import Data.Vector qualified as Vector
import Database.Poseidon.Error (DecodeError (..))
import Database.Poseidon.FromField
import Database.Poseidon.Oid (Oid)
import Database.Poseidon.Types (Only (..))
import Database.PostgreSQL.LibPQ qualified as PQ
import GHC.Generics
import GHC.TypeLits (ErrorMessage (..), TypeError)

-- | A column of a result.
data Column = Column
  { columnIndex :: !Int
  , columnName :: !Text
  , columnType :: !Oid
  }
  deriving stock (Eq, Show)

-- | Reads a value from a row of a result. Throws 'DecodeError'.
type RowGetter a = PQ.Result -> PQ.Row -> IO a

data Layout = Layout
  { layoutColumns :: !(Vector Column)
  , layoutByName :: !(Map.Map Text [Column])
  , layoutStatement :: !Text
  }

-- Columns consumed so far, and the next column for positional fields.
data Use = Use
  { useNext :: !Int
  , useTaken :: !IntSet.IntSet
  }

-- | How to decode a row: checked once against the columns of a result, then
-- run on each row.
newtype RowDecoder a
  = RowDecoder (Layout -> Use -> Either DecodeError (Use, RowGetter a))

instance Functor RowDecoder where
  fmap f (RowDecoder d) = RowDecoder $ \layout use -> do
    (use', get) <- d layout use
    Right (use', \res row -> f <$> get res row)

instance Applicative RowDecoder where
  pure a = RowDecoder $ \_ use -> Right (use, \_ _ -> pure a)
  RowDecoder df <*> RowDecoder dx = RowDecoder $ \layout use -> do
    (use1, getF) <- df layout use
    (use2, getX) <- dx layout use1
    Right (use2, \res row -> getF res row <*> getX res row)

-- | Types a row can be decoded to.
class FromRow a where
  rowDecoder :: RowDecoder a
  default rowDecoder :: (Generic a, GFromRow (Rep a)) => RowDecoder a
  rowDecoder = genericRowDecoder defaultRowOptions

-- | The column of the given name.
column :: FromField a => Text -> RowDecoder a
column = columnWith fieldDecoder

-- | The column of the given name, with this decoder.
columnWith :: FieldDecoder a -> Text -> RowDecoder a
columnWith decoder name = RowDecoder $ \layout use ->
  case Map.lookup name (layoutByName layout) of
    Just [col] -> do
      get <- fieldGetter layout decoder col
      Right (use {useTaken = IntSet.insert (columnIndex col) (useTaken use)}, get)
    Just _ ->
      Left (decodeError layout (Just name) "several columns have this name: alias them with AS")
    Nothing ->
      Left $
        decodeError layout (Just name) $
          "no such column in the result (columns: "
            <> Text.intercalate ", " (map columnName (Vector.toList (layoutColumns layout)))
            <> ")"
            <> if Map.member "?column?" (layoutByName layout)
              then "; name computed columns with AS"
              else ""

-- | The next column, by position.
nextColumn :: FromField a => RowDecoder a
nextColumn = nextColumnWith fieldDecoder

-- | The next column, by position, with this decoder.
nextColumnWith :: FieldDecoder a -> RowDecoder a
nextColumnWith decoder = RowDecoder $ \layout use ->
  case layoutColumns layout Vector.!? useNext use of
    Just col -> do
      get <- fieldGetter layout decoder col
      Right
        ( Use {useNext = useNext use + 1, useTaken = IntSet.insert (columnIndex col) (useTaken use)}
        , get
        )
    Nothing ->
      Left $
        decodeError layout Nothing $
          "the result has "
            <> Text.pack (show (Vector.length (layoutColumns layout)))
            <> " columns, more are expected"

fieldGetter :: Layout -> FieldDecoder a -> Column -> Either DecodeError (RowGetter a)
fieldGetter layout decoder col
  | not (fieldAccepts decoder (columnType col)) =
      Left (decodeError layout (Just (columnName col)) (typeMismatch decoder (columnType col)))
  | otherwise = Right $ \res row -> do
      value <- PQ.getvalue' res row (PQ.toColumn (columnIndex col))
      case fieldDecode decoder (columnType col) value of
        Right a -> pure a
        Left msg -> throwIO (decodeError layout (Just (columnName col)) msg)

decodeError :: Layout -> Maybe Text -> Text -> DecodeError
decodeError layout col msg = DecodeError col msg (layoutStatement layout)

-- | Check a decoder against the columns of a result, statement text
-- included for error messages. Every column must be used.
planRow :: RowDecoder a -> Text -> Vector Column -> Either DecodeError (RowGetter a)
planRow (RowDecoder d) statement columns = do
  (use, get) <- d layout (Use 0 IntSet.empty)
  let unused = [c | c <- Vector.toList columns, not (IntSet.member (columnIndex c) (useTaken use))]
  when (not (null unused)) $
    Left $
      decodeError layout Nothing $
        "unexpected column(s) "
          <> Text.intercalate ", " (map columnName unused)
          <> ": select only the columns the type has"
  Right get
  where
    layout =
      Layout
        { layoutColumns = columns
        , layoutByName = Map.fromListWith (flip (<>)) [(columnName c, [c]) | c <- Vector.toList columns]
        , layoutStatement = statement
        }

-- | The columns of a result.
resultColumns :: PQ.Result -> IO (Vector Column)
resultColumns res = do
  PQ.Col n <- PQ.nfields res
  fmap Vector.fromList . forM [0 .. fromIntegral n - 1] $ \i -> do
    name <- maybe "" decodeName <$> PQ.fname res (PQ.toColumn i)
    oid <- PQ.ftype res (PQ.toColumn i)
    pure (Column i name oid)
  where
    decodeName :: ByteString -> Text
    decodeName = Text.decodeUtf8With Text.lenientDecode

-- | Decode all the rows of a result.
decodeRows :: RowDecoder a -> Text -> PQ.Result -> IO [a]
decodeRows decoder statement res = do
  get <- planResult decoder statement res
  PQ.Row n <- PQ.ntuples res
  let go i acc
        | i < 0 = pure acc
        | otherwise = do
            !x <- get res (PQ.toRow i)
            go (i - 1) (x : acc)
  go (fromIntegral n - 1 :: Int) []

-- | Decode one row of a result.
decodeRow :: RowDecoder a -> Text -> PQ.Result -> Int -> IO a
decodeRow decoder statement res i = do
  get <- planResult decoder statement res
  get res (PQ.toRow i)

planResult :: RowDecoder a -> Text -> PQ.Result -> IO (RowGetter a)
planResult decoder statement res = do
  columns <- resultColumns res
  either throwIO pure (planRow decoder statement columns)

-- | How 'genericRowDecoder' maps record fields to columns.
data ColumnMatching
  = -- | Each field from the column of its name, through 'fieldToColumn'.
    ByName
  | -- | Fields from the columns in order.
    ByPosition
  deriving stock (Eq, Show)

-- | Options of 'genericRowDecoder'.
data RowOptions = RowOptions
  { columnMatching :: ColumnMatching
  , fieldToColumn :: String -> String
  -- ^ The column of a record field, from its name.
  }

-- | Records by name, with columns named as their fields; other types by
-- position.
defaultRowOptions :: RowOptions
defaultRowOptions = RowOptions {columnMatching = ByName, fieldToColumn = id}

-- | @userName@ to @user_name@, @HTTPCode@ to @http_code@.
snakeCase :: String -> String
snakeCase = map toLower . go
  where
    go (a : b : c : rest)
      | isUpper a && isUpper b && not (isUpper c) && c /= '_' = a : '_' : go (b : c : rest)
    go (a : b : rest)
      | not (isUpper a) && a /= '_' && isUpper b = a : '_' : go (b : rest)
    go (a : rest) = a : go rest
    go [] = []

-- | The decoder of a product type with one constructor, from its 'Generic'
-- instance.
genericRowDecoder :: (Generic a, GFromRow (Rep a)) => RowOptions -> RowDecoder a
genericRowDecoder options = to <$> gRowDecoder options

-- | Generic decoding of a row.
class GFromRow f where
  gRowDecoder :: RowOptions -> RowDecoder (f p)

instance GFromRow f => GFromRow (D1 c f) where
  gRowDecoder options = M1 <$> gRowDecoder options

instance GFromRow f => GFromRow (C1 c f) where
  gRowDecoder options = M1 <$> gRowDecoder options

instance GFromRow U1 where
  gRowDecoder _ = pure U1

instance (GFromRow f, GFromRow g) => GFromRow (f :*: g) where
  gRowDecoder options = (:*:) <$> gRowDecoder options <*> gRowDecoder options

instance (Selector s, FromField a) => GFromRow (S1 s (K1 i a)) where
  gRowDecoder options = M1 . K1 <$> decoder
    where
      name = selName (undefined :: S1 s (K1 i a) p)
      decoder
        | null name || columnMatching options == ByPosition = nextColumn
        | otherwise = column (Text.pack (fieldToColumn options name))

instance
  TypeError
    ( 'Text "A row cannot be decoded to a type with several constructors."
        ':$$: 'Text "Write its FromRow instance by hand."
    )
  => GFromRow (f :+: g)
  where
  gRowDecoder = error "unreachable"

instance FromField a => FromRow (Only a) where
  rowDecoder = Only <$> nextColumn

instance (FromField a, FromField b) => FromRow (a, b)

instance (FromField a, FromField b, FromField c) => FromRow (a, b, c)

instance (FromField a, FromField b, FromField c, FromField d) => FromRow (a, b, c, d)

instance (FromField a, FromField b, FromField c, FromField d, FromField e) => FromRow (a, b, c, d, e)

instance
  (FromField a, FromField b, FromField c, FromField d, FromField e, FromField f)
  => FromRow (a, b, c, d, e, f)

instance
  (FromField a, FromField b, FromField c, FromField d, FromField e, FromField f, FromField g)
  => FromRow (a, b, c, d, e, f, g)

instance
  (FromField a, FromField b, FromField c, FromField d, FromField e, FromField f, FromField g, FromField h)
  => FromRow (a, b, c, d, e, f, g, h)

instance
  ( FromField a
  , FromField b
  , FromField c
  , FromField d
  , FromField e
  , FromField f
  , FromField g
  , FromField h
  , FromField i
  )
  => FromRow (a, b, c, d, e, f, g, h, i)

instance
  ( FromField a
  , FromField b
  , FromField c
  , FromField d
  , FromField e
  , FromField f
  , FromField g
  , FromField h
  , FromField i
  , FromField j
  )
  => FromRow (a, b, c, d, e, f, g, h, i, j)
