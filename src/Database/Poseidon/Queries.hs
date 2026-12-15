-- |
-- Module      : Database.Poseidon.Queries
-- Copyright   : (c) 2019-2026 Florian Grignon
-- License     : BSD-3-Clause
--
-- Statements kept in @.sql@ files, each under a name:
--
-- @
-- -- name: active_users
-- -- Users seen since the given date.
-- SELECT id, name FROM users WHERE last_seen >= $1;
--
-- -- name: deactivate_user
-- UPDATE users SET active = false WHERE id = $1;
-- @
--
-- A statement runs from its @-- name:@ line to the next one. The comment
-- lines right after the name are its documentation. A trailing semicolon is
-- dropped.
--
-- @
-- queries <- 'loadQueries' \"sql\"
-- users <- 'Database.Poseidon.fetchAll' db (queries '!' \"active_users\") ('Database.Poseidon.Only' since)
-- @
module Database.Poseidon.Queries
  ( Queries
  , NamedQuery (..)
  , QueryFileError (..)
  , parseQueries
  , loadQueries
  , lookupQuery
  , (!)
  , queryNames
  , namedQueries
  ) where

import Control.Exception (Exception (..), throw, throwIO)
import Control.Monad (foldM, forM)
import Data.ByteString qualified as BS
import Data.Char (isAlphaNum, isAsciiLower, isAsciiUpper, isSpace)
import Data.List (sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Database.Poseidon.Error (fromPoseidonException, toPoseidonException)
import Database.Poseidon.Types (Query, fromText, queryText)
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath (takeExtension, (</>))

-- | A statement of a file, with its name.
data NamedQuery = NamedQuery
  { namedQueryName :: !Text
  , namedQueryDoc :: !Text
  , namedQuery :: !Query
  , namedQuerySource :: !FilePath
  , namedQueryLine :: !Int
  -- ^ The line of its @-- name:@ comment.
  }
  deriving stock (Eq, Show)

-- | Statements by name.
newtype Queries = Queries (Map Text NamedQuery)
  deriving stock (Eq, Show)

instance Semigroup Queries where
  Queries a <> Queries b = Queries (Map.union a b)

instance Monoid Queries where
  mempty = Queries Map.empty

-- | A file of statements could not be read.
data QueryFileError
  = -- | A syntax error, at this file and line.
    QueryFileSyntaxError !FilePath !Int !Text
  | -- | The name is defined twice, at these places.
    DuplicateQueryName !Text !(FilePath, Int) !(FilePath, Int)
  | -- | No statement has this name.
    UnknownQueryName !Text
  deriving stock (Eq, Show)

instance Exception QueryFileError where
  toException = toPoseidonException
  fromException = fromPoseidonException
  displayException = \case
    QueryFileSyntaxError file line msg -> file <> ":" <> show line <> ": " <> Text.unpack msg
    DuplicateQueryName name (f1, l1) (f2, l2) ->
      "the statement " <> show name <> " is defined twice: " <> f1 <> ":" <> show l1 <> " and " <> f2 <> ":" <> show l2
    UnknownQueryName name -> "no statement is named " <> show name

-- | Read the statements of a file's content; the path is for error messages.
parseQueries :: FilePath -> Text -> Either QueryFileError Queries
parseQueries source content = do
  blocks <- split (zip [1 ..] (Text.lines content)) Nothing []
  foldM add mempty (reverse blocks)
  where
    split :: [(Int, Text)] -> Maybe (Int, Text, [Text]) -> [NamedQuery] -> Either QueryFileError [NamedQuery]
    split [] current acc = Right (finish current acc)
    split ((n, line) : rest) current acc = case nameOf line of
      Just name
        | not (validName name) ->
            Left (QueryFileSyntaxError source n ("invalid statement name " <> Text.pack (show name)))
        | otherwise -> split rest (Just (n, name, [])) (finish current acc)
      Nothing -> case current of
        Nothing
          | isBlankOrComment line -> split rest Nothing acc
          | otherwise -> Left (QueryFileSyntaxError source n "SQL before the first \"-- name:\" line")
        Just (start, name, body) -> split rest (Just (start, name, line : body)) acc

    finish Nothing acc = acc
    finish (Just (start, name, body)) acc =
      let lines' = reverse body
          (docLines, sqlLines) = span isComment (dropWhile Text.null (map Text.stripEnd lines'))
          doc = Text.strip (Text.unlines (map (Text.strip . Text.drop 2 . Text.stripStart) docLines))
          sql = Text.dropWhileEnd (\c -> c == ';' || isSpace c) (Text.strip (Text.unlines sqlLines))
       in NamedQuery name doc (fromText sql) source start : acc

    add (Queries m) q
      | Text.null (queryText (namedQuery q)) =
          Left (QueryFileSyntaxError source (namedQueryLine q) ("the statement " <> namedQueryName q <> " is empty"))
      | Just previous <- Map.lookup (namedQueryName q) m =
          Left (duplicate previous q)
      | otherwise = Right (Queries (Map.insert (namedQueryName q) q m))

    nameOf line = do
      rest <- Text.stripPrefix "--" (Text.stripStart line)
      name <- Text.stripPrefix "name:" (Text.stripStart rest)
      pure (Text.strip name)

    isComment = Text.isPrefixOf "--" . Text.stripStart
    isBlankOrComment line = Text.null (Text.strip line) || isComment line

duplicate :: NamedQuery -> NamedQuery -> QueryFileError
duplicate a b =
  DuplicateQueryName
    (namedQueryName a)
    (namedQuerySource a, namedQueryLine a)
    (namedQuerySource b, namedQueryLine b)

validName :: Text -> Bool
validName name = case Text.uncons name of
  Just (c, rest) -> (isAsciiLower c || isAsciiUpper c || c == '_') && Text.all (\x -> isAlphaNum x || x == '_' || x == '.') rest
  Nothing -> False

-- | Read the statements of a file, or of the @.sql@ files of a directory.
-- Throws 'QueryFileError'.
loadQueries :: FilePath -> IO Queries
loadQueries path = do
  isDirectory <- doesDirectoryExist path
  files <-
    if isDirectory
      then map (path </>) . sort . filter ((== ".sql") . takeExtension) <$> listDirectory path
      else pure [path]
  parsed <- forM files $ \file -> do
    bytes <- BS.readFile file
    either throwIO pure (parseQueries file (Text.decodeUtf8Lenient bytes))
  either throwIO pure (foldM merge mempty parsed)
  where
    merge (Queries a) (Queries b) =
      case Map.elems (Map.intersectionWith (,) a b) of
        (x, y) : _ -> Left (duplicate x y)
        [] -> Right (Queries (Map.union a b))

-- | The statement of this name.
lookupQuery :: Text -> Queries -> Maybe Query
lookupQuery name (Queries m) = namedQuery <$> Map.lookup name m

-- | The statement of this name. Throws 'UnknownQueryName' (when evaluated)
-- if there is none.
(!) :: Queries -> Text -> Query
queries ! name = maybe (throw (UnknownQueryName name)) id (lookupQuery name queries)

infixl 9 !

-- | The names of the statements.
queryNames :: Queries -> [Text]
queryNames (Queries m) = Map.keys m

-- | The statements, with their names and documentation.
namedQueries :: Queries -> [NamedQuery]
namedQueries (Queries m) = Map.elems m
