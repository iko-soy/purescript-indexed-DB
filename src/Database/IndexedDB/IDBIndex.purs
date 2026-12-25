-- | An index allows looking up records in an object store using properties of the values
-- | in the object stores records.
module Database.IndexedDB.IDBIndex
  -- * Types
  ( Callbacks

  -- * Interface
  , count
  , get
  , getAllKeys
  , getKey
  , openCursor
  , openKeyCursor

  -- * Attributes
  , keyPath
  , multiEntry
  , name
  , objectStore
  , unique
  ) where

import Database.IndexedDB.Core (class IDBIndex, CursorDirection, Index, Key, KeyCursor, KeyPath, KeyRange, ObjectStore, ValueCursor)

import Control.Monad.Except (runExcept)
import Data.Either (Either(..), either)
import Data.Maybe (Maybe(..), maybe)
import Data.Nullable (Nullable, toMaybe, toNullable)
import Database.IndexedDB.IDBRequest (Request, await, listen)
import Database.IndexedDB.IDBValue (class IDBValue, decodeValue, readValue)
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Effect.Exception (Error)
import Foreign (Foreign, isUndefined, readString)
import Prelude (Unit, bind, const, identity, map, pure, show, ($), (<$>), (>>>))

--------------------
-- TYPES
--

-- | Callbacks to manipulate a cursor from an Open*Cursor call
type Callbacks cursor =
  { onSuccess :: cursor -> Effect Unit
  , onError :: Error -> Effect Unit
  , onComplete :: Effect Unit
  }

--------------------
-- INTERFACES
--

-- | Retrieves the number of records matching the key range in query.
count
  :: forall index
   . (IDBIndex index)
  => index
  -> Maybe KeyRange
  -> Aff Int
count index range =
  await $ _count index (toNullable range)

-- | Retrieves the value of the first record matching the given key range in query.
-- |
-- | Missing records yield Nothing. A mismatched value fails the Aff.
get
  :: forall a index
   . IDBIndex index
  => IDBValue a
  => index
  -> KeyRange
  -> Aff (Maybe a)
get index range = do
  value <- await (_get index range)
  if isUndefined value then pure Nothing else Just <$> decodeValue value

-- | Retrieves the keys of records matching the given key range in query
-- | (up to the number given if given).
getAllKeys
  :: forall index
   . (IDBIndex index)
  => index
  -> Maybe KeyRange
  -> Maybe Int
  -> Aff (Array Key)
getAllKeys index range n =
  await $ _getAllKeys index (toNullable range) (toNullable n)

-- | Retrieves the key of the first record matching the given key or key range in query.
getKey
  :: forall index
   . (IDBIndex index)
  => index
  -> KeyRange
  -> Aff (Maybe Key)
getKey index range =
  map toMaybe $ await $ _getKey index range

-- | Opens a ValueCursor over the records matching query, ordered by direction.
-- | If query is `Nothing`, all records in index are matched.
openCursor
  :: forall index
   . (IDBIndex index)
  => index
  -> Maybe KeyRange
  -> CursorDirection
  -> Callbacks ValueCursor
  -> Aff Unit
openCursor index range dir cb =
  cursorRequest (_openCursor index (toNullable range) (show dir)) cb

-- | Opens a KeyCursor over the records matching query, ordered by direction.
-- | If query is `Nothing`, all records in index are matched.
openKeyCursor
  :: forall index
   . (IDBIndex index)
  => index
  -> Maybe KeyRange
  -> CursorDirection
  -> Callbacks KeyCursor
  -> Aff Unit
openKeyCursor index range dir cb =
  cursorRequest (_openKeyCursor index (toNullable range) (show dir)) cb

cursorRequest :: forall cursor. Effect (Request (Nullable cursor)) -> Callbacks cursor -> Aff Unit
cursorRequest issue cb = liftEffect do
  req <- issue
  listen req cb.onError (toMaybe >>> maybe cb.onComplete cb.onSuccess)

--------------------
-- ATTRIBUTES
--
-- | Returns the key path of the index.
keyPath
  :: Index
  -> KeyPath
keyPath index =
  let path = _keyPath index
  in case runExcept (readString path) of
    Right "" -> []
    Right field -> [ field ]
    Left _ -> either (const []) identity $ runExcept $ readValue path

-- | Returns true if the index's multiEntry flag is set.
multiEntry
  :: Index
  -> Boolean
multiEntry =
  _multiEntry

-- | Returns the name of the index.
name
  :: Index
  -> String
name =
  _name

-- | Returns the IDBObjectStore the index belongs to.
objectStore
  :: Index
  -> ObjectStore
objectStore =
  _objectStore

-- | Returns true if the index's unique flag is set.
unique
  :: Index
  -> Boolean
unique =
  _unique

--------------------
-- FFI
--
foreign import _keyPath :: Index -> Foreign
foreign import _multiEntry :: Index -> Boolean
foreign import _name :: Index -> String
foreign import _objectStore :: Index -> ObjectStore
foreign import _unique :: Index -> Boolean
foreign import _count :: forall index. index -> Nullable KeyRange -> Effect (Request Int)
foreign import _get :: forall index. index -> KeyRange -> Effect (Request Foreign)
foreign import _getAllKeys :: forall index. index -> Nullable KeyRange -> Nullable Int -> Effect (Request (Array Key))
foreign import _getKey :: forall index. index -> KeyRange -> Effect (Request (Nullable Key))
foreign import _openCursor :: forall index. index -> Nullable KeyRange -> String -> Effect (Request (Nullable ValueCursor))
foreign import _openKeyCursor :: forall index. index -> Nullable KeyRange -> String -> Effect (Request (Nullable KeyCursor))
