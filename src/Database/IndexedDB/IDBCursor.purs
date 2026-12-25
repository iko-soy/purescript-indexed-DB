-- | A cursor is used to iterate over a range of records in an index or
-- | an object store in a specific direction.
module Database.IndexedDB.IDBCursor
  -- * Interface
  ( advance
  , continue
  , continuePrimaryKey
  , delete
  , update

  -- * Attributes
  , direction
  , key
  , primaryKey
  , source
  , value
  ) where

import Database.IndexedDB.Core (class IDBConcreteCursor, class IDBCursor, class IDBKey, CursorDirection(..), CursorSource(..), Index, Key, ObjectStore, ValueCursor, toKey)

import Data.Maybe (Maybe, fromMaybe)
import Data.Nullable (Nullable, toNullable)
import Data.String.Read (read)
import Database.IndexedDB.IDBRequest (Request, await)
import Database.IndexedDB.IDBValue (class IDBValue, decodeValue)
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Foreign (Foreign)
import Prelude (Unit, map, ($), (<<<), (>>=), (>>>))

--------------------
-- INTERFACES
--

-- | Advances the cursor through the next count records in range.
advance
  :: forall cursor
   . (IDBCursor cursor)
  => cursor
  -> Int
  -> Aff Unit
advance c =
  liftEffect <<< _advance c

-- | Advances the cursor to the next record in range matching or after key.
continue
  :: forall k cursor
   . (IDBKey k)
  => (IDBCursor cursor)
  => cursor
  -> Maybe k
  -> Aff Unit
continue c mk =
  liftEffect $ _continue c (toNullable $ map toKey mk)

-- | Advances the cursor to the next record in range matching or after key and primaryKey. Throws an "InvalidAccessError" DOMException if the source is not an index.
continuePrimaryKey
  :: forall k cursor
   . (IDBKey k)
  => (IDBCursor cursor)
  => cursor
  -> k
  -> k
  -> Aff Unit
continuePrimaryKey c k1 k2 =
  liftEffect $ _continuePrimaryKey c (toKey k1) (toKey k2)

-- | Delete the record pointed at by the cursor with a new value.
delete
  :: forall cursor
   . (IDBCursor cursor)
  => cursor
  -> Aff Unit
delete =
  await <<< _delete

-- | Update the record pointed at by the cursor with a new value.
-- |
-- | Throws a "DataError" DOMException if the effective object store uses
-- | in-line keys and the key would have changed.
update
  :: forall val cursor
   . (IDBCursor cursor)
  => cursor
  -> val
  -> Aff Key
update c =
  await <<< _update c

--------------------
-- ATTRIBUTES
--

-- | Returns the direction (Next|NextUnique|Prev|PrevUnique) of the cursor.
direction
  :: forall cursor
   . (IDBConcreteCursor cursor)
  => cursor
  -> CursorDirection
direction =
  _direction >>> read >>> fromMaybe Next

-- | Returns the key of the cursor. Throws a "InvalidStateError" DOMException
-- | if the cursor is advancing or is finished.
key
  :: forall cursor
   . (IDBConcreteCursor cursor)
  => cursor
  -> Aff Key
key =
  liftEffect <<< _key

-- | Returns the effective key of the cursor. Throws a "InvalidStateError" DOMException
-- | if the cursor is advancing or is finished.
primaryKey
  :: forall cursor
   . (IDBConcreteCursor cursor)
  => cursor
  -> Aff Key
primaryKey =
  liftEffect <<< _primaryKey

-- | Returns the IDBObjectStore or IDBIndex the cursor was opened from.
source
  :: forall cursor
   . (IDBConcreteCursor cursor)
  => cursor
  -> CursorSource
source =
  _source ObjectStore Index

-- | Read and decode the value at the current cursor position.
value
  :: forall val
   . IDBValue val
  => ValueCursor
  -> Aff val
value cursor =
  liftEffect (_value cursor) >>= decodeValue

--------------------
-- FFI
--

foreign import _advance :: forall cursor. cursor -> Int -> Effect Unit
foreign import _continue :: forall cursor. cursor -> Nullable Key -> Effect Unit
foreign import _continuePrimaryKey :: forall cursor. cursor -> Key -> Key -> Effect Unit
foreign import _delete :: forall cursor. cursor -> Effect (Request Unit)
foreign import _direction :: forall cursor. cursor -> String
foreign import _key :: forall cursor. cursor -> Effect Key
foreign import _primaryKey :: forall cursor. cursor -> Effect Key
foreign import _source :: forall cursor. (ObjectStore -> CursorSource) -> (Index -> CursorSource) -> cursor -> CursorSource
foreign import _update :: forall cursor val. cursor -> val -> Effect (Request Key)
foreign import _value :: ValueCursor -> Effect Foreign
