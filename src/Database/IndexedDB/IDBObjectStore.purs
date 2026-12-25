-- | An object store is the primary storage mechanism for storing data in a database.
module Database.IndexedDB.IDBObjectStore
  -- * Types
  ( IndexName
  , IndexParameters
  , defaultParameters

  -- * Interface
  , add
  , clear
  , createIndex
  , delete
  , deleteIndex
  , index
  , put

  -- * Attributes
  , autoIncrement
  , indexNames
  , keyPath
  , name
  , transaction

  -- * Re-Exports
  , module Database.IndexedDB.IDBIndex
  ) where

import Database.IndexedDB.Core (class IDBKey, class IDBObjectStore, Index, Key, KeyPath, KeyRange, ObjectStore, Transaction, toKey)

import Control.Alt ((<|>))
import Control.Monad.Except (runExcept)
import Data.Either (either)
import Data.Maybe (Maybe)
import Data.Nullable (Nullable, toNullable)
import Database.IndexedDB.IDBIndex (count, get, getAllKeys, getKey, openCursor, openKeyCursor)
import Database.IndexedDB.IDBRequest (Request, await)
import Database.IndexedDB.IDBValue (readValue)
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Foreign (Foreign)
import Prelude (Unit, const, identity, pure, ($), (<$>), (<<<))

--------------------
-- TYPES
--

-- | Type alias for IndexName
type IndexName = String

-- | Flags to set on the index.
-- |
-- | An index has a `unique` flag. When this flag is set, the index enforces that no
-- | two records in the index has the same key. If a record in the index’s referenced
-- | object store is attempted to be inserted or modified such that evaluating the index’s
-- | key path on the records new value yields a result which already exists in the index,
-- | then the attempted modification to the object store fails.
-- |
-- | An index has a `multiEntry` flag. This flag affects how the index behaves when the
-- | result of evaluating the index’s key path yields an array key. If the `multiEntry` flag
-- | is unset, then a single record whose key is an array key is added to the index.
-- | If the `multiEntry` flag is true, then the one record is added to the index for each
-- | of the subkeys.
type IndexParameters =
  { unique :: Boolean
  , multiEntry :: Boolean
  }

defaultParameters :: IndexParameters
defaultParameters =
  { unique: false
  , multiEntry: false
  }

--------------------
-- INTERFACES
--

-- | Adds or updates a record in store with the given value and key.
-- |
-- | If the store uses in-line keys and key is specified a "DataError" DOMException
-- | will be thrown.
-- |
-- | If add() is used, and if a record with the key already exists the request will fail,
-- | with a "ConstraintError" DOMException.
add
  :: forall key val store
   . (IDBKey key)
  => (IDBObjectStore store)
  => store
  -> val
  -> Maybe key
  -> Aff Key
add store value key =
  await $ _add store value (toNullable $ toKey <$> key)

-- | Deletes all records in store.
clear
  :: forall store
   . (IDBObjectStore store)
  => store
  -> Aff Unit
clear =
  await <<< _clear

-- | Creates a new index in store with the given name, keyPath and options and
-- | returns a new IDBIndex. If the keyPath and options define constraints that
-- | cannot be satisfied with the data already in store the upgrade transaction
-- | will abort with a "ConstraintError" DOMException.
-- |
-- | Throws an "InvalidStateError" DOMException if not called within an upgrade transaction.
createIndex
  :: forall store
   . (IDBObjectStore store)
  => store
  -> IndexName
  -> KeyPath
  -> IndexParameters
  -> Aff Index
createIndex store name' path params =
  liftEffect case path of
    [] -> _createIndex store name' "" params
    [ field ] -> _createIndex store name' field params
    fields -> _createIndex store name' fields params

-- | Deletes records in store with the given key or in the given key range in query.
delete
  :: forall store
   . (IDBObjectStore store)
  => store
  -> KeyRange
  -> Aff Unit
delete store range =
  await $ _delete store range

-- | Deletes the index in store with the given name.
-- |
-- | Throws an "InvalidStateError" DOMException if not called within an upgrade transaction.
deleteIndex
  :: forall store
   . (IDBObjectStore store)
  => store
  -> IndexName
  -> Aff Unit
deleteIndex store name' =
  liftEffect $ _deleteIndex store name'

-- | Returns an IDBIndex for the index named name in store.
index
  :: forall store
   . (IDBObjectStore store)
  => store
  -> IndexName
  -> Aff Index
index store name' =
  liftEffect $ _index store name'

-- | Adds or updates a record in store with the given value and key.
-- |
-- | If the store uses in-line keys and key is specified a "DataError" DOMException
-- | will be thrown.
-- |
-- | If put() is used, any existing record with the key will be replaced.
put
  :: forall val key store
   . (IDBKey key)
  => (IDBObjectStore store)
  => store
  -> val
  -> Maybe key
  -> Aff Key
put store value key =
  await $ _put store value (toNullable $ toKey <$> key)

--------------------
-- ATTRIBUTES
--
-- | Returns `true` if the store has a key generator, and `false` otherwise.
autoIncrement
  :: ObjectStore
  -> Boolean
autoIncrement =
  _autoIncrement

--| Returns a list of the names of indexes in the store.
indexNames
  :: ObjectStore
  -> Array String
indexNames =
  _indexNames

-- | Returns the key path of the store, or empty array if none
keyPath
  :: ObjectStore
  -> Array String
keyPath store =
  let path = _keyPath store
  in either (const []) identity $ runExcept $ (pure <$> readValue path) <|> readValue path

-- | Returns the name of the store.
name
  :: ObjectStore
  -> String
name =
  _name

-- | Returns the associated transaction.
transaction
  :: ObjectStore
  -> Transaction
transaction =
  _transaction

--------------------
-- FFI
--
foreign import _add :: forall val store. store -> val -> Nullable Key -> Effect (Request Key)
foreign import _autoIncrement :: ObjectStore -> Boolean
foreign import _clear :: forall store. store -> Effect (Request Unit)
foreign import _createIndex :: forall store path. store -> String -> path -> IndexParameters -> Effect Index
foreign import _delete :: forall store. store -> KeyRange -> Effect (Request Unit)
foreign import _deleteIndex :: forall store. store -> String -> Effect Unit
foreign import _index :: forall store. store -> String -> Effect Index
foreign import _indexNames :: ObjectStore -> Array String
foreign import _keyPath :: ObjectStore -> Foreign
foreign import _name :: ObjectStore -> String
foreign import _put :: forall val store. store -> val -> Nullable Key -> Effect (Request Key)
foreign import _transaction :: ObjectStore -> Transaction
