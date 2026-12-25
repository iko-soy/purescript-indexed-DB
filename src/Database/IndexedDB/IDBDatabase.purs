-- | Each origin has an associated set of databases. A database has zero or more object
-- | stores which hold the data stored in the database.
module Database.IndexedDB.IDBDatabase
  -- * Types
  ( StoreName
  , ObjectStoreParameters
  , defaultParameters

  -- * Interface
  , close
  , createObjectStore
  , deleteObjectStore
  , transaction
  , withStore

  -- * Attributes
  , name
  , objectStoreNames
  , version

  -- * Event handlers
  , onAbort
  , onClose
  , onError
  , onVersionChange
  ) where

import Database.IndexedDB.Core (class IDBDatabase, Database, KeyPath, ObjectStore, Transaction, TransactionMode)

import Data.Maybe (Maybe(..), fromMaybe)
import Data.Nullable (Nullable, null, toMaybe)
import Database.IndexedDB.IDBFactory as Factory
import Database.IndexedDB.IDBRequest (upgradeTransaction)
import Database.IndexedDB.IDBTransaction as Transaction
import Effect (Effect)
import Effect.Aff (Aff, apathize, finally, generalBracket, throwError)
import Effect.Aff.AVar as AVar
import Effect.AVar as Sync
import Effect.Class (liftEffect)
import Effect.Exception (Error, error)
import Effect.Uncurried (EffectFn1, mkEffectFn1)
import Prelude (Unit, bind, discard, pure, show, unit, void, ($), ($>), (<<<), (>>=))

--------------------
-- TYPES
--

-- | Type alias for StoreName
type StoreName = String

-- | Options provided when creating an object store.
type ObjectStoreParameters =
  { keyPath :: KeyPath
  , autoIncrement :: Boolean
  }

defaultParameters :: ObjectStoreParameters
defaultParameters =
  { keyPath: []
  , autoIncrement: false
  }

--------------------
-- INTERFACE
--

-- | Closes the connection once all running transactions have finished.
close
  :: forall db
   . (IDBDatabase db)
  => db
  -> Aff Unit
close =
  liftEffect <<< _close

-- | Creates a new object store with the given name and options and returns a new IDBObjectStore.
-- |
-- | Throws a "InvalidStateError" DOMException if not called within an upgrade transaction
createObjectStore
  :: forall db
   . (IDBDatabase db)
  => db
  -> StoreName
  -> ObjectStoreParameters
  -> Aff ObjectStore
createObjectStore db name' opts =
  liftEffect $ createStore db name' opts

createStore :: forall db. db -> StoreName -> ObjectStoreParameters -> Effect ObjectStore
createStore db store { autoIncrement, keyPath } = case keyPath of
  [] -> _createObjectStore db store { keyPath: null, autoIncrement }
  [ field ] -> _createObjectStore db store { keyPath: field, autoIncrement }
  fields -> _createObjectStore db store { keyPath: fields, autoIncrement }

-- | Deletes the object store with the given name.
-- |
-- | Throws a "InvalidStateError" DOMException if not called within an upgrade transaction.
deleteObjectStore
  :: forall db
   . (IDBDatabase db)
  => db
  -> StoreName
  -> Aff ObjectStore
deleteObjectStore db name' = do
  -- The native delete returns undefined. Capture the handle before deletion
  -- to honour the existing return type.
  upgrade <- liftEffect $ upgradeTransaction db
  case toMaybe upgrade of
    Just tx -> do
      store <- Transaction.objectStore tx name'
      liftEffect $ _deleteObjectStore db name'
      pure store
    Nothing -> do
      -- Let the browser report InvalidStateError outside an upgrade.
      liftEffect $ _deleteObjectStore db name'
      throwError $ error "Missing upgrade transaction"

-- | Returns a new transaction with the given mode (ReadOnly|ReadWrite)
-- | and scope which in the form of an array of object store names.
transaction
  :: forall db
   . (IDBDatabase db)
  => db
  -> Array StoreName
  -> TransactionMode
  -> Aff Transaction
transaction db stores mode' =
  liftEffect $ _transaction db stores (show mode')

-- | Open a database with a single out-of-line key store, creating it on
-- | first use. Chain only IndexedDB requests inside the action. Waiting for
-- | another task (e.g. a timer or network response) lets the browser commit.
-- | Resolve after commit, reject on abort and close the connection on exit.
withStore
  :: forall a
   . Factory.DatabaseName
  -> StoreName
  -> TransactionMode
  -> (ObjectStore -> Aff a)
  -> Aff a
withStore database store mode action = do
  -- Keep open cancellable even when a version change blocks it.
  db <- Factory.open database Nothing
    { onBlocked: Nothing
    , onUpgradeNeeded: Just \conn _ _ -> void $ createStore conn store defaultParameters
    }
  finally (close db) do
    let rollback _ tx = apathize (Transaction.abort tx)
    generalBracket (transaction db [ store ] mode)
      { failed: rollback, killed: rollback, completed: \_ _ -> pure unit }
      \tx -> do
        -- Request success can still be followed by a transaction abort.
        -- Listen before running the action, without replacing user handlers.
        done <- AVar.empty
        liftEffect do
          _completed tx (void $ Sync.tryPut unit done)
          _aborted tx $ mkEffectFn1 \event ->
            Sync.kill (fromMaybe (error "IndexedDB transaction aborted") (toMaybe event.target.error)) done
        result <- Transaction.objectStore tx store >>= action
        AVar.take done $> result

--------------------
-- ATTRIBUTES
--

-- | Returns the name of the database.
name
  :: Database
  -> String
name =
  _name

-- | Returns a list of the names of object stores in the database.
objectStoreNames
  :: Database
  -> Array String
objectStoreNames =
  _objectStoreNames

-- | Returns the version of the database.
version
  :: Database
  -> Int
version =
  _version

--------------------
-- EVENT HANDLERS
--
-- | Event handler for the `abort` event.
onAbort
  :: Database
  -> Effect Unit
  -> Aff Unit
onAbort db f =
  liftEffect $ _onAbort db f

-- | Event handler for the `close` event.
onClose
  :: Database
  -> Effect Unit
  -> Aff Unit
onClose db f =
  liftEffect $ _onClose db f

-- | Event handler for the `error` event.
onError
  :: Database
  -> (Error -> Effect Unit)
  -> Aff Unit
onError db f =
  liftEffect $ _onError db (mkEffectFn1 f)

-- | Event handler for the `versionchange` event. Deletion has newVersion 0.
onVersionChange
  :: Database
  -> ( { oldVersion :: Int, newVersion :: Int }
       -> Effect Unit
     )
  -> Aff Unit
onVersionChange db f =
  liftEffect $ _onVersionChange db $ mkEffectFn1 \event ->
    f { oldVersion: event.oldVersion, newVersion: fromMaybe 0 (toMaybe event.newVersion) }

--------------------
-- FFI
--

foreign import _close :: forall db. db -> Effect Unit
foreign import _createObjectStore
  :: forall db path. db -> String -> { keyPath :: path, autoIncrement :: Boolean } -> Effect ObjectStore
foreign import _deleteObjectStore :: forall db. db -> String -> Effect Unit
foreign import _name :: Database -> String
foreign import _objectStoreNames :: Database -> Array String
foreign import _onAbort :: Database -> Effect Unit -> Effect Unit
foreign import _onClose :: Database -> Effect Unit -> Effect Unit
foreign import _onError :: Database -> EffectFn1 Error Unit -> Effect Unit
foreign import _onVersionChange
  :: Database -> EffectFn1 { oldVersion :: Int, newVersion :: Nullable Int } Unit -> Effect Unit
foreign import _transaction :: forall db. db -> Array String -> String -> Effect Transaction
foreign import _version :: Database -> Int
foreign import _completed :: Transaction -> Effect Unit -> Effect Unit
foreign import _aborted :: Transaction -> EffectFn1 { target :: { error :: Nullable Error } } Unit -> Effect Unit
