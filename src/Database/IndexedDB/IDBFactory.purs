-- | Database objects are accessed through methods on the IDBFactory interface.
-- | A single object implementing this interface is present in the global scope
-- | of environments that support Indexed DB operations.
module Database.IndexedDB.IDBFactory
  -- * Types
  ( Callbacks
  , DatabaseName
  , Version

  -- * Interface
  , deleteDatabase
  , open
  ) where

import Database.IndexedDB.Core (Database, Transaction)

import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Maybe (Maybe, maybe)
import Database.IndexedDB.IDBRequest (Request)
import Database.IndexedDB.IDBRequest as Request
import Effect (Effect)
import Effect.Aff (Aff, effectCanceler, makeAff, nonCanceler)
import Effect.Uncurried (EffectFn1, mkEffectFn1)
import Prelude (Unit, bind, discard, pure, ($), (<<<), (>>=))

--------------------
-- TYPES
--

-- Type alias for binding listeners to an initial open action.
type Callbacks =
  { onBlocked :: Maybe (Effect Unit)
  , onUpgradeNeeded :: Maybe (Database -> Transaction -> { oldVersion :: Int } -> Effect Unit)
  }

-- | Type alias for DatabaseName.
type DatabaseName = String

-- | Type alias for Version.
type Version = Int

--------------------
-- INTERFACE
--

-- | Attempts to delete the named database. If the database already exists
-- | and there are open connections that don’t close in response to a
-- | `versionchange` event, the request will be blocked until all they close.
deleteDatabase
  :: DatabaseName
  -> Aff Int
deleteDatabase name = makeAff \done -> do
  req <- _deleteDatabase name
  Request.onError req (done <<< Left)
  _deleted req (mkEffectFn1 (done <<< Right <<< _.oldVersion))
  pure nonCanceler

-- | Attempts to open a connection to the named database with the specified version.
-- | If the database already exists with a lower version and there are open connections
-- | that don’t close in response to a versionchange event, the request will be blocked
-- | until all they close, then an upgrade will occur. If the database already exists with
-- | a higher version the request will fail.
-- |
-- | When the version isn't provided (`Nothing`), attempts to open a connection to the
-- | named database with the current version, or 1 if it does not already exist.
open
  :: DatabaseName
  -> Maybe Version
  -> Callbacks
  -> Aff Database
open name version callbacks = makeAff \done -> do
  req <- maybe (_open name) (_openVersion name) version
  for_ callbacks.onBlocked (_blocked req)
  for_ callbacks.onUpgradeNeeded \upgrade ->
    _upgrade req $ mkEffectFn1 \event -> do
      Request.rememberUpgrade event.target.result req
      upgrade event.target.result event.target.transaction { oldVersion: event.oldVersion }
  Request.listen req (done <<< Left) (done <<< Right)
  -- An outstanding open cannot be cancelled. Close any late connection.
  pure $ effectCanceler $ Request.onSuccess req (Request.result req >>= _close)

--------------------
-- FFI
--

type UpgradeEvent =
  { oldVersion :: Int, target :: { result :: Database, transaction :: Transaction } }

foreign import _deleteDatabase :: String -> Effect (Request Unit)
foreign import _deleted :: Request Unit -> EffectFn1 { oldVersion :: Int } Unit -> Effect Unit
foreign import _open :: String -> Effect (Request Database)
foreign import _openVersion :: String -> Int -> Effect (Request Database)
foreign import _blocked :: Request Database -> Effect Unit -> Effect Unit
foreign import _upgrade :: Request Database -> EffectFn1 UpgradeEvent Unit -> Effect Unit
foreign import _close :: Database -> Effect Unit
