-- | An object store is the primary storage mechanism for storing data in a database.
module Database.IndexedDB.IDBTransaction
  -- * Interface
  ( abort
  , objectStore

  -- * Attributes
  , error
  , mode

  -- * Event Handlers
  , onAbort
  , onComplete
  , onError
  ) where

import Database.IndexedDB.Core (class IDBTransaction, ObjectStore, Transaction, TransactionMode(..))

import Data.Maybe (Maybe, fromMaybe)
import Data.Nullable (Nullable, toMaybe)
import Data.String.Read (read)
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Effect.Exception (Error)
import Effect.Uncurried (EffectFn1, mkEffectFn1)
import Prelude (Unit, ($), (<<<), (>>>))

--------------------
-- INTERFACES
--

-- | Aborts the transaction. All pending requests will fail with a "AbortError"
-- | DOMException and all changes made to the database will be reverted.
abort
  :: forall tx
   . (IDBTransaction tx)
  => tx
  -> Aff Unit
abort =
  liftEffect <<< _abort

-- | Returns an IDBObjectStore in the transaction's scope.
objectStore
  :: forall tx
   . (IDBTransaction tx)
  => tx
  -> String
  -> Aff ObjectStore
objectStore tx name =
  liftEffect $ _objectStore tx name

--------------------
-- ATTRIBUTES
--

-- | If the transaction was aborted, returns the error (a DOMException) providing the reason.
error
  :: Transaction
  -> Maybe Error
error =
  _error >>> toMaybe

-- | Returns the mode the transaction was created with (`ReadOnly|ReadWrite`)
-- | , or `VersionChange` for an upgrade transaction.
mode
  :: Transaction
  -> TransactionMode
mode =
  _mode >>> read >>> fromMaybe ReadOnly

--------------------
-- EVENT HANDLERS
--

-- | Event handler for the `abort` event.
onAbort
  :: Transaction
  -> Effect Unit
  -> Aff Unit
onAbort db' f =
  liftEffect $ _onAbort db' f

-- | Event handler for the `complete` event.
onComplete
  :: Transaction
  -> Effect Unit
  -> Aff Unit
onComplete db' f =
  liftEffect $ _onComplete db' f

-- | Event handler for the `error` event.
onError
  :: Transaction
  -> (Error -> Effect Unit)
  -> Aff Unit
onError db' f =
  liftEffect $ _onError db' (mkEffectFn1 f)

--------------------
-- FFI
--

foreign import _abort :: forall tx. tx -> Effect Unit
foreign import _error :: Transaction -> Nullable Error
foreign import _mode :: Transaction -> String
foreign import _objectStore :: forall tx. tx -> String -> Effect ObjectStore
foreign import _onAbort :: Transaction -> Effect Unit -> Effect Unit
foreign import _onComplete :: Transaction -> Effect Unit -> Effect Unit
foreign import _onError :: Transaction -> EffectFn1 Error Unit -> Effect Unit
