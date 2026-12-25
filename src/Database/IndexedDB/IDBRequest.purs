-- | One-shot requests and the repeating request used by cursors.
module Database.IndexedDB.IDBRequest (Request, await, listen, onError, onSuccess, result, rememberUpgrade, upgradeTransaction) where

import Prelude

import Data.Either (Either(..))
import Data.Nullable (Nullable)
import Database.IndexedDB.Core (Database, Transaction)
import Effect (Effect)
import Effect.Aff (Aff, makeAff, nonCanceler)
import Effect.Exception (Error)
import Effect.Uncurried (EffectFn1, mkEffectFn1)

foreign import data Request :: Type -> Type
type role Request nominal

foreign import result :: forall a. Request a -> Effect a
foreign import onSuccess :: forall a. Request a -> Effect Unit -> Effect Unit
foreign import _onError :: forall a. Request a -> EffectFn1 Error Unit -> Effect Unit

onError :: forall a. Request a -> (Error -> Effect Unit) -> Effect Unit
onError req = _onError req <<< mkEffectFn1

listen :: forall a. Request a -> (Error -> Effect Unit) -> (a -> Effect Unit) -> Effect Unit
listen req failure success = do
  onError req failure
  onSuccess req (result req >>= success)

await :: forall a. Effect (Request a) -> Aff a
await issue = makeAff \done -> do
  req <- issue
  listen req (done <<< Left) (done <<< Right)
  pure nonCanceler

-- The open request exposes the upgrade transaction only while it is live.
foreign import rememberUpgrade :: Database -> Request Database -> Effect Unit
foreign import upgradeTransaction :: forall db. db -> Effect (Nullable Transaction)
