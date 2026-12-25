-- | Read structured clones without assuming that the stored value has the
-- | caller's type. Use Foreign to inspect a value without converting it.
module Database.IndexedDB.IDBValue
  ( class IDBValue
  , readValue
  , decodeValue
  , class ReadFields
  , readFields
  ) where

import Prelude

import Control.Monad.Except (runExcept, withExcept)
import Data.Either (Either(..))
import Data.Identity (Identity)
import Data.List.NonEmpty as List
import Data.Maybe (Maybe(..))
import Data.Symbol (class IsSymbol, reflectSymbol)
import Data.TraversableWithIndex (traverseWithIndex)
import Database.IndexedDB.IDBKey (Key)
import Database.IndexedDB.IDBKeyRange as Range
import Effect.Aff (Aff, error, throwError)
import Foreign (F, Foreign, ForeignError(..), renderForeignError)
import Foreign as Foreign
import Foreign.Index (class Index, hasOwnProperty, readProp)
import Prim.Row as Row
import Prim.RowList as RL
import Record as Record
import Type.Proxy (Proxy(..))

class IDBValue a where
  readValue :: Foreign -> F a

decodeValue :: forall a. IDBValue a => Foreign -> Aff a
decodeValue value = case runExcept (readValue value) of
  Left errors -> throwError $ error $ renderForeignError $ List.head errors
  Right result -> pure result

instance idbValueForeign :: IDBValue Foreign where
  readValue = pure

-- Structured cloning also preserves boxed primitives, which have the same
-- tag as their primitive counterparts but different equality and truthiness.
primitive :: forall a. String -> (Foreign -> F a) -> Foreign -> F a
primitive expected read value
  | Foreign.typeOf value == expected = read value
  | otherwise = Foreign.fail $ TypeMismatch expected (Foreign.typeOf value)

instance idbValueKey :: IDBValue Key where
  readValue input =
    case Range.bound { lower: input, upper: input, lowerOpen: false, upperOpen: false } >>= Range.lower of
      Just key -> pure key
      Nothing -> Foreign.fail $ TypeMismatch "IndexedDB key" (Foreign.tagOf input)

instance idbValueString :: IDBValue String where
  readValue = primitive "string" Foreign.readString

instance idbValueBoolean :: IDBValue Boolean where
  readValue = primitive "boolean" Foreign.readBoolean

instance idbValueNumber :: IDBValue Number where
  readValue = primitive "number" Foreign.readNumber

instance idbValueInt :: IDBValue Int where
  readValue = primitive "number" Foreign.readInt

instance idbValueArray :: IDBValue a => IDBValue (Array a) where
  readValue value = Foreign.readArray value >>= traverseWithIndex
    (\i -> withExcept (map (ErrorAtIndex i)) <<< readValue)

instance idbValueRecord :: (RL.RowToList row fields, ReadFields fields row) => IDBValue (Record row) where
  readValue value
    | Foreign.tagOf value == "Object" = readFields (Proxy :: Proxy fields) value
    | otherwise = Foreign.fail $ TypeMismatch "Object" (Foreign.tagOf value)

class ReadFields :: RL.RowList Type -> Row Type -> Constraint
class ReadFields fields row | fields -> row where
  readFields :: Proxy fields -> Foreign -> F (Record row)

instance readFieldsNil :: ReadFields RL.Nil () where
  readFields _ _ = pure {}

instance readFieldsCons ::
  ( IsSymbol label
  , IDBValue a
  , ReadFields rest tail
  , Row.Lacks label tail
  , Row.Cons label a tail row
  ) => ReadFields (RL.Cons label a rest) row where
  readFields _ value = do
    let label = Proxy :: Proxy label
        name = reflectSymbol label
    field <- withExcept (map (ErrorAtProperty name)) do
      when (name == "__proto__") $ Foreign.fail $ ForeignError "Unsupported record label"
      unless (owns name value) $ Foreign.fail $ ForeignError "Missing field"
      readProp name value >>= readValue
    Record.insert label field <$> readFields (Proxy :: Proxy rest) value

owns :: forall i. Index i Identity => i -> Foreign -> Boolean
owns = hasOwnProperty
