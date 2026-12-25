-- | A key has an associated type which is one of: number, date, string, or array.
-- |
-- | NOTE: Binary keys aren't supported yet.
module Database.IndexedDB.IDBKey.Internal
  ( Key
  , class IDBKey
  , toKey
  , fromKey
  , unsafeFromKey
  , none
  ) where

import Prelude

import Control.Alt ((<|>))
import Control.Monad.Except (runExcept)
import Data.Date as Date
import Data.DateTime (DateTime(..), Time(..))
import Data.Either (either, hush)
import Data.Enum (fromEnum, toEnum)
import Data.Function.Uncurried as Fn
import Data.Function.Uncurried (Fn7)
import Data.Maybe (Maybe(..))
import Data.Time as Time
import Data.Traversable (traverse)
import Foreign (Foreign, F)
import Foreign as Foreign

newtype Key = Key Foreign

--------------------
-- INTERFACES
--
-- | Use `fromKey` to report a type mismatch. The legacy `unsafeFromKey`
-- | method is retained for compatibility. On a mismatch the built-in
-- | instances return zero, the empty string or array, or the minimum date.
class IDBKey a where
  toKey :: a -> Key
  fromKey :: Key -> F a
  unsafeFromKey :: Key -> a

none :: Maybe Key
none =
  Nothing

decodeOr :: forall a. IDBKey a => a -> Key -> a
decodeOr fallback = fromKey >>> runExcept >>> either (const fallback) identity

--------------------
-- INSTANCES
--
instance eqKey :: Eq Key where
  eq a b = compare a b == EQ

instance ordKey :: Ord Key where
  compare a b = (runExcept >>> either (const LT) identity) $
    compare <$> ((fromKey a) :: F Int) <*> fromKey b
      <|>
        compare <$> ((fromKey a) :: F Number) <*> fromKey b
      <|>
        compare <$> ((fromKey a) :: F String) <*> fromKey b
      <|>
        compare <$> ((fromKey a) :: F DateTime) <*> fromKey b
      <|>
        compare <$> ((fromKey a) :: F (Array Key)) <*> fromKey b

instance showKey :: Show Key where
  show a = (runExcept >>> either (const "(Key)") (\s -> "(Key " <> s <> ")")) $
    (show <$> (fromKey a :: F Int))
      <|>
        (show <$> (fromKey a :: F Number))
      <|>
        (show <$> (fromKey a :: F String))
      <|>
        (show <$> (fromKey a :: F DateTime))
      <|>
        (show <$> (fromKey a :: F (Array Key)))

instance idbKeyKey :: IDBKey Key where
  toKey = identity
  fromKey = pure
  unsafeFromKey = identity

instance idbKeyForeign :: IDBKey Foreign where
  toKey = Key
  fromKey (Key f) = pure f
  unsafeFromKey (Key f) = f

instance idbKeyInt :: IDBKey Int where
  toKey = _int >>> Key
  fromKey (Key f) = Foreign.readInt f
  unsafeFromKey key = decodeOr 0 key

instance idbKeyNumber :: IDBKey Number where
  toKey = _number >>> Key
  fromKey (Key f) = Foreign.readNumber f
  unsafeFromKey key = decodeOr 0.0 key

instance idbKeyString :: IDBKey String where
  toKey = _string >>> Key
  fromKey (Key f) = Foreign.readString f
  unsafeFromKey key = decodeOr "" key

instance idbKeyDate :: IDBKey DateTime where
  -- Keep the original local-time and month convention for stored keys.
  toKey (DateTime d t) = Key $ Fn.runFn7 _dateTimeToForeign
    (fromEnum $ Date.year d)
    (fromEnum $ Date.month d)
    (fromEnum $ Date.day d)
    (fromEnum $ Time.hour t)
    (fromEnum $ Time.minute t)
    (fromEnum $ Time.second t)
    (fromEnum $ Time.millisecond t)
  fromKey (Key f)
    | Foreign.tagOf f == "Date", Just value <- dateTime f = pure value
    | otherwise = Foreign.fail $ Foreign.TypeMismatch "Date" (Foreign.tagOf f)
  unsafeFromKey key = decodeOr bottom key

instance idbKeyArray :: IDBKey a => IDBKey (Array a) where
  toKey = map toKey >>> _array >>> Key
  fromKey (Key f) = Foreign.readArray f >>= traverse (Key >>> fromKey)
  unsafeFromKey key = decodeOr [] key

dateTime :: Foreign -> Maybe DateTime
dateTime f = do
  let parts = _dateParts f
      int = Foreign.readInt >>> runExcept >>> hush
  year <- int parts.year >>= toEnum
  month <- int parts.month >>= (add 1 >>> toEnum)
  day <- int parts.day >>= toEnum
  hour <- int parts.hour >>= toEnum
  minute <- int parts.minute >>= toEnum
  second <- int parts.second >>= toEnum
  millisecond <- int parts.millisecond >>= toEnum
  pure $ DateTime (Date.canonicalDate year month day) (Time hour minute second millisecond)

--------------------
-- FFI
--
foreign import _int :: Int -> Foreign
foreign import _number :: Number -> Foreign
foreign import _string :: String -> Foreign
foreign import _array :: Array Key -> Foreign

foreign import _dateTimeToForeign
  :: Fn7 Int Int Int Int Int Int Int Foreign

-- Date getters return NaN for an invalid date.
foreign import _dateParts
  :: Foreign
  -> { year :: Foreign, month :: Foreign, day :: Foreign
     , hour :: Foreign, minute :: Foreign, second :: Foreign, millisecond :: Foreign
     }
