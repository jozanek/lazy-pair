-- | Three people with fixed test keys, the events that they sign, and what they ask for.
-- Only the tests can sign. The relay never needs a secret key.
module People
  ( Person
  , alice
  , bob
  , carol
  , someone
  , key
  , keyText
  , idText
  , sign
  , event
  , to
  , deletes
  , wants
  ) where

import Data.Aeson (Result (..), fromJSON, object)
import Data.Aeson.Types (Pair)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Internal (unsafeCreate)
import Data.ByteString.Short (fromShort, toShort)
import Data.ByteString.Unsafe (unsafeUseAsCString)
import Data.Int (Int64)
import Data.Text (Text)
import Data.Word (Word8)
import Foreign.C (CInt (..), CUInt (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Nostr.Event
import Nostr.Filter
import Nostr.Hex (toHex)
import System.IO.Unsafe (unsafePerformIO)

newtype Person = Person ByteString -- the secret key

-- | In the tests, Alice is the owner of the relay.
alice, bob, carol :: Person
alice = Person (B.replicate 31 0 <> B.singleton 1)
bob = Person (B.replicate 31 0 <> B.singleton 2)
carol = Person (B.replicate 31 0 <> B.singleton 3)

-- | For tests that need many people. The number must be more than 3, because the first three have names.
someone :: Word8 -> Person
someone number = Person (B.replicate 31 0 <> B.singleton number)

data Context
data KeyPair
data PublicKey

foreign import ccall unsafe "secp256k1_context_create"
  c_createContext :: CUInt -> IO (Ptr Context)

foreign import ccall unsafe "secp256k1_keypair_create"
  c_createKeyPair :: Ptr Context -> Ptr KeyPair -> Ptr Word8 -> IO CInt

foreign import ccall unsafe "secp256k1_keypair_xonly_pub"
  c_publicKey :: Ptr Context -> Ptr PublicKey -> Ptr CInt -> Ptr KeyPair -> IO CInt

foreign import ccall unsafe "secp256k1_xonly_pubkey_serialize"
  c_writeKey :: Ptr Context -> Ptr Word8 -> Ptr PublicKey -> IO CInt

foreign import ccall unsafe "secp256k1_schnorrsig_sign32"
  c_sign :: Ptr Context -> Ptr Word8 -> Ptr Word8 -> Ptr KeyPair -> Ptr Word8 -> IO CInt

{-# NOINLINE context #-}
context :: Ptr Context
context = unsafePerformIO (c_createContext 1)

withKeyPair :: Person -> (Ptr KeyPair -> IO a) -> IO a
withKeyPair (Person secret) use =
  allocaBytes 96 $ \pair -> unsafeUseAsCString secret $ \secretPtr -> do
    1 <- c_createKeyPair context pair (castPtr secretPtr)
    use pair

key :: Person -> PubKey
key person = PubKey . toShort . unsafeCreate 32 $ \out ->
  withKeyPair person $ \pair -> allocaBytes 64 $ \public -> do
    1 <- c_publicKey context public nullPtr pair
    1 <- c_writeKey context out public
    pure ()

keyText :: Person -> Text
keyText person = let PubKey bytes = key person in toHex bytes

idText :: Event -> Text
idText e = let EventId bytes = e.eventId in toHex bytes

-- | Sets the author, the ID and the signature.
sign :: Person -> Event -> Event
sign person draft = named {signature = Signature (toShort (unsafeCreate 64 writeSignature))}
  where
    owned = draft {author = key person}
    named = owned {eventId = computeId owned}
    EventId message = named.eventId
    writeSignature out =
      withKeyPair person $ \pair -> unsafeUseAsCString (fromShort message) $ \messagePtr -> do
        1 <- c_sign context out (castPtr messagePtr) pair nullPtr
        pure ()

-- | @event person kind time tags content@
event :: Person -> Int -> Int64 -> [[Text]] -> Text -> Event
event person kind time tags content =
  sign person (Event (EventId "") (PubKey "") time kind tags content (Signature ""))

-- | The tag that sends an event to a person.
to :: Person -> [Text]
to person = ["p", keyText person]

-- | The tag that asks for the deletion of an event.
deletes :: Event -> [Text]
deletes target = ["e", idText target]

-- | The filter with these JSON fields.
wants :: [Pair] -> Filter
wants fields = case fromJSON (object fields) of
  Success wanted -> wanted
  Error problem -> error problem
