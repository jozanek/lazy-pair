-- | Checks Schnorr signatures (BIP-340) with the C library libsecp256k1.
-- The relay never signs, so it never needs a secret key.
module Nostr.Signature (selfTest, verify) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Unsafe (unsafeUseAsCString)
import Data.Word (Word8)
import Foreign.C (CInt (..), CSize (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (peek)
import System.IO.Unsafe (unsafePerformIO)

data Context

data ParsedKey

-- The library has a constant context that can check signatures but cannot sign.
foreign import ccall "&secp256k1_context_static"
  c_context :: Ptr (Ptr Context)

foreign import ccall unsafe "secp256k1_selftest"
  c_selfTest :: IO ()

foreign import ccall unsafe "secp256k1_xonly_pubkey_parse"
  c_parseKey :: Ptr Context -> Ptr ParsedKey -> Ptr Word8 -> IO CInt

foreign import ccall unsafe "secp256k1_schnorrsig_verify"
  c_verify :: Ptr Context -> Ptr Word8 -> Ptr Word8 -> CSize -> Ptr ParsedKey -> IO CInt

-- | Call this once when the program starts. It stops the program if the library was built wrong.
selfTest :: IO ()
selfTest = c_selfTest

-- | @verify key message signature@: the sizes must be 32, 32 and 64 bytes.
verify :: ByteString -> ByteString -> ByteString -> Bool
verify key message signature
  | B.length key /= 32 || B.length message /= 32 || B.length signature /= 64 = False
  | otherwise = unsafePerformIO $ do
      -- Safe as a pure function: the C code only reads its input, and the answer is always the same.
      context <- peek c_context
      allocaBytes 64 $ \parsedKey ->
        unsafeUseAsCString key $ \keyPtr ->
          unsafeUseAsCString message $ \messagePtr ->
            unsafeUseAsCString signature $ \signaturePtr -> do
              keyIsValid <- c_parseKey context parsedKey (castPtr keyPtr)
              if keyIsValid /= 1
                then pure False
                else (== 1) <$> c_verify context (castPtr signaturePtr) (castPtr messagePtr) 32 parsedKey
