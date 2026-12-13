{-# LANGUAGE ForeignFunctionInterface, EmptyDataDecls #-}
module Z80.ZX0.Salvador where

import Foreign.Ptr
import Foreign.C.Types
import Foreign.Marshal.Alloc
import qualified Data.ByteString as BS
import Data.Word
import Control.Monad

#include "libsalvador.h"

data SalvadorStats

type CProgress = CLLong -> CLLong -> IO ()

foreign import ccall safe "salvador_compress"
    c_salvador_compress
        :: Ptr CChar          -- Input data
        -> Ptr CChar          -- Output buffer
        -> CSize              -- Input size
        -> CSize              -- Output buffer capacity
        -> CUInt              -- Flags
        -> CSize              -- Maximum offset
        -> CSize              -- Dictionary size
        -> FunPtr CProgress   -- Progress callback
        -> Ptr SalvadorStats  -- Statistics
        -> IO CSize

foreign import ccall unsafe "salvador_get_max_compressed_size"
    c_salvador_get_max_compressed_size
        :: CSize -> IO CSize

salvadorCompress :: Bool -> Bool -> Word64 -> BS.ByteString -> IO BS.ByteString
salvadorCompress backward inverted maxOffset bs =
    BS.useAsCStringLen bs \(ptr, len) -> do
        capacity <- c_salvador_get_max_compressed_size (fromIntegral len)
        allocaBytes (fromIntegral capacity) \buf -> do
            resultLen <- c_salvador_compress
              ptr
              buf
              (fromIntegral len)
              capacity
              flags
              (fromIntegral maxOffset)
              0
              nullFunPtr
              nullPtr

            when (resultLen == maxBound || resultLen > capacity) do
                ioError $ userError "salvador_compress failed"
            BS.packCStringLen (buf, fromIntegral resultLen)
  where
    flags = sum
        [ if backward then (#const FLG_IS_BACKWARD) else 0
        , if inverted then (#const FLG_IS_INVERTED) else 0
        ]

compressForward :: BS.ByteString -> IO BS.ByteString
compressForward = salvadorCompress False True 0
