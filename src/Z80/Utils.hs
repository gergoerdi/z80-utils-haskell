{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeFamilies, UndecidableSuperClasses, TypeOperators #-}
module Z80.Utils where

import Z80
import Data.Word
import Data.Bits
import Data.Char
import Text.Printf
import Control.Monad

skippable :: (Location -> Z80 a) -> Z80 a
skippable body = do
    rec
        r <- body end
        end <- label
    pure r

skipped :: Z80 a -> Z80 a
skipped body = skippable \end -> do
    jp end
    body

outVia :: (Load a b, InOut a port) => a -> port -> b -> Z80ASM
outVia reg port val = do
    ld reg val
    out port reg

incVia, decVia :: (Inc a, Load a b, Load b a) => a -> b -> Z80ASM
incVia reg addr = do
    ld reg addr
    inc reg
    ld addr reg
decVia reg addr = do
    ld reg addr
    inc reg
    ld addr reg

dw :: [Word16] -> Z80ASM
dw = db . concatMap toBytes
  where
    toBytes w = let (lo, hi) = wordBytes w in [lo, hi]

resw :: Word16 -> Z80ASM
resw = resb . (* 2)

wordBytes :: Word16 -> (Word8, Word8)
wordBytes w = (lo, hi)
  where
    hi = fromIntegral $ w `shiftR` 8
    lo = fromIntegral w

setZ :: Z80ASM
setZ = cp A

unsetC :: Z80ASM
unsetC = Z80.or A

clearA :: Z80ASM
clearA = Z80.xor A

loopB :: Z80ASM -> Z80ASM
loopB body = withLabel \loop -> do
    body
    djnz loop

stringLoopB :: String -> Z80ASM -> Z80 Location
stringLoopB s body = skippable \end -> mdo
    decLoopB (fromIntegral $ length s) body
    jp end
    text <- labelled $ db $ map (fromIntegral . ord) s
    pure text

unlessFlag :: (Jump cc (Location -> Z80ASM)) => cc -> Z80 a -> Z80 a
unlessFlag f body = skippable \end -> do
    jp f end :: Z80ASM
    body

class (NotCond (Not cond), Not (Not cond) ~ cond) => NotCond cond where
    type family Not cond
    flipCond :: cond -> Not cond

instance NotCond Z where
    type Not Z = NZ
    flipCond Z = NZ

instance NotCond NZ where
    type Not NZ = Z
    flipCond NZ = Z

instance NotCond C where
    type Not C = NC
    flipCond C = NC

instance NotCond NC where
    type Not NC = C
    flipCond NC = C

whenFlag :: (NotCond cc, Jump (Not cc) (Location -> Z80ASM)) => cc -> Z80 a -> Z80 a
whenFlag f = unlessFlag (flipCond f)

saveStack :: (Stack reg) => reg -> Z80 a -> Z80 a
saveStack reg body = push reg *> body <* pop reg

align :: Location -> Z80ASM
align loc = do
    current <- label
    case current `mod` loc of
        0 -> pure ()
        n -> resb $ loc - n

orig :: Location -> Z80ASM
orig loc = do
    current <- label
    unless (current <= loc) $ error $
      printf "orig: already beyond target location\ncurrent: %04x\ntarget: %04x" current loc
    resb $ loc - current
