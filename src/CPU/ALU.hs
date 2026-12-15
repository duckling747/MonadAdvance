{-# LANGUAGE StrictData, UnboxedTuples, BangPatterns, MagicHash #-}

module CPU.ALU
    ( barrelShiftImm
    , evalAlu
    ) where

import CPU.Instruction (AluOp(..), ShiftType(..))
import Data.Bits
    ( (.&.)
    , (.|.)
    , clearBit
    , complement
    , rotateR
    , setBit
    , shiftL
    , shiftR
    , testBit
    , xor
    )
import Data.Int (Int32)
import Data.Word (Word32, Word64)

-- | Immediate barrel shift. Returns the result and carry-out.
{-# INLINE barrelShiftImm #-}
barrelShiftImm :: ShiftType -> Word32 -> Int -> Bool -> (# Word32, Bool #)
barrelShiftImm stype val amt oldC =
    case stype of
        ShiftLSL
            | amt == 0  -> (# val, oldC #)
            | otherwise -> (# val `shiftL` amt, testBit val (32 - amt) #)

        ShiftLSR
            | amt == 0  -> (# 0, testBit val 31 #)
            | otherwise -> (# val `shiftR` amt, testBit val (amt - 1) #)

        ShiftASR
            | amt == 0  ->
                let sign = testBit val 31
                in (# if sign then 0xFFFFFFFF else 0, sign #)
            | otherwise ->
                let shifted =
                        fromIntegral
                            ((fromIntegral val :: Int32) `shiftR` amt)
                in (# shifted, testBit val (amt - 1) #)

        ShiftROR
            | amt == 0  ->
                let cBit = if oldC then 0x80000000 else 0
                in (# (val `shiftR` 1) .|. cBit, testBit val 0 #)
            | otherwise ->
                let res = val `rotateR` amt
                in (# res, testBit res 31 #)

-- | Evaluate an ALU operation.
-- Returns the optional result and the updated CPSR.
{-# INLINE evalAlu #-}
evalAlu :: AluOp -> Word32 -> Word32 -> Bool -> Word32 -> (# Bool, Word32, Word32 #)
evalAlu op a b shiftC cpsr =
    case op of
        OpAND -> logical (a .&. b)
        OpEOR -> logical (a `xor` b)
        OpORR -> logical (a .|. b)
        OpMOV -> logical b
        OpBIC -> logical (a .&. complement b)
        OpMVN -> logical (complement b)

        OpTST -> (# False, 0, setNZC (a .&. b) shiftC #)
        OpTEQ -> (# False, 0, setNZC (a `xor` b) shiftC #)

        OpADD -> let (# res, flags #) = addWithFlags a b 0 in (# True, res, flags #)
        OpADC -> let (# res, flags #) = addWithFlags a b (if oldC then 1 else 0) in (# True, res, flags #)
        OpCMN -> let (# _, flags #) = addWithFlags a b 0 in (# False, 0, flags #)

        OpSUB -> let (# res, flags #) = subWithFlags a b 1 in (# True, res, flags #)
        OpSBC -> let (# res, flags #) = subWithFlags a b (if oldC then 1 else 0) in (# True, res, flags #)
        OpRSB -> let (# res, flags #) = subWithFlags b a 1 in (# True, res, flags #)
        OpRSC -> let (# res, flags #) = subWithFlags b a (if oldC then 1 else 0) in (# True, res, flags #)
        OpCMP -> let (# _, flags #) = subWithFlags a b 1 in (# False, 0, flags #)

        OpMUL -> let !res = a * b in (# True, res, setNZ res #)

        OpNEG -> let (# res, flags #) = subWithFlags 0 b 1 in (# True, res, flags #)

  where
    oldC = testBit cpsr 29
    oldV = testBit cpsr 28

    logical !res = (# True, res, setNZC res shiftC #)

    setNZ res =
        updateFlags cpsr (testBit res 31) (res == 0) oldC oldV

    setNZC res c =
        updateFlags cpsr (testBit res 31) (res == 0) c oldV

    addWithFlags x y cin =
        let sum64 = (fromIntegral x :: Word64) + fromIntegral y + cin
            res   = fromIntegral sum64 :: Word32
            c     = sum64 > 0xFFFFFFFF
            v     = testBit ((complement (x `xor` y)) .&. (x `xor` res)) 31
        in (# res, updateFlags cpsr (testBit res 31) (res == 0) c v #)

    subWithFlags x y cin =
        addWithFlags x (complement y) cin

{-# INLINE updateFlags #-}
updateFlags :: Word32 -> Bool -> Bool -> Bool -> Bool -> Word32
updateFlags base n z c v =
    setFlag 31 n
        . setFlag 30 z
        . setFlag 29 c
        . setFlag 28 v
        $ base
  where
    setFlag bitIdx cond value =
        if cond
            then setBit value bitIdx
            else clearBit value bitIdx
