{-# LANGUAGE StrictData #-}

module CPU.Arm
    ( decodeArm
    , decodeCondition
    ) where

import CPU.Instruction
import Data.Bits
    ( (.&.)
    , (.|.)
    , rotateR
    , shiftL
    , shiftR
    , testBit
    )
import Data.Int (Int32)
import Data.Word (Word32)

decodeCondition :: Int -> Condition
decodeCondition code =
    case code of
        0  -> CondEQ
        1  -> CondNE
        2  -> CondCS
        3  -> CondCC
        4  -> CondMI
        5  -> CondPL
        6  -> CondVS
        7  -> CondVC
        8  -> CondHI
        9  -> CondLS
        10 -> CondGE
        11 -> CondLT
        12 -> CondGT
        13 -> CondLE
        14 -> CondAL
        _  -> CondNV

{-# INLINE decodeArm #-}
decodeArm :: Word32 -> Instruction
decodeArm word
    -- MRS: move CPSR/SPSR to a general-purpose register.
    | (word .&. 0x0FBF0FFF) == 0x010F0000 =
        let useSPSR = testBit word 22
            rd = fromIntegral ((word `shiftR` 12) .&. 0xF)
        in MRS useSPSR rd

    -- SWP / SWPB: single data swap.
    | (word .&. 0x0FB00FF0) == 0x01000090 =
        let isByte = testBit word 22
            rn = fromIntegral ((word `shiftR` 16) .&. 0xF)
            rd = fromIntegral ((word `shiftR` 12) .&. 0xF)
            rm = fromIntegral (word .&. 0xF)
        in Swap isByte rn rd rm

    -- Halfword and signed data transfers.
    | (word .&. 0x0E000090) == 0x00000090
      && ((word `shiftR` 5) .&. 0x3) /= 0 =
        let pre = testBit word 24
            add = testBit word 23
            immediateOffset = testBit word 22
            writeBack = testBit word 21
            load = testBit word 20
            rn = fromIntegral ((word `shiftR` 16) .&. 0xF)
            rd = fromIntegral ((word `shiftR` 12) .&. 0xF)
            sh = (word `shiftR` 5) .&. 0x3
            transferWidth =
                case sh of
                    1 -> Halfword
                    2 -> SignedByte
                    _ -> SignedHalfword
            transferOffset =
                if immediateOffset
                    then
                        Immediate
                            ((((word `shiftR` 4) .&. 0xF0)
                                .|. (word .&. 0xF)))
                            Nothing
                    else Register (fromIntegral (word .&. 0xF))
        in LoadStore load transferWidth rn rd transferOffset
            pre add writeBack

    -- BX: branch and exchange instruction set.
    | (word .&. 0x0FFFFFF0) == 0x012FFF10 =
        BranchExchange (fromIntegral (word .&. 0xF))

    -- Long multiply and accumulate.
    | (word .&. 0x0F8000F0) == 0x00800090 =
        let isSigned = testBit word 22
            accumulate = testBit word 21
            setFlags = testBit word 20
            rdHi = fromIntegral ((word `shiftR` 16) .&. 0xF)
            rdLo = fromIntegral ((word `shiftR` 12) .&. 0xF)
            rs = fromIntegral ((word `shiftR` 8) .&. 0xF)
            rm = fromIntegral (word .&. 0xF)
        in MultiplyLong isSigned accumulate setFlags rdHi rdLo rs rm

    -- Multiply and multiply-accumulate.
    | (word .&. 0x0FC000F0) == 0x00000090 =
        let accumulate = testBit word 21
            setFlags = testBit word 20
            rd = fromIntegral ((word `shiftR` 16) .&. 0xF)
            rn = fromIntegral ((word `shiftR` 12) .&. 0xF)
            rs = fromIntegral ((word `shiftR` 8) .&. 0xF)
            rm = fromIntegral (word .&. 0xF)
        in Multiply False accumulate setFlags rd rn rs rm

    -- B and BL.
    | (word .&. 0x0E000000) == 0x0A000000 =
        let condition = decodeCondition
                (fromIntegral ((word `shiftR` 28) .&. 0xF))
            link = testBit word 24
            rawOffset = fromIntegral (word .&. 0x00FFFFFF) :: Int32
            signedOffset = (rawOffset `shiftL` 8) `shiftR` 6
        in Branch condition signedOffset link

    -- Software interrupt.
    | (word .&. 0x0F000000) == 0x0F000000 =
        SWI word

    -- MSR (register): move a general-purpose register to CPSR/SPSR.
    | (word .&. 0x0FB0FFF0) == 0x0120F000 =
        let useSPSR = testBit word 22
            fields = (word `shiftR` 16) .&. 0xF
            fieldMask =
                (if testBit fields 0 then 0x000000FF else 0)
                .|. (if testBit fields 1 then 0x0000FF00 else 0)
                .|. (if testBit fields 2 then 0x00FF0000 else 0)
                .|. (if testBit fields 3 then 0xFF000000 else 0)
            rm = fromIntegral (word .&. 0xF)
        in MSR useSPSR fieldMask (Register rm)

    -- MSR (immediate): move a rotated 8-bit immediate to CPSR/SPSR.
    | (word .&. 0x0FB0F000) == 0x0320F000 =
        let useSPSR = testBit word 22
            fields = (word `shiftR` 16) .&. 0xF
            fieldMask =
                (if testBit fields 0 then 0x000000FF else 0)
                .|. (if testBit fields 1 then 0x0000FF00 else 0)
                .|. (if testBit fields 2 then 0x00FF0000 else 0)
                .|. (if testBit fields 3 then 0xFF000000 else 0)
            imm8 = word .&. 0xFF
            rotate = fromIntegral ((word `shiftR` 8) .&. 0xF) * 2
            value = rotateR imm8 rotate
        in MSR useSPSR fieldMask (Immediate value Nothing)

    -- Single data transfer: LDR, STR, LDRB, STRB.
    | (word .&. 0x0C000000) == 0x04000000 =
        let registerOffset = testBit word 25
            pre = testBit word 24
            add = testBit word 23
            byteTransfer = testBit word 22
            writeBack = testBit word 21
            load = testBit word 20
            rn = fromIntegral ((word `shiftR` 16) .&. 0xF)
            rd = fromIntegral ((word `shiftR` 12) .&. 0xF)
            transferOffset =
                if registerOffset
                    then
                        let rm = fromIntegral (word .&. 0xF)
                            shiftAmount =
                                fromIntegral ((word `shiftR` 7) .&. 0x1F)
                            shiftType = decodeShiftType
                                (fromIntegral ((word `shiftR` 5) .&. 0x3))
                        in ShiftedRegister rm shiftType shiftAmount
                    else Immediate (word .&. 0xFFF) Nothing
            transferWidth = if byteTransfer then Byte else Word
        in LoadStore load transferWidth rn rd transferOffset
            pre add writeBack

    -- Block data transfer: LDM/STM.
    | (word .&. 0x0E000000) == 0x08000000 =
        let pre = testBit word 24
            add = testBit word 23
            sBit = testBit word 22
            writeBack = testBit word 21
            load = testBit word 20
            rn = fromIntegral ((word `shiftR` 16) .&. 0xF)
            regList = fromIntegral (word .&. 0xFFFF)
            mode =
                case (pre, add) of
                    (False, True)  -> IncrementAfter
                    (True, True)   -> IncrementBefore
                    (False, False) -> DecrementAfter
                    (True, False)  -> DecrementBefore
        in BlockTransfer load rn regList mode writeBack sBit

    -- Data-processing instructions.
    | (word .&. 0x0C000000) == 0x00000000 =
        let opcode = fromIntegral ((word `shiftR` 21) .&. 0xF)
            setFlags = testBit word 20
            rn = fromIntegral ((word `shiftR` 16) .&. 0xF)
            rd = fromIntegral ((word `shiftR` 12) .&. 0xF)
            operand2 = decodeOperand2 word
        in case decodeAluOp opcode of
            Just op -> Alu op rd (Register rn) operand2 setFlags
            Nothing -> Unknown word

    | otherwise = Unknown word

decodeAluOp :: Int -> Maybe AluOp
decodeAluOp opcode =
    case opcode of
        0  -> Just OpAND
        1  -> Just OpEOR
        2  -> Just OpSUB
        3  -> Just OpRSB
        4  -> Just OpADD
        5  -> Just OpADC
        6  -> Just OpSBC
        7  -> Just OpRSC
        8  -> Just OpTST
        9  -> Just OpTEQ
        10 -> Just OpCMP
        11 -> Just OpCMN
        12 -> Just OpORR
        13 -> Just OpMOV
        14 -> Just OpBIC
        15 -> Just OpMVN
        _  -> Nothing

decodeShiftType :: Int -> ShiftType
decodeShiftType code =
    case code of
        0 -> ShiftLSL
        1 -> ShiftLSR
        2 -> ShiftASR
        _ -> ShiftROR

decodeOperand2 :: Word32 -> Operand
decodeOperand2 word
    | testBit word 25 =
        let imm8 = word .&. 0xFF
            rotate = fromIntegral ((word `shiftR` 8) .&. 0xF) * 2
            value = rotateR imm8 rotate
            carry = if rotate == 0 then Nothing else Just (testBit value 31)
        in Immediate value carry

    | testBit word 4 =
        let rm = fromIntegral (word .&. 0xF)
            rs = fromIntegral ((word `shiftR` 8) .&. 0xF)
            shiftType = decodeShiftType
                (fromIntegral ((word `shiftR` 5) .&. 0x3))
        in RegisterShiftedRegister rm shiftType rs

    | otherwise =
        let rm = fromIntegral (word .&. 0xF)
            amount = fromIntegral ((word `shiftR` 7) .&. 0x1F)
            shiftType = decodeShiftType
                (fromIntegral ((word `shiftR` 5) .&. 0x3))
        in ShiftedRegister rm shiftType amount
