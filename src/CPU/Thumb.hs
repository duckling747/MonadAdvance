{-# LANGUAGE StrictData #-}

module CPU.Thumb
    ( decodeThumb
    ) where

import CPU.Instruction
import Data.Bits
    ( (.&.)
    , (.|.)
    , shiftL
    , shiftR
    , testBit
    )
import Data.Int (Int32)
import Data.Word (Word16)

{-# INLINE decodeThumb #-}
decodeThumb :: Word16 -> Instruction
decodeThumb hw
    -- ADD/SUB register or 3-bit immediate.
    -- This must precede the immediate-shift pattern: both occupy
    -- the 000xxxxx encoding space.
    | (hw .&. 0xF800) == 0x1800 =
        let isImmediate = testBit hw 10
            isSub = testBit hw 9
            rnOrImm = fromIntegral ((hw `shiftR` 6) .&. 0x7)
            rs = fromIntegral ((hw `shiftR` 3) .&. 0x7)
            rd = fromIntegral (hw .&. 0x7)
            op = if isSub then OpSUB else OpADD
            rhs =
                if isImmediate
                    then Immediate (fromIntegral rnOrImm) Nothing
                    else Register rnOrImm
        in Alu op rd (Register rs) rhs True

    -- Immediate shifts: LSL, LSR, ASR.
    | (hw .&. 0xE000) == 0x0000 =
        let opCode = fromIntegral ((hw `shiftR` 11) .&. 0x3) :: Int
            amount = fromIntegral ((hw `shiftR` 6) .&. 0x1F)
            rs = fromIntegral ((hw `shiftR` 3) .&. 0x7)
            rd = fromIntegral (hw .&. 0x7)
            stype = case opCode of
                0 -> ShiftLSL
                1 -> ShiftLSR
                _ -> ShiftASR
        in Alu OpMOV rd (Immediate 0 Nothing)
            (ShiftedRegister rs stype amount) True

    -- MOV/CMP/ADD/SUB immediate.
    | (hw .&. 0xE000) == 0x2000 =
        let opCode = fromIntegral ((hw `shiftR` 11) .&. 0x3) :: Int
            rd = fromIntegral ((hw `shiftR` 8) .&. 0x7)
            imm = fromIntegral (hw .&. 0xFF)
            op = case opCode of
                0 -> OpMOV
                1 -> OpCMP
                2 -> OpADD
                _ -> OpSUB
        in Alu op rd (Register rd) (Immediate imm Nothing) True

    -- ALU operations.
    | (hw .&. 0xFC00) == 0x4000 =
        let opCode = fromIntegral ((hw `shiftR` 6) .&. 0xF) :: Int
            rs = fromIntegral ((hw `shiftR` 3) .&. 0x7)
            rd = fromIntegral (hw .&. 0x7)
            alu op = Alu op rd (Register rd) (Register rs) True
            shift stype =
                Alu OpMOV rd (Register rd)
                    (RegisterShiftedRegister rd stype rs) True
        in case opCode of
            0  -> alu OpAND
            1  -> alu OpEOR
            2  -> shift ShiftLSL
            3  -> shift ShiftLSR
            4  -> shift ShiftASR
            5  -> alu OpADC
            6  -> alu OpSBC
            7  -> shift ShiftROR
            8  -> alu OpTST
            9  -> alu OpNEG
            10 -> alu OpCMP
            11 -> alu OpCMN
            12 -> alu OpORR
            13 -> alu OpMUL
            14 -> alu OpBIC
            _  -> alu OpMVN

    -- High-register operations and BX.
    | (hw .&. 0xFC00) == 0x4400 =
        let opCode = fromIntegral ((hw `shiftR` 8) .&. 0x3) :: Int
            h1 = if testBit hw 7 then 8 else 0
            h2 = if testBit hw 6 then 8 else 0
            rd = fromIntegral (hw .&. 0x7) + h1
            rs = fromIntegral ((hw `shiftR` 3) .&. 0x7) + h2
        in case opCode of
            0 -> Alu OpADD rd (Register rd) (Register rs) False
            1 -> Alu OpCMP rd (Register rd) (Register rs) True
            2 -> Alu OpMOV rd (Immediate 0 Nothing) (Register rs) False
            _ -> BranchExchange rs

    -- PC-relative LDR.
    | (hw .&. 0xF800) == 0x4800 =
        let rd = fromIntegral ((hw `shiftR` 8) .&. 0x7)
            imm = fromIntegral (hw .&. 0xFF) * 4
        in LoadStore True Word 15 rd
            (Immediate imm Nothing) True True False

    -- Register-offset transfers.
    | (hw .&. 0xF000) == 0x5000 =
        let opCode = fromIntegral ((hw `shiftR` 9) .&. 0x7) :: Int
            ro = fromIntegral ((hw `shiftR` 6) .&. 0x7)
            rb = fromIntegral ((hw `shiftR` 3) .&. 0x7)
            rd = fromIntegral (hw .&. 0x7)
            (load, transferWidth) = case opCode of
                0 -> (False, Word)
                1 -> (False, Halfword)
                2 -> (False, Byte)
                3 -> (True, SignedByte)
                4 -> (True, Word)
                5 -> (True, Halfword)
                6 -> (True, Byte)
                _ -> (True, SignedHalfword)
        in LoadStore load transferWidth rb rd
            (Register ro) True True False

    -- Immediate word/byte transfers.
    | (hw .&. 0xE000) == 0x6000 =
        let isByte = testBit hw 12
            load = testBit hw 11
            imm5 = fromIntegral ((hw `shiftR` 6) .&. 0x1F) :: Int
            rb = fromIntegral ((hw `shiftR` 3) .&. 0x7)
            rd = fromIntegral (hw .&. 0x7)
            transferWidth = if isByte then Byte else Word
            imm = fromIntegral (if isByte then imm5 else imm5 * 4)
        in LoadStore load transferWidth rb rd
            (Immediate imm Nothing) True True False

    -- Immediate halfword transfers.
    | (hw .&. 0xF000) == 0x8000 =
        let load = testBit hw 11
            imm5 = fromIntegral ((hw `shiftR` 6) .&. 0x1F) :: Int
            rb = fromIntegral ((hw `shiftR` 3) .&. 0x7)
            rd = fromIntegral (hw .&. 0x7)
        in LoadStore load Halfword rb rd
            (Immediate (fromIntegral (imm5 * 2)) Nothing)
            True True False

    -- SP-relative load/store.
    | (hw .&. 0xF000) == 0x9000 =
        let load = testBit hw 11
            rd = fromIntegral ((hw `shiftR` 8) .&. 0x7)
            imm = fromIntegral (hw .&. 0xFF) * 4
        in LoadStore load Word 13 rd
            (Immediate imm Nothing) True True False

    -- ADD Rd, PC/SP, immediate.
    | (hw .&. 0xF000) == 0xA000 =
        let useSp = testBit hw 11
            rd = fromIntegral ((hw `shiftR` 8) .&. 0x7)
            imm = fromIntegral (hw .&. 0xFF) * 4
        in AddPCSP useSp rd imm

    -- ADD/SUB SP, immediate.
    | (hw .&. 0xFF00) == 0xB000 =
        let isSub = testBit hw 7
            imm = fromIntegral (hw .&. 0x7F) * 4
        in AddSP isSub imm

    -- PUSH/POP.
    | (hw .&. 0xF600) == 0xB400 =
        let isPop = testBit hw 11
            extra = testBit hw 8
            baseMask = hw .&. 0x00FF
            extraMask =
                if extra
                    then if isPop then 0x8000 else 0x4000
                    else 0
            mask = baseMask .|. extraMask
            mode = if isPop then IncrementAfter else DecrementBefore
        in BlockTransfer isPop 13 mask mode True False

    -- Multiple load/store.
    | (hw .&. 0xF000) == 0xC000 =
        let load = testBit hw 11
            rb = fromIntegral ((hw `shiftR` 8) .&. 0x7)
            mask = hw .&. 0x00FF
        in BlockTransfer load rb mask IncrementAfter True False

    -- Conditional branch, SWI, or undefined condition encoding.
    | (hw .&. 0xF000) == 0xD000 =
        let condCode = fromIntegral ((hw `shiftR` 8) .&. 0xF)
            rawOffset = fromIntegral (hw .&. 0x00FF) :: Int32
            signedOffset = (rawOffset `shiftL` 24) `shiftR` 23
        in case condCode of
            14 -> Unknown (fromIntegral hw)
            15 -> SWI (fromIntegral (hw .&. 0x00FF))
            _  -> Branch (decodeCondition condCode) signedOffset False

    -- Unconditional branch.
    | (hw .&. 0xF800) == 0xE000 =
        let rawOffset = fromIntegral (hw .&. 0x07FF) :: Int32
            signedOffset = (rawOffset `shiftL` 21) `shiftR` 20
        in Branch CondAL signedOffset False

    -- Long branch with link: high part.
    | (hw .&. 0xF800) == 0xF000 =
        let rawOffset = fromIntegral (hw .&. 0x07FF) `shiftL` 12 :: Int32
            signedOffset = (rawOffset `shiftL` 9) `shiftR` 9
        in BLHigh signedOffset

    -- Long branch with link: low part.
    | (hw .&. 0xF800) == 0xF800 =
        let imm = fromIntegral (hw .&. 0x07FF) `shiftL` 1
        in BLLow imm

    | otherwise = Unknown (fromIntegral hw)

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
