{-# LANGUAGE StrictData #-}

module CPU.Instruction
    ( Condition(..)
    , AluOp(..)
    , ShiftType(..)
    , Operand(..)
    , Width(..)
    , AddressMode(..)
    , Instruction(..)
    ) where

import Data.Int (Int32)
import Data.Word (Word16, Word32)

data Condition
    = CondEQ | CondNE | CondCS | CondCC
    | CondMI | CondPL | CondVS | CondVC
    | CondHI | CondLS | CondGE | CondLT
    | CondGT | CondLE | CondAL | CondNV
    deriving (Show, Eq)

data AluOp
    = OpAND | OpEOR | OpSUB | OpRSB
    | OpADD | OpADC | OpSBC | OpRSC
    | OpTST | OpTEQ | OpCMP | OpCMN
    | OpORR | OpMOV | OpBIC | OpMVN
    | OpMUL | OpNEG
    deriving (Show, Eq)

data ShiftType
    = ShiftLSL | ShiftLSR | ShiftASR | ShiftROR
    deriving (Show, Eq)

-- Operand2-style values:
-- Immediate: constant and optional shifter carry-out.
-- Register: unshifted register value.
-- ShiftedRegister: register shifted by an immediate amount.
-- RegisterShiftedRegister: register shifted by another register's low byte.
data Operand
    = Immediate {-# UNPACK #-} !Word32 !(Maybe Bool)
    | Register {-# UNPACK #-} !Int
    | ShiftedRegister {-# UNPACK #-} !Int !ShiftType {-# UNPACK #-} !Int
    | RegisterShiftedRegister {-# UNPACK #-} !Int !ShiftType {-# UNPACK #-} !Int
    deriving (Show, Eq)

-- SignedByte and SignedHalfword are load widths.
-- Stores use Byte, Halfword, or Word.
data Width
    = Byte
    | Halfword
    | Word
    | SignedByte
    | SignedHalfword
    deriving (Show, Eq)

-- Block-transfer addressing modes.
data AddressMode
    = IncrementAfter
    | IncrementBefore
    | DecrementAfter
    | DecrementBefore
    deriving (Show, Eq)

data Instruction
    -- ALU operation, destination, first operand, second operand, set flags.
    = Alu !AluOp {-# UNPACK #-} !Int !Operand !Operand !Bool

    -- Single data transfer.
    | LoadStore
        { isLoad    :: Bool
        , width     :: Width
        , rn        :: Int
        , rd        :: Int
        , offset    :: Operand
        , preIndex  :: Bool
        , addOffset :: Bool
        , writeBack :: Bool
        }

    -- Multiple data transfer, including Thumb PUSH and POP.
    | BlockTransfer
        { blockLoad    :: Bool
        , baseReg      :: Int
        , registerList :: Word16
        , addressMode  :: AddressMode
        , writeBack    :: Bool
        , userBank     :: Bool
        }

    -- Condition, signed byte offset, link.
    | Branch !Condition {-# UNPACK #-} !Int32 !Bool

    | BranchExchange {-# UNPACK #-} !Int

    -- Signed, accumulate, set flags, destination, accumulator,
    -- second multiplicand, first multiplicand.
    | Multiply Bool Bool Bool Int Int Int Int

    -- Signed, accumulate, set flags, high destination, low destination,
    -- second multiplicand, first multiplicand.
    | MultiplyLong Bool Bool Bool Int Int Int Int

    -- Use SPSR, destination register.
    | MRS Bool Int

    -- Use SPSR, field mask, source operand (Register or Immediate).
    | MSR Bool Word32 Operand

    | SWI Word32

    -- Thumb two-part long branch with link.
    | BLHigh {-# UNPACK #-} !Int32
    | BLLow {-# UNPACK #-} !Word32

    -- Thumb ADD/SUB SP, offset.
    | AddSP Bool Word32

    -- Thumb ADD Rd, PC/SP, offset.
    | AddPCSP Bool Int Word32

    -- Byte swap, base register, destination register, source register.
    | Swap Bool Int Int Int

    | Unknown Word32

    deriving (Show, Eq)
