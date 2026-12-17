{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE StrictData, UnboxedTuples, BangPatterns #-}

{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE LambdaCase #-}

module CPU.Core
    ( CPU(..)
    , newCPU
    , getReg
    , setReg
    , stepCPU
    , runCycles
    , triggerIRQ
    ) where

import CPU.ALU (barrelShiftImm, evalAlu)
import CPU.Arm (decodeArm, decodeCondition)
import CPU.Instruction
import CPU.Thumb (decodeThumb)
import Control.Monad (forM_, unless, when)
import Data.Bits
    ( (.&.)
    , (.|.)
    , clearBit
    , complement
    , popCount
    , rotateR
    , setBit
    , shiftL
    , shiftR
    , testBit
    , countTrailingZeros
    )
import Data.IORef (writeIORef)
import Data.Int (Int8, Int16, Int32, Int64)
import Data.Word (Word64)
import Cartridge (Cartridge)
import Data.Vector.Mutable qualified as BV
import Data.Vector.Unboxed.Mutable (IOVector)
import Data.Vector.Unboxed.Mutable qualified as MV
import Data.Word (Word8, Word16, Word32)
import Memory.Bus
    ( Bus(..)
    , iwram
    , read8
    , read16
    , read32
    , resetRam
    , write8
    , write16
    , write32
    , ScalarSlot(..)
    , slotPrefetchAfterFetch, slotSeqWait, slotCurPc, slotPrefetchEn
    , stepTimers
    , readScalarInt, writeScalarInt, readScalarW64, writeScalarW64
    , rdRom16, rdRom32, rdByteArr16, wrByteArr32
    , memoryAccessCycles
    )

data CpuMode
    = ModeUser | ModeFIQ | ModeIRQ | ModeSVC
    | ModeABT | ModeUND | ModeSYS
    deriving (Show, Eq)

data CPU = CPU
    { regs          :: {-# UNPACK #-} !(IOVector Word32)
    , cpsr          :: {-# UNPACK #-} !(IOVector Word32)
    , bankUsr       :: {-# UNPACK #-} !(IOVector Word32)
    , bankFiq       :: {-# UNPACK #-} !(IOVector Word32)
    , bankIrq       :: {-# UNPACK #-} !(IOVector Word32)
    , bankSvc       :: {-# UNPACK #-} !(IOVector Word32)
    , bankAbt       :: {-# UNPACK #-} !(IOVector Word32)
    , bankUnd       :: {-# UNPACK #-} !(IOVector Word32)
    , spsr          :: {-# UNPACK #-} !(IOVector Word32)
    , pipeState     :: {-# UNPACK #-} !(IOVector Word32)
    , armCacheTag    :: {-# UNPACK #-} !(IOVector Word32)
    , armCacheVal    :: {-# UNPACK #-} !(BV.IOVector Instruction)
    , thumbCacheTag  :: {-# UNPACK #-} !(IOVector Word32)
    , thumbCacheVal  :: {-# UNPACK #-} !(BV.IOVector Instruction)
    , armBlockTag    :: {-# UNPACK #-} !(IOVector Word32)
    , armBlockVal    :: {-# UNPACK #-} !(BV.IOVector BlockFn)
    , thumbBlockTag  :: {-# UNPACK #-} !(IOVector Word32)
    , thumbBlockVal  :: {-# UNPACK #-} !(BV.IOVector BlockFn)
    , iwramBlockTag  :: {-# UNPACK #-} !(IOVector Word64)
    , iwramBlockVal  :: {-# UNPACK #-} !(BV.IOVector BlockFn)
    }

type BlockFn = CPU -> Bus -> Word32 -> IO Int

parseMode :: Word32 -> CpuMode
parseMode flags =
    case flags .&. 0x1F of
        0x10 -> ModeUser
        0x11 -> ModeFIQ
        0x12 -> ModeIRQ
        0x13 -> ModeSVC
        0x17 -> ModeABT
        0x1B -> ModeUND
        0x1F -> ModeSYS
        _    -> ModeSYS

bankIndex :: CpuMode -> Int
bankIndex = \case
    ModeFIQ -> 1
    ModeIRQ -> 2
    ModeSVC -> 3
    ModeABT -> 4
    ModeUND -> 5
    _       -> 0

newCPU :: Cartridge -> IO CPU
newCPU _cart = do
    regs    <- MV.replicate 16 0
    cpsr    <- MV.replicate 1 0x0000001F
    bankUsr <- MV.replicate 7 0
    bankFiq <- MV.replicate 7 0
    bankIrq <- MV.replicate 2 0
    bankSvc <- MV.replicate 2 0
    bankAbt <- MV.replicate 2 0
    bankUnd <- MV.replicate 2 0
    spsr          <- MV.replicate 6 0
    pipeState     <- MV.replicate 7 0
    MV.write pipeState 0 0xFFFFFFFF
    MV.write pipeState 4 0xFFFFFFFF

    MV.write regs 13 0x03007F00
    MV.write regs 15 0x08000000
    MV.write bankUsr 5 0x03007F00
    MV.write bankIrq 0 0x03007FA0
    MV.write bankSvc 0 0x03007FE0

    armCacheTag    <- MV.replicate 16384 0xFFFFFFFF
    armCacheVal    <- BV.replicate 16384 (Unknown 0)
    thumbCacheTag  <- MV.replicate 16384 0xFFFFFFFF
    thumbCacheVal  <- BV.replicate 16384 (Unknown 0)
    armBlockTag    <- MV.replicate 16384 0xFFFFFFFF
    armBlockVal    <- BV.replicate 16384 (\_ _ _ -> pure 0)
    thumbBlockTag  <- MV.replicate 16384 0xFFFFFFFF
    thumbBlockVal  <- BV.replicate 16384 (\_ _ _ -> pure 0)
    iwramBlockTag  <- MV.replicate 8192 0xFFFFFFFFFFFFFFFF
    iwramBlockVal  <- BV.replicate 8192 (\_ _ _ -> pure 0)
    pure CPU { .. }

{-# INLINE getReg #-}
getReg :: CPU -> Int -> IO Word32
getReg cpu idx = MV.unsafeRead (regs cpu) idx

{-# INLINE setReg #-}
setReg :: CPU -> Int -> Word32 -> IO ()
setReg cpu idx val = MV.unsafeWrite (regs cpu) idx val

{-# INLINE writeCPSR #-}
writeCPSR :: CPU -> Word32 -> IO ()
writeCPSR cpu newFlags = do
    oldFlags <- MV.unsafeRead (cpsr cpu) 0
    MV.unsafeWrite (cpsr cpu) 0 newFlags
    switchMode cpu (parseMode oldFlags) (parseMode newFlags)

{-# INLINE readRegPipeline #-}
readRegPipeline :: CPU -> Word32 -> Bool -> Int -> IO Word32
readRegPipeline cpu pc thumb idx
    | idx == 15 = pure (pc + if thumb then 4 else 8)
    | otherwise = getReg cpu idx

{-# INLINE readRegStore #-}
readRegStore :: CPU -> Word32 -> Int -> IO Word32
readRegStore cpu pc idx
    | idx == 15 = pure (pc + 12)
    | otherwise = getReg cpu idx

switchMode :: CPU -> CpuMode -> CpuMode -> IO ()
switchMode cpu oldMode newMode
    | oldMode == newMode = pure ()
    | otherwise = do
        switchFiqBank
        saveStackLink oldMode
        loadStackLink newMode
  where
    copy5 src srcOff dst dstOff =
        let loop !i
                | i == 5 = pure ()
                | otherwise = do
                    v <- MV.unsafeRead src (srcOff + i)
                    MV.unsafeWrite dst (dstOff + i) v
                    loop (i + 1)
        in loop 0

    switchFiqBank
        | oldMode == ModeFIQ && newMode /= ModeFIQ = do
            copy5 (regs cpu) 8 (bankFiq cpu) 0
            copy5 (bankUsr cpu) 0 (regs cpu) 8
        | oldMode /= ModeFIQ && newMode == ModeFIQ = do
            copy5 (regs cpu) 8 (bankUsr cpu) 0
            copy5 (bankFiq cpu) 0 (regs cpu) 8
        | otherwise = pure ()

    saveStackLink mode =
        case mode of
            ModeUser -> saveUser
            ModeSYS  -> saveUser
            ModeFIQ  -> saveFiq
            ModeIRQ  -> savePair (bankIrq cpu)
            ModeSVC  -> savePair (bankSvc cpu)
            ModeABT  -> savePair (bankAbt cpu)
            ModeUND  -> savePair (bankUnd cpu)

    loadStackLink mode =
        case mode of
            ModeUser -> loadUser
            ModeSYS  -> loadUser
            ModeFIQ  -> loadFiq
            ModeIRQ  -> loadPair (bankIrq cpu)
            ModeSVC  -> loadPair (bankSvc cpu)
            ModeABT  -> loadPair (bankAbt cpu)
            ModeUND  -> loadPair (bankUnd cpu)

    saveUser = do
        MV.unsafeRead (regs cpu) 13 >>= MV.unsafeWrite (bankUsr cpu) 5
        MV.unsafeRead (regs cpu) 14 >>= MV.unsafeWrite (bankUsr cpu) 6

    loadUser = do
        MV.unsafeRead (bankUsr cpu) 5 >>= MV.unsafeWrite (regs cpu) 13
        MV.unsafeRead (bankUsr cpu) 6 >>= MV.unsafeWrite (regs cpu) 14

    saveFiq = do
        MV.unsafeRead (regs cpu) 13 >>= MV.unsafeWrite (bankFiq cpu) 5
        MV.unsafeRead (regs cpu) 14 >>= MV.unsafeWrite (bankFiq cpu) 6

    loadFiq = do
        MV.unsafeRead (bankFiq cpu) 5 >>= MV.unsafeWrite (regs cpu) 13
        MV.unsafeRead (bankFiq cpu) 6 >>= MV.unsafeWrite (regs cpu) 14

    savePair bank = do
        MV.unsafeRead (regs cpu) 13 >>= MV.write bank 0
        MV.unsafeRead (regs cpu) 14 >>= MV.write bank 1

    loadPair bank = do
        MV.read bank 0 >>= MV.unsafeWrite (regs cpu) 13
        MV.read bank 1 >>= MV.unsafeWrite (regs cpu) 14


triggerIRQ :: CPU -> IO ()
triggerIRQ cpu = do
    flags <- MV.unsafeRead (cpsr cpu) 0
    if testBit flags 7
        then pure ()
        else do
            pc <- getReg cpu 15
            MV.unsafeWrite (spsr cpu) 2 flags
            let irqFlags = (flags .&. complement 0x3F) .|. 0x92
            writeCPSR cpu irqFlags
            setReg cpu 14 (pc + 4)
            setReg cpu 15 0x00000018

{-# INLINE checkCondition #-}
checkCondition :: Word32 -> Condition -> Bool
checkCondition flags cond =
    case cond of
        CondEQ -> z
        CondNE -> not z
        CondCS -> c
        CondCC -> not c
        CondMI -> n
        CondPL -> not n
        CondVS -> v
        CondVC -> not v
        CondHI -> c && not z
        CondLS -> not c || z
        CondGE -> n == v
        CondLT -> n /= v
        CondGT -> not z && n == v
        CondLE -> z || n /= v
        CondAL -> True
        CondNV -> False
  where
    n = testBit flags 31
    z = testBit flags 30
    c = testBit flags 29
    v = testBit flags 28


{-# INLINE finishStepCycles #-}
finishStepCycles :: Bus -> IOVector Word32 -> Int -> Int -> Int -> IO Int
finishStepCycles bus ps region fetchWait !baseCyc = do
    when (region >= 0x08 && region <= 0x0D) $ do
        let ScalarSlot pfSlot = slotPrefetchEn
            ScalarSlot afSlot = slotPrefetchAfterFetch
            ScalarSlot swSlot = slotSeqWait
        pfEn <- readScalarInt (busScalars bus) pfSlot
        when (pfEn == 1) $ do
            pfAfterFetch <- readScalarInt (busScalars bus) afSlot
            sWaitVal     <- readScalarInt (busScalars bus) swSlot
            let !internal = max 0 (baseCyc - 1)
                !gained   = internal `shiftR` countTrailingZeros (max 1 sWaitVal)
            MV.unsafeWrite ps 1 (fromIntegral (min 8 (pfAfterFetch + gained)))
    pure (baseCyc + fetchWait)

runCycles :: CPU -> Bus -> Bool -> Int -> IO ()
runCycles cpu bus !isDraw !totalCycles = do
    pc0    <- getReg cpu 15
    flags0 <- MV.unsafeRead (cpsr cpu) 0
    go totalCycles 0 pc0 flags0
  where
    go !remaining !acc !pc !flags
        | remaining <= 0 =
            when (acc > 0) $ do
                _ <- stepTimers bus (fromIntegral acc)
                pure ()
        | otherwise = do
            stalls <- readScalarInt (busScalars bus) 11
            if stalls > 0
                then do
                    let !takeStall = min remaining stalls
                        !acc'      = acc + takeStall
                    writeScalarInt (busScalars bus) 11 (stalls - takeStall)
                    if acc' >= 128
                        then do
                            _ <- stepTimers bus (fromIntegral acc')
                            go (remaining - takeStall) 0 pc flags
                        else go (remaining - takeStall) acc' pc flags
                else do
                    isHalted <- readScalarInt (busScalars bus) 27
                    if isHalted /= 0
                        then do
                            _ <- stepTimers bus (fromIntegral (acc + remaining))
                            pure ()
                        else do
                            when isDraw $ writeScalarInt (busScalars bus) 13 (totalCycles - remaining)
                            cycles <- stepCPURegs cpu bus isDraw pc flags
                            if cycles <= 0
                                then when (acc > 0) $ do
                                    _ <- stepTimers bus (fromIntegral acc)
                                    pure ()
                                else do
                                    pc'    <- getReg cpu 15
                                    flags' <- MV.unsafeRead (cpsr cpu) 0
                                    let !used = max 1 cycles
                                        !acc' = acc + used
                                    if acc' >= 128
                                        then do
                                            _ <- stepTimers bus (fromIntegral acc')
                                            go (remaining - used) 0 pc' flags'
                                        else go (remaining - used) acc' pc' flags'

{-# INLINE stepCPU #-}
stepCPU :: CPU -> Bus -> IO Int
stepCPU cpu bus = do
    pc0    <- getReg cpu 15
    flags0 <- MV.unsafeRead (cpsr cpu) 0
    stepCPURegs cpu bus False pc0 flags0

{-# INLINE stepCPURegs #-}
stepCPURegs :: CPU -> Bus -> Bool -> Word32 -> Word32 -> IO Int
stepCPURegs cpu bus !_isDraw !pcIn !flagsIn = do
    isHalted <- readScalarInt (busScalars bus) 27
    if isHalted /= 0
        then pure 1
        else do
            if16 <- rdByteArr16 (ioRegs bus) 0x202
            (!pc, !flags) <-
                if if16 /= 0 && not (testBit flagsIn 7)
                    then do
                        imeB <- MV.unsafeRead (ioRegs bus) 0x208
                        if testBit imeB 0
                            then do
                                ie16 <- rdByteArr16 (ioRegs bus) 0x200
                                let active16 = ie16 .&. if16
                                if active16 /= 0
                                    then do
                                        let activeL = fromIntegral active16
                                            activeH = fromIntegral (active16 `shiftR` 8)
                                        bL <- read8 bus 0x03007FF8
                                        bH <- read8 bus 0x03007FF9
                                        write8 bus 0x03007FF8 (bL .|. activeL)
                                        write8 bus 0x03007FF9 (bH .|. activeH)
                                        writeIORef (lastBiosWord bus) 0xE25EF004
                                        triggerIRQ cpu
                                        pcIrq <- getReg cpu 15
                                        flIrq <- MV.unsafeRead (cpsr cpu) 0
                                        pure (pcIrq, flIrq)
                                    else pure (pcIn, flagsIn)
                            else pure (pcIn, flagsIn)
                    else pure (pcIn, flagsIn)
            let ScalarSlot pcSlot = slotCurPc
            if pc < 0x4000
                then writeScalarW64 (busScalars bus) pcSlot (fromIntegral pc)
                else do
                    lastPc <- readScalarW64 (busScalars bus) pcSlot
                    when (lastPc < 0x4000) $
                        writeScalarW64 (busScalars bus) pcSlot (fromIntegral pc)
            let isThumb = testBit flags 5
                stepBytes = if isThumb then 2 else 4 :: Word32
                region = fromIntegral (pc `shiftR` 24) :: Int
            if region >= 0x08 && region <= 0x0C && (pc .&. 0x01FFFF00) /= 0
                then if isThumb
                    then do
                        let !slot = fromIntegral ((pc `shiftR` 1) .&. 0x3FFF) :: Int
                        tag <- MV.unsafeRead (thumbBlockTag cpu) slot
                        blk <- if tag == pc
                            then BV.unsafeRead (thumbBlockVal cpu) slot
                            else do
                                let !compiled = compileThumbBlock bus pc
                                MV.unsafeWrite (thumbBlockTag cpu) slot pc
                                BV.unsafeWrite (thumbBlockVal cpu) slot compiled
                                pure compiled
                        blk cpu bus flags
                    else do
                        let !slot = fromIntegral ((pc `shiftR` 2) .&. 0x3FFF) :: Int
                        tag <- MV.unsafeRead (armBlockTag cpu) slot
                        blk <- if tag == pc
                            then BV.unsafeRead (armBlockVal cpu) slot
                            else do
                                let !compiled = compileArmBlock bus pc
                                MV.unsafeWrite (armBlockTag cpu) slot pc
                                BV.unsafeWrite (armBlockVal cpu) slot compiled
                                pure compiled
                        blk cpu bus flags
                else stepSingleInstr cpu bus pc flags isThumb stepBytes region

readsFlags :: Instruction -> Bool
readsFlags inst = case inst of
    Alu OpADC _ _ _ _ -> True
    Alu OpSBC _ _ _ _ -> True
    Alu OpRSC _ _ _ _ -> True
    Alu _ _ _ (ShiftedRegister _ ShiftROR 0) _ -> True
    Branch cond _ _ -> cond /= CondAL
    MRS _ _ -> True
    MSR _ _ _ -> True
    _ -> False

writesAllFlags :: Instruction -> Bool
writesAllFlags inst = case inst of
    Alu OpMUL _ _ _ _ -> False
    Alu _ _ _ _ True  -> True
    _                 -> False

flagsDeadAhead :: Bus -> Int -> Int -> Bool
flagsDeadAhead bus !off !remLeft
    | remLeft <= 0 = False
    | otherwise =
        let !inst = decodeThumb (rdRom16 (rom bus) off)
        in if readsFlags inst
            then False
            else if writesAllFlags inst
                then True
                else case inst of
                    LoadStore _ _ _ rd _ _ _ _ | rd /= 15 -> flagsDeadAhead bus (off + 2) (remLeft - 1)
                    AddSP _ _ -> flagsDeadAhead bus (off + 2) (remLeft - 1)
                    AddPCSP _ _ _ -> flagsDeadAhead bus (off + 2) (remLeft - 1)
                    _ -> False

type TBlockFn = CPU -> Bus -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> IO Int

{-# INLINE getLowReg #-}
getLowReg :: Int -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> Word32
getLowReg r r0 r1 r2 r3 r4 r5 r6 r7 = case r of
    0 -> r0; 1 -> r1; 2 -> r2; 3 -> r3
    4 -> r4; 5 -> r5; 6 -> r6; _ -> r7

{-# INLINE setLowReg #-}
setLowReg :: Int -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> Word32
          -> (Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> a) -> a
setLowReg r v r0 r1 r2 r3 r4 r5 r6 r7 k = case r of
    0 -> k v  r1 r2 r3 r4 r5 r6 r7
    1 -> k r0 v  r2 r3 r4 r5 r6 r7
    2 -> k r0 r1 v  r3 r4 r5 r6 r7
    3 -> k r0 r1 r2 v  r4 r5 r6 r7
    4 -> k r0 r1 r2 r3 v  r5 r6 r7
    5 -> k r0 r1 r2 r3 r4 v  r6 r7
    6 -> k r0 r1 r2 r3 r4 r5 v  r7
    _ -> k r0 r1 r2 r3 r4 r5 r6 v

{-# INLINE flushLowRegs #-}
flushLowRegs :: CPU -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> IO ()
flushLowRegs cpu !r0 !r1 !r2 !r3 !r4 !r5 !r6 !r7 = do
    let !rv = regs cpu
    MV.unsafeWrite rv 0 r0; MV.unsafeWrite rv 1 r1; MV.unsafeWrite rv 2 r2; MV.unsafeWrite rv 3 r3
    MV.unsafeWrite rv 4 r4; MV.unsafeWrite rv 5 r5; MV.unsafeWrite rv 6 r6; MV.unsafeWrite rv 7 r7

{-# INLINE evalThumbOpReg #-}
evalThumbOpReg :: Word32 -> Word32 -> Operand -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> (# Word32, Bool #)
evalThumbOpReg pc flags op r0 r1 r2 r3 r4 r5 r6 r7 = case op of
    Immediate val carry ->
        (# val, maybe (testBit flags 29) id carry #)
    Register idx ->
        let !v = if idx == 15 then pc + 4 else getLowReg idx r0 r1 r2 r3 r4 r5 r6 r7
        in (# v, testBit flags 29 #)
    ShiftedRegister rm stype amt ->
        let !v = if rm == 15 then pc + 4 else getLowReg rm r0 r1 r2 r3 r4 r5 r6 r7
        in barrelShiftImm stype v amt (testBit flags 29)
    RegisterShiftedRegister rm stype rs ->
        let !v = if rm == 15 then pc + 4 else getLowReg rm r0 r1 r2 r3 r4 r5 r6 r7
            !s = getLowReg rs r0 r1 r2 r3 r4 r5 r6 r7
        in shiftRegister v stype (fromIntegral (s .&. 0xFF)) (testBit flags 29)

isLowOp :: Operand -> Bool
isLowOp (Immediate _ _) = True
isLowOp (Register r) = r < 8 || r == 15
isLowOp (ShiftedRegister r _ _) = r < 8 || r == 15
isLowOp (RegisterShiftedRegister rm _ rs) = rm < 8 && rs < 8

compileThumbBlock :: Bus -> Word32 -> BlockFn
compileThumbBlock bus !startPc =
    let !baseOff = fromIntegral (startPc .&. 0x01FFFFFE) :: Int
        !maxInstrs = min 24 ((0x100 - fromIntegral (startPc .&. 0xFF)) `shiftR` 1)
        build :: Int -> Word32 -> Int -> Int -> TBlockFn
        build !k !curPc !off !accBaseCyc
            | k >= maxInstrs = finalize curPc accBaseCyc k
            | otherwise =
                let !hw = rdRom16 (rom bus) off
                    !inst = decodeThumb hw
                    !nextPc = curPc + 2
                    !nextOff = off + 2
                    !c = estimateInstructionCycles inst
                in case inst of
                    Alu op rd lhs rhs setFlags | rd < 8 && isLowOp lhs && isLowOp rhs ->
                        let !rest = build (k + 1) nextPc nextOff (accBaseCyc + c)
                        in if not setFlags || flagsDeadAhead bus nextOff (maxInstrs - k - 1)
                            then \cpu b !fl !r0 !r1 !r2 !r3 !r4 !r5 !r6 !r7 ->
                                let !(# a, _ #) = evalThumbOpReg curPc fl lhs r0 r1 r2 r3 r4 r5 r6 r7
                                    !(# rhsV, sc #) = evalThumbOpReg curPc fl rhs r0 r1 r2 r3 r4 r5 r6 r7
                                    !(# _, val, _ #) = evalAlu op a rhsV sc fl
                                in setLowReg rd val r0 r1 r2 r3 r4 r5 r6 r7 (rest cpu b fl)
                            else \cpu b !fl !r0 !r1 !r2 !r3 !r4 !r5 !r6 !r7 -> do
                                let !(# a, _ #) = evalThumbOpReg curPc fl lhs r0 r1 r2 r3 r4 r5 r6 r7
                                    !(# rhsV, sc #) = evalThumbOpReg curPc fl rhs r0 r1 r2 r3 r4 r5 r6 r7
                                    !(# hasRes, val, fl' #) = evalAlu op a rhsV sc fl
                                writeCPSR cpu fl'
                                if hasRes
                                    then setLowReg rd val r0 r1 r2 r3 r4 r5 r6 r7 (rest cpu b fl')
                                    else rest cpu b fl' r0 r1 r2 r3 r4 r5 r6 r7
                    AddPCSP useSp rd amt | rd < 8 ->
                        let !basePc = (curPc + 4) .&. complement 3
                            !rest = build (k + 1) nextPc nextOff (accBaseCyc + c)
                        in \cpu b !fl !r0 !r1 !r2 !r3 !r4 !r5 !r6 !r7 -> do
                            base <- if useSp then getReg cpu 13 else pure basePc
                            setLowReg rd (base + amt) r0 r1 r2 r3 r4 r5 r6 r7 (rest cpu b fl)
                    AddSP isSub amt ->
                        let !rest = build (k + 1) nextPc nextOff (accBaseCyc + c)
                        in \cpu b !fl !r0 !r1 !r2 !r3 !r4 !r5 !r6 !r7 -> do
                            sp <- getReg cpu 13
                            setReg cpu 13 (if isSub then sp - amt else sp + amt)
                            rest cpu b fl r0 r1 r2 r3 r4 r5 r6 r7
                    LoadStore load w rn rd offOp pre add wb | rd /= 15 ->
                        let !rest = build (k + 1) nextPc nextOff (accBaseCyc + c)
                        in \cpu b !fl !r0 !r1 !r2 !r3 !r4 !r5 !r6 !r7 -> do
                            flushLowRegs cpu r0 r1 r2 r3 r4 r5 r6 r7
                            _ <- executeLoadStore cpu b curPc fl True load w rn rd offOp pre add wb
                            let !rv = regs cpu
                            r0' <- MV.unsafeRead rv 0; r1' <- MV.unsafeRead rv 1; r2' <- MV.unsafeRead rv 2; r3' <- MV.unsafeRead rv 3
                            r4' <- MV.unsafeRead rv 4; r5' <- MV.unsafeRead rv 5; r6' <- MV.unsafeRead rv 6; r7' <- MV.unsafeRead rv 7
                            rest cpu b fl r0' r1' r2' r3' r4' r5' r6' r7'
                    Branch CondAL offset False ->
                        let !targetPc = fromIntegral ((fromIntegral (curPc + 4) :: Int32) + offset) :: Word32
                            !targetOff = fromIntegral (targetPc .&. 0x01FFFFFE) :: Int
                        in if (targetPc `shiftR` 8) == (startPc `shiftR` 8) && k + 2 < maxInstrs
                            then build (k + 1) targetPc targetOff (accBaseCyc + c)
                            else exitInstr k curPc nextPc (accBaseCyc + c) inst
                    _ -> exitInstr k curPc nextPc (accBaseCyc + c) inst
        exitInstr !k !curPc !nextPc !totBase !inst =
            \cpu b !fl !r0 !r1 !r2 !r3 !r4 !r5 !r6 !r7 -> do
                flushLowRegs cpu r0 r1 r2 r3 r4 r5 r6 r7
                let !ps = pipeState cpu
                MV.unsafeWrite ps 0 curPc
                MV.unsafeWrite ps 2 1
                MV.unsafeWrite ps 3 1
                MV.unsafeWrite ps 4 nextPc
                ok <- executeInstruction cpu b curPc fl True inst
                if ok
                    then do
                        sW <- MV.unsafeRead (waitStates b) 8
                        pure (max 1 (totBase + sW * (k + 1) + 2))
                    else pure 0
        finalize !endPc !totBase !k =
            \cpu b _fl !r0 !r1 !r2 !r3 !r4 !r5 !r6 !r7 -> do
                flushLowRegs cpu r0 r1 r2 r3 r4 r5 r6 r7
                let !ps = pipeState cpu
                MV.unsafeWrite ps 0 (endPc - 2)
                MV.unsafeWrite ps 2 1
                MV.unsafeWrite ps 3 1
                MV.unsafeWrite ps 4 endPc
                setReg cpu 15 endPc
                sW <- MV.unsafeRead (waitStates b) 8
                pure (max 1 (totBase + sW * k + 2))
    in if maxInstrs <= 0
        then \cpu b fl -> stepSingleInstr cpu b startPc fl True 2 (fromIntegral (startPc `shiftR` 24))
        else let !entry = build 0 startPc baseOff 0
             in \cpu b fl -> do
                 let !rv = regs cpu
                 r0 <- MV.unsafeRead rv 0; r1 <- MV.unsafeRead rv 1; r2 <- MV.unsafeRead rv 2; r3 <- MV.unsafeRead rv 3
                 r4 <- MV.unsafeRead rv 4; r5 <- MV.unsafeRead rv 5; r6 <- MV.unsafeRead rv 6; r7 <- MV.unsafeRead rv 7
                 entry cpu b fl r0 r1 r2 r3 r4 r5 r6 r7
compileArmBlock :: Bus -> Word32 -> BlockFn
compileArmBlock bus !startPc =
    let !baseOff = fromIntegral (startPc .&. 0x01FFFFFC) :: Int
        !maxInstrs = min 12 ((0x100 - fromIntegral (startPc .&. 0xFF)) `shiftR` 2)
        build !k !curPc !off !accBaseCyc
            | k >= maxInstrs = finalize curPc accBaseCyc k
            | otherwise =
                let !w32 = rdRom32 (rom bus) off
                    !cond = decodeCondition (fromIntegral ((w32 `shiftR` 28) .&. 0xF))
                    !inst = decodeArm w32
                    !nextPc = curPc + 4
                    !nextOff = off + 4
                    !c = estimateInstructionCycles inst
                in case (cond, inst) of
                    (CondAL, Alu op rd lhs rhs setFlags) | rd /= 15 && not setFlags ->
                        let !rest = build (k + 1) nextPc nextOff (accBaseCyc + c)
                        in \cpu b fl -> do
                            executeAluFast cpu curPc fl False op rd lhs rhs
                            rest cpu b fl
                    (CondAL, LoadStore load w rn rd offOp pre add wb) | rd /= 15 ->
                        let !rest = build (k + 1) nextPc nextOff (accBaseCyc + c)
                        in \cpu b fl -> do
                            _ <- executeLoadStore cpu b curPc fl False load w rn rd offOp pre add wb
                            rest cpu b fl
                    _ ->
                        let !totBase = accBaseCyc + c
                        in \cpu b fl -> do
                            let !ps = pipeState cpu
                            MV.unsafeWrite ps 0 curPc
                            MV.unsafeWrite ps 2 1
                            MV.unsafeWrite ps 3 0
                            MV.unsafeWrite ps 4 nextPc
                            if checkCondition fl cond
                                then do
                                    ok <- executeInstruction cpu b curPc fl False inst
                                    if ok
                                        then do
                                            sW <- MV.unsafeRead (waitStates b) 8
                                            pure (max 1 (totBase + sW * 2 * (k + 1) + 2))
                                        else pure 0
                                else do
                                    setReg cpu 15 nextPc
                                    sW <- MV.unsafeRead (waitStates b) 8
                                    pure (max 1 (accBaseCyc + 1 + sW * 2 * (k + 1) + 2))
        finalize !endPc !totBase !k =
            \cpu b _fl -> do
                let !ps = pipeState cpu
                MV.unsafeWrite ps 0 (endPc - 4)
                MV.unsafeWrite ps 2 1
                MV.unsafeWrite ps 3 0
                MV.unsafeWrite ps 4 endPc
                setReg cpu 15 endPc
                sW <- MV.unsafeRead (waitStates b) 8
                pure (max 1 (totBase + sW * 2 * k + 2))
    in if maxInstrs <= 0
        then \cpu b fl -> stepSingleInstr cpu b startPc fl False 4 (fromIntegral (startPc `shiftR` 24))
        else build 0 startPc baseOff 0

{-# INLINE executeAluFast #-}
executeAluFast :: CPU -> Word32 -> Word32 -> Bool -> AluOp -> Int -> Operand -> Operand -> IO ()
executeAluFast cpu pc flags thumb op rd lhs rhs = do
    let regShiftPc = case rhs of
            RegisterShiftedRegister _ _ _ | not thumb -> pc + 4
            _ -> pc
    withOperand cpu regShiftPc thumb flags lhs $ \a _ ->
      withOperand cpu regShiftPc thumb flags rhs $ \b shiftCarry -> do
        let (# _, value, _ #) = evalAlu op a b shiftCarry flags
        setReg cpu rd value

stepSingleInstr :: CPU -> Bus -> Word32 -> Word32 -> Bool -> Word32 -> Int -> IO Int
stepSingleInstr cpu bus !pc !flags !isThumb !stepBytes !region = do
            let ps = pipeState cpu
            prevPc <- MV.unsafeRead ps 0
            pfSlotsW <- MV.unsafeRead ps 1
            let pfSlots = fromIntegral pfSlotsW :: Int
                isSeq = pc == prevPc + stepBytes
            MV.unsafeWrite ps 0 pc

            fetchWait <-
                if region >= 0x08 && region <= 0x0D
                    then do
                        let !rIdx = region .&. 7
                        nW   <- MV.unsafeRead (waitStates bus) rIdx
                        sW   <- MV.unsafeRead (waitStates bus) (rIdx + 8)
                        pfEn <- MV.unsafeRead (waitStates bus) 16
                        let !fw
                                | isSeq && pfEn == 1 && pfSlots > 0 =
                                    if isThumb || pfSlots >= 2 then 0 else sW
                                | isSeq = if isThumb then sW else sW * 2
                                | otherwise = nW + (if isThumb then 0 else sW)
                            !pfNext
                                | isSeq && pfEn == 1 && pfSlots > 0 =
                                    if isThumb then pfSlots - 1 else max 0 (pfSlots - 2)
                                | otherwise = 0
                        writeScalarInt (busScalars bus) 18 pfNext
                        writeScalarInt (busScalars bus) 19 sW
                        pure fw
                    else if region == 0x02
                        then do
                            writeScalarInt (busScalars bus) 18 0
                            writeScalarInt (busScalars bus) 19 1
                            pure (if isThumb then 2 else 5)
                        else do
                            writeScalarInt (busScalars bus) 18 0
                            writeScalarInt (busScalars bus) 19 1
                            pure 0

            pValW <- MV.unsafeRead ps 2
            pThmW <- MV.unsafeRead ps 3
            pAddr <- MV.unsafeRead ps 4
            let thumbW = if isThumb then 1 else 0 :: Word32
                !isPipeHit = pValW == 1 && pThmW == thumbW && pAddr == pc
                !refillExtra = if isPipeHit then 0 else 2
            (opcode, pipeOp2) <-
                if region >= 0x08 && region <= 0x0C && (pc .&. 0x01FFFF00) /= 0
                    then do
                        let !off0 = fromIntegral (pc .&. 0x01FFFFFF)
                            !off2 = fromIntegral ((pc + stepBytes * 2) .&. 0x01FFFFFF)
                            !op0  = if isThumb then fromIntegral (rdRom16 (rom bus) (off0 .&. complement 1)) else rdRom32 (rom bus) (off0 .&. complement 3)
                            !op2  = if isThumb then fromIntegral (rdRom16 (rom bus) (off2 .&. complement 1)) else rdRom32 (rom bus) (off2 .&. complement 3)
                        when (not isPipeHit) $ do
                            MV.unsafeWrite ps 2 1
                            MV.unsafeWrite ps 3 thumbW
                        MV.unsafeWrite ps 4 (pc + stepBytes)
                        pure (op0, op2)
                    else if isPipeHit
                        then do
                            op0 <- MV.unsafeRead ps 5
                            op1 <- MV.unsafeRead ps 6
                            op2 <- if isThumb then fromIntegral <$> read16 bus (pc + 4) else read32 bus (pc + 8)
                            MV.unsafeWrite ps 4 (pc + stepBytes)
                            MV.unsafeWrite ps 5 op1
                            MV.unsafeWrite ps 6 op2
                            pure (op0, op2)
                        else do
                            op0 <- if isThumb then fromIntegral <$> read16 bus pc else read32 bus pc
                            op1 <- if isThumb then fromIntegral <$> read16 bus (pc + stepBytes) else read32 bus (pc + stepBytes)
                            op2 <- if isThumb then fromIntegral <$> read16 bus (pc + stepBytes * 2) else read32 bus (pc + stepBytes * 2)
                            MV.unsafeWrite ps 2 1
                            MV.unsafeWrite ps 3 thumbW
                            MV.unsafeWrite ps 4 (pc + stepBytes)
                            MV.unsafeWrite ps 5 op1
                            MV.unsafeWrite ps 6 op2
                            pure (op0, op2)

            if isThumb
                then do
                    let op16 = fromIntegral opcode :: Word16
                        p16  = fromIntegral pipeOp2 :: Word16
                        op32 = (fromIntegral p16 .|. (fromIntegral p16 `shiftL` 16)) :: Word32
                    writeScalarW64 (busScalars bus) 20 . fromIntegral $ op32
                    instruction <-
                        if region >= 0x08 && region <= 0x0D
                            then do
                                let !slot = fromIntegral ((pc `shiftR` 1) .&. 0x3FFF) :: Int
                                tag <- MV.unsafeRead (thumbCacheTag cpu) slot
                                if tag == pc
                                    then BV.unsafeRead (thumbCacheVal cpu) slot
                                    else do
                                        let !inst = decodeThumb op16
                                        MV.unsafeWrite (thumbCacheTag cpu) slot pc
                                        BV.unsafeWrite (thumbCacheVal cpu) slot inst
                                        pure inst
                            else pure (decodeThumb op16)
                    ok <- executeInstruction cpu bus pc flags True instruction
                    if ok
                        then do
                            tot <- finishStepCycles bus ps region fetchWait (estimateInstructionCycles instruction + refillExtra)
                            pure (max 1 tot)
                        else pure 0
                else do
                    writeScalarW64 (busScalars bus) 20 . fromIntegral $ pipeOp2
                    let condition =
                            decodeCondition
                                (fromIntegral ((opcode `shiftR` 28) .&. 0xF))
                    if checkCondition flags condition
                        then do
                            instruction <-
                                if region >= 0x08 && region <= 0x0D
                                    then do
                                        let !slot = fromIntegral ((pc `shiftR` 2) .&. 0x3FFF) :: Int
                                        tag <- MV.unsafeRead (armCacheTag cpu) slot
                                        if tag == pc
                                            then BV.unsafeRead (armCacheVal cpu) slot
                                            else do
                                                let !inst = decodeArm opcode
                                                MV.unsafeWrite (armCacheTag cpu) slot pc
                                                BV.unsafeWrite (armCacheVal cpu) slot inst
                                                pure inst
                                    else pure (decodeArm opcode)
                            ok <- executeInstruction cpu bus pc flags False instruction
                            if ok
                                then do
                                    tot <- finishStepCycles bus ps region fetchWait (estimateInstructionCycles instruction + refillExtra)
                                    pure (max 1 tot)
                                else pure 0
                        else do
                            setReg cpu 15 (pc + 4)
                            tot <- finishStepCycles bus ps region fetchWait (1 + refillExtra)
                            pure (max 1 tot)

estimateInstructionCycles :: Instruction -> Int
estimateInstructionCycles instruction =
    case instruction of
        Alu _ _ _ _ _ -> 1

        LoadStore load _ _ _ _ _ _ _ ->
            if load then 3 else 2

        BlockTransfer load _ mask _ _ _ ->
            1 + popCount mask
                + if load then 1 else 0

        Branch _ _ _ -> 3
        BranchExchange _ -> 3

        Multiply _ _ _ _ _ _ _ -> 2
        MultiplyLong _ _ _ _ _ _ _ -> 3

        MRS _ _ -> 1
        MSR _ _ _ -> 1
        SWI _ -> 3

        BLHigh _ -> 3
        BLLow _ -> 3

        AddSP _ _ -> 1
        AddPCSP _ _ _ -> 1

        Swap _ _ _ _ -> 4

        Unknown _ -> 0


{-# INLINE withOperand #-}
withOperand
    :: CPU
    -> Word32
    -> Bool
    -> Word32
    -> Operand
    -> (Word32 -> Bool -> IO a)
    -> IO a
withOperand cpu pc thumb flags operand k =
    case operand of
        Immediate value carry ->
            k value (maybe (testBit flags 29) id carry)

        Register idx -> do
            value <- readRegPipeline cpu pc thumb idx
            k value (testBit flags 29)

        ShiftedRegister rm stype amount -> do
            value <- readRegPipeline cpu pc thumb rm
            let (# v, c #) = barrelShiftImm stype value amount (testBit flags 29)
            k v c

        RegisterShiftedRegister rm stype rs -> do
            value <- readRegPipeline cpu pc thumb rm
            shiftReg <- getReg cpu rs
            let amount = fromIntegral (shiftReg .&. 0xFF) :: Int
                oldC = testBit flags 29
                (# v, c #) = shiftRegister value stype amount oldC
            k v c

shiftRegister :: Word32 -> ShiftType -> Int -> Bool -> (# Word32, Bool #)
shiftRegister value stype amount oldC
    | amount == 0 = (# value, oldC #)
    | otherwise =
        case stype of
            ShiftLSL
                | amount < 32 ->
                    (# value `shiftL` amount, testBit value (32 - amount) #)
                | amount == 32 -> (# 0, testBit value 0 #)
                | otherwise -> (# 0, False #)

            ShiftLSR
                | amount < 32 ->
                    (# value `shiftR` amount, testBit value (amount - 1) #)
                | amount == 32 -> (# 0, testBit value 31 #)
                | otherwise -> (# 0, False #)

            ShiftASR
                | amount < 32 ->
                    (# fromIntegral ((fromIntegral value :: Int32) `shiftR` amount), testBit value (amount - 1) #)
                | otherwise ->
                    let sign = testBit value 31
                    in (# if sign then 0xFFFFFFFF else 0, sign #)

            ShiftROR ->
                let effective = amount .&. 31
                    result = value `rotateR` effective
                in (# result, testBit result 31 #)

{-# INLINE executeInstruction #-}
executeInstruction :: CPU -> Bus -> Word32 -> Word32 -> Bool -> Instruction -> IO Bool
executeInstruction cpu bus pc flags thumb instruction =
    case instruction of
        Alu op rd lhs rhs setFlags ->
            executeAlu cpu bus pc flags thumb op rd lhs rhs setFlags

        LoadStore load transferWidth baseReg dest offsetOperand pre add wb ->
            executeLoadStore cpu bus pc flags thumb
                load transferWidth baseReg dest offsetOperand pre add wb

        BlockTransfer load base mask mode wb sBit ->
            executeBlockTransfer cpu bus pc thumb load base mask mode wb sBit

        Branch condition offset link -> do
            if checkCondition flags condition
                then do
                    when link $
                        setReg cpu 14 (pc + if thumb then 2 else 4)
                    let pipeline = pc + if thumb then 4 else 8
                        target = fromIntegral
                            ((fromIntegral pipeline :: Int32) + offset)
                    setReg cpu 15
                        (if thumb then target .&. complement 1
                                  else target .&. complement 3)
                else
                    setReg cpu 15 (pc + if thumb then 2 else 4)
            pure True

        BranchExchange rm -> do
            target <- readRegPipeline cpu pc thumb rm
            if testBit target 0
                then do
                    writeCPSR cpu (setBit flags 5)
                    setReg cpu 15 (target .&. complement 1)
                else do
                    writeCPSR cpu (clearBit flags 5)
                    setReg cpu 15 (target .&. complement 3)
            pure True

        Multiply _signed accumulate setFlags rd rn rs rm -> do
            a <- getReg cpu rm
            b <- getReg cpu rs
            acc <- if accumulate then getReg cpu rn else pure 0
            let result = a * b + acc
            setReg cpu rd result
            when setFlags $ do
                let next =
                        (flags .&. complement 0xC0000000)
                        .|. (if testBit result 31 then 0x80000000 else 0)
                        .|. (if result == 0 then 0x40000000 else 0)
                writeCPSR cpu next
            setReg cpu 15 (pc + if thumb then 2 else 4)
            pure True

        MultiplyLong signed accumulate setFlags rdHi rdLo rs rm -> do
            a <- getReg cpu rm
            b <- getReg cpu rs
            oldHi <- getReg cpu rdHi
            oldLo <- getReg cpu rdLo

            let !productValue :: Word64
                    | signed =
                        let !sa = fromIntegral (fromIntegral a :: Int32) :: Int64
                            !sb = fromIntegral (fromIntegral b :: Int32) :: Int64
                        in fromIntegral (sa * sb)
                    | otherwise = (fromIntegral a :: Word64) * (fromIntegral b :: Word64)
                !oldValue = ((fromIntegral oldHi :: Word64) `shiftL` 32) .|. (fromIntegral oldLo :: Word64)
                !result64 = if accumulate then productValue + oldValue else productValue
                !lo = fromIntegral (result64 .&. 0xFFFFFFFF) :: Word32
                !hi = fromIntegral (result64 `shiftR` 32) :: Word32

            setReg cpu rdLo lo
            setReg cpu rdHi hi
            when setFlags $ do
                let next =
                        (flags .&. complement 0xC0000000)
                        .|. (if testBit hi 31 then 0x80000000 else 0)
                        .|. (if hi == 0 && lo == 0 then 0x40000000 else 0)
                writeCPSR cpu next
            setReg cpu 15 (pc + if thumb then 2 else 4)
            pure True

        MRS useSPSR rd -> do
            let idx = bankIndex (parseMode flags)
            value <-
                if useSPSR && idx /= 0
                    then MV.unsafeRead (spsr cpu) idx
                    else pure flags
            setReg cpu rd value
            setReg cpu 15 (pc + 4)
            pure True

        MSR useSPSR mask srcOp -> do
            value <- case srcOp of
                Immediate v _ -> pure v
                Register rm   -> getReg cpu rm
                _             -> pure 0
            let mode    = parseMode flags
                idx     = bankIndex mode
                effMask = if mode == ModeUser then mask .&. 0xF0000000 else mask
            if useSPSR && idx /= 0
                then do
                    old <- MV.unsafeRead (spsr cpu) idx
                    MV.unsafeWrite (spsr cpu) idx
                        ((old .&. complement effMask) .|. (value .&. effMask))
                else
                    writeCPSR cpu
                        ((flags .&. complement effMask) .|. (value .&. effMask))
            setReg cpu 15 (pc + 4)
            pure True

        SWI raw -> do
            let num =
                    if thumb
                        then fromIntegral (raw .&. 0xFF)
                        else fromIntegral ((raw `shiftR` 16) .&. 0xFF)
            writeIORef (lastBiosWord bus) 0xE3A02004
            executeSwi cpu bus pc (if thumb then 2 else 4) num
            pure True

        BLHigh upper -> do
            let base =
                    fromIntegral
                        ((fromIntegral (pc + 4) :: Int32) + upper)
            setReg cpu 14 base
            setReg cpu 15 (pc + 2)
            pure True

        BLLow lower -> do
            lr <- getReg cpu 14
            let target = lr + lower
            setReg cpu 14 ((pc + 2) .|. 1)
            setReg cpu 15 (target .&. complement 1)
            pure True

        AddSP isSub amount -> do
            sp <- getReg cpu 13
            setReg cpu 13
                (if isSub then sp - amount else sp + amount)
            setReg cpu 15 (pc + 2)
            pure True

        AddPCSP useSp rd amount -> do
            base <-
                if useSp
                    then getReg cpu 13
                    else pure ((pc + 4) .&. complement 3)
            setReg cpu rd (base + amount)
            setReg cpu 15 (pc + 2)
            pure True

        Swap isByte rn rd rm -> do
            addr <- readRegPipeline cpu pc thumb rn
            src  <- readRegPipeline cpu pc thumb rm
            if isByte
                then do
                    old <- fromIntegral <$> read8 bus addr
                    write8 bus addr (fromIntegral src)
                    setReg cpu rd old
                else do
                    raw <- read32 bus addr
                    let rot = fromIntegral (addr .&. 3) * 8
                    write32 bus addr src
                    setReg cpu rd (raw `rotateR` rot)
            setReg cpu 15 (pc + 4)
            pure True

        Unknown word -> do
            putStrLn
                ( (if thumb then "Unimplemented THUMB at 0x"
                            else "Unimplemented ARM at 0x")
                  <> showHexWord pc <> ": 0x" <> showHexWord word
                )
            pure False

{-# INLINE executeAlu #-}
executeAlu
    :: CPU -> Bus -> Word32 -> Word32 -> Bool
    -> AluOp -> Int -> Operand -> Operand -> Bool
    -> IO Bool
executeAlu cpu bus pc flags thumb op rd lhs rhs setFlags = do
    let regShiftPc = case rhs of
            RegisterShiftedRegister _ _ _ | not thumb -> pc + 4
            _ -> pc
    withOperand cpu regShiftPc thumb flags lhs $ \a _ ->
      withOperand cpu regShiftPc thumb flags rhs $ \b shiftCarry -> do
        let (# hasRes, value, nextFlags #) = evalAlu op a b shiftCarry flags

        if not hasRes
            then do
                when setFlags $
                    if rd == 15 && not thumb
                        then do
                            let idx = bankIndex (parseMode flags)
                            restored <- if idx /= 0
                                then MV.unsafeRead (spsr cpu) idx
                                else pure nextFlags
                            writeCPSR cpu restored
                        else writeCPSR cpu nextFlags
                setReg cpu 15 (pc + if thumb then 2 else 4)
            else if
            
                | rd == 15 -> do
                    newThumb <- if setFlags && not thumb
                        then do
                            when (pc < 0x4000) $
                                writeIORef (lastBiosWord bus) 0xE55EC002
                            let idx = bankIndex (parseMode flags)
                            restored <- if idx /= 0
                                then MV.unsafeRead (spsr cpu) idx
                                else pure nextFlags
                            writeCPSR cpu restored
                            pure (testBit restored 5)
                        else pure thumb

                    setReg cpu 15
                        (if newThumb then value .&. complement 1
                                     else value .&. complement 3)

                | otherwise -> do
                    setReg cpu rd value
                    when setFlags (writeCPSR cpu nextFlags)
                    setReg cpu 15 (pc + if thumb then 2 else 4)

        pure True

{-# INLINE executeLoadStore #-}
executeLoadStore
    :: CPU -> Bus -> Word32 -> Word32 -> Bool
    -> Bool -> Width -> Int -> Int -> Operand -> Bool -> Bool -> Bool
    -> IO Bool
executeLoadStore cpu bus pc flags thumb load transferWidth baseReg dest
        offsetOperand preIndex addOffset writeBack = do
    base0 <- readRegPipeline cpu pc thumb baseReg
    let base =
            if thumb && baseReg == 15
                then base0 .&. complement 3
                else base0
    withOperand cpu pc thumb flags offsetOperand $ \offsetValue _ -> do
      let indexed =
              if addOffset then base + offsetValue
                           else base - offsetValue
          address = if preIndex then indexed else base
          shouldWriteBack = not preIndex || writeBack

      if load
          then do
              value <- case transferWidth of
                  Byte ->
                      fromIntegral <$> read8 bus address

                  Halfword -> do
                      raw <- fromIntegral <$> read16 bus address :: IO Word32
                      pure (if testBit address 0 then raw `rotateR` 8 else raw)

                  Word -> do
                      raw <- read32 bus address
                      pure (raw `rotateR` (fromIntegral (address .&. 3) * 8))

                  SignedByte -> do
                      raw <- read8 bus address
                      pure (fromIntegral (fromIntegral (fromIntegral raw :: Int8) :: Int32))

                  SignedHalfword ->
                      if testBit address 0
                          then do
                              raw <- read8 bus address
                              pure (fromIntegral (fromIntegral (fromIntegral raw :: Int8) :: Int32))
                          else do
                              raw <- read16 bus address
                              pure (fromIntegral (fromIntegral (fromIntegral raw :: Int16) :: Int32))

              if dest == 15
                  then setReg cpu 15
                      (if thumb then value .&. complement 1
                                else value .&. complement 3)
                  else setReg cpu dest value

          else do
              value <- readRegStore cpu pc dest
              case transferWidth of
                  Byte -> write8 bus address (fromIntegral value)
                  Halfword -> write16 bus address (fromIntegral value)
                  Word -> write32 bus address value
                  SignedByte -> write8 bus address (fromIntegral value)
                  SignedHalfword -> write16 bus address (fromIntegral value)

      when (shouldWriteBack && not (load && dest == baseReg)) $
          setReg cpu baseReg indexed

      dataWs <- memoryAccessCycles bus address False
      let !busPenalty = if transferWidth == Word && ((address `shiftR` 24) == 0x02 || (address `shiftR` 24) >= 0x08)
                        then dataWs * 2
                        else dataWs
      curStall <- readScalarInt (busScalars bus) 11
      writeScalarInt (busScalars bus) 11 (curStall + max 0 (busPenalty - 1))

      unless (load && dest == 15) $
          setReg cpu 15 (pc + if thumb then 2 else 4)
      pure True

{-# INLINE executeBlockTransfer #-}
executeBlockTransfer
    :: CPU -> Bus -> Word32 -> Bool
    -> Bool -> Int -> Word16 -> AddressMode -> Bool -> Bool
    -> IO Bool
executeBlockTransfer cpu bus pc thumb load baseReg regList mode writeBack sBit = do
    flags <- MV.unsafeRead (cpsr cpu) 0
    let curMode     = parseMode flags
        hasPc       = testBit regList 15
        useUserBank = sBit && not (load && hasPc)
        restoreSpsr = sBit && load && hasPc

        readUserBanked r
            | r >= 8 && r <= 12 && curMode == ModeFIQ = MV.unsafeRead (bankUsr cpu) (r - 8)
            | r == 13 && curMode /= ModeUser && curMode /= ModeSYS = MV.unsafeRead (bankUsr cpu) 5
            | r == 14 && curMode /= ModeUser && curMode /= ModeSYS = MV.unsafeRead (bankUsr cpu) 6
            | otherwise = readRegStore cpu pc r

        writeUserBanked r val
            | r >= 8 && r <= 12 && curMode == ModeFIQ = MV.unsafeWrite (bankUsr cpu) (r - 8) val
            | r == 13 && curMode /= ModeUser && curMode /= ModeSYS = MV.unsafeWrite (bankUsr cpu) 5 val
            | r == 14 && curMode /= ModeUser && curMode /= ModeSYS = MV.unsafeWrite (bankUsr cpu) 6 val
            | otherwise = setReg cpu r val

    base <- getReg cpu baseReg
    let isEmpty   = regList == 0
        effMask   = if isEmpty then 0x8000 else regList
        count     = fromIntegral (popCount effMask) :: Word32
        totalSize = if isEmpty then 0x40 else count * 4
        startAddress =
            case mode of
                IncrementAfter  -> base
                IncrementBefore -> base + 4
                DecrementAfter  -> base - totalSize + 4
                DecrementBefore -> base - totalSize
        finalBase =
            case mode of
                IncrementAfter  -> base + totalSize
                IncrementBefore -> base + totalSize
                DecrementAfter  -> base - totalSize
                DecrementBefore -> base - totalSize

        firstReg = countTrailingZeros effMask
        transfer !_ 0 = pure ()
        transfer !address !remMask = do
            let !reg = countTrailingZeros remMask
            if load
                then do
                    value <- read32 bus address
                    if reg == 15
                        then do
                            nextThumb <- if restoreSpsr && not thumb
                                then do
                                    let idx = bankIndex curMode
                                    restored <- if idx /= 0
                                        then MV.unsafeRead (spsr cpu) idx
                                        else pure flags
                                    writeCPSR cpu restored
                                    pure (testBit restored 5)
                                else pure thumb
                            setReg cpu 15
                                (if nextThumb then value .&. complement 1
                                              else value .&. complement 3)
                        else if useUserBank
                            then writeUserBanked reg value
                            else setReg cpu reg value
                else do
                    value <- if reg == baseReg && writeBack && reg /= firstReg
                             then pure finalBase
                             else if useUserBank
                                then readUserBanked reg
                                else readRegStore cpu pc reg
                    write32 bus address value
            transfer (address + 4) (remMask .&. (remMask - 1))

    transfer startAddress effMask

    when (writeBack && not (load && testBit effMask baseReg)) $
        setReg cpu baseReg finalBase

    when (count > 0) $ do
        wsN <- memoryAccessCycles bus startAddress False
        wsS <- memoryAccessCycles bus startAddress True
        let !wideMult = if (startAddress `shiftR` 24) == 0x02 || (startAddress `shiftR` 24) >= 0x08 then 2 else 1
            !extraWs  = max 0 ((wsN * wideMult - 1) + (fromIntegral count - 1) * (wsS * wideMult - 1))
        curStall <- readScalarInt (busScalars bus) 11
        writeScalarInt (busScalars bus) 11 (curStall + extraWs)

    if load && testBit effMask 15
        then pure ()
        else setReg cpu 15 (pc + if thumb then 2 else 4)

    pure True

showHexWord :: Word32 -> String
showHexWord 0 = "0"
showHexWord value = reverse (go value)
  where
    go 0 = ""
    go n =
        let digit = fromIntegral (n .&. 0xF)
            char =
                if digit < 10
                    then toEnum (fromEnum '0' + digit)
                    else toEnum (fromEnum 'a' + digit - 10)
        in char : go (n `shiftR` 4)

{-# NOINLINE executeSwi #-}
executeSwi :: CPU -> Bus -> Word32 -> Word32 -> Word8 -> IO ()
executeSwi cpu bus pc instrLen num = do
    let nextPc = pc + instrLen
    case num of
        -- SoftReset
        0x00 -> do
            bootFlag <- read8 bus 0x03007FFA
            MV.set (MV.slice 0x7E00 0x200 (iwram bus)) 0
            writeCPSR cpu 0x0000001F
            forM_ [0..12] $ \r -> setReg cpu r 0
            setReg cpu 13 0x03007F00
            setReg cpu 14 0
            MV.unsafeWrite (bankUsr cpu) 5 0x03007F00
            MV.unsafeWrite (bankUsr cpu) 6 0
            MV.unsafeWrite (bankIrq cpu) 0 0x03007FA0
            MV.unsafeWrite (bankIrq cpu) 1 0
            MV.unsafeWrite (bankSvc cpu) 0 0x03007FE0
            MV.unsafeWrite (bankSvc cpu) 1 0
            setReg cpu 15 (if bootFlag /= 0 then 0x02000000 else 0x08000000)

        -- RegisterRamReset
        0x01 -> do
            flags <- getReg cpu 0
            resetRam bus (fromIntegral flags)
            setReg cpu 15 nextPc

        -- Halt
        0x02 -> do
            writeIORef (halted bus) True >> writeScalarInt (busScalars bus) 27 1
            setReg cpu 15 nextPc

        -- IntrWait
        0x04 -> do
            discard <- getReg cpu 0
            mask <- fromIntegral <$> getReg cpu 1 :: IO Word16
            when (discard /= 0) $ do
                biosIf <- read16 bus 0x03007FF8
                write16 bus 0x03007FF8 (biosIf .&. complement mask)
                setReg cpu 0 0
            curBiosIf <- read16 bus 0x03007FF8
            if (curBiosIf .&. mask) /= 0
                then do
                    write16 bus 0x03007FF8 (curBiosIf .&. complement mask)
                    setReg cpu 15 nextPc
                else do
                    flags <- MV.unsafeRead (cpsr cpu) 0
                    writeCPSR cpu (clearBit flags 7)
                    write16 bus 0x04000208 1
                    writeIORef (halted bus) True >> writeScalarInt (busScalars bus) 27 1

        -- VBlankIntrWait
        0x05 -> do
            curBiosIf <- read16 bus 0x03007FF8
            if testBit curBiosIf 0
                then do
                    write16 bus 0x03007FF8 (clearBit curBiosIf 0)
                    setReg cpu 15 nextPc
                else do
                    flags <- MV.unsafeRead (cpsr cpu) 0
                    writeCPSR cpu (clearBit flags 7)
                    write16 bus 0x04000208 1
                    writeIORef (halted bus) True >> writeScalarInt (busScalars bus) 27 1

        -- Div
        0x06 -> do
            numerator <- fromIntegral <$> getReg cpu 0 :: IO Int32
            denominator <- fromIntegral <$> getReg cpu 1 :: IO Int32
            if denominator /= 0
                then do
                    let quotient = numerator `quot` denominator
                        remainder = numerator `rem` denominator
                    setReg cpu 0 (fromIntegral quotient)
                    setReg cpu 1 (fromIntegral remainder)
                    setReg cpu 3 (fromIntegral (abs quotient))
                else pure ()
            setReg cpu 15 nextPc

        -- DivArm
        0x07 -> do
            denominator <- fromIntegral <$> getReg cpu 0 :: IO Int32
            numerator <- fromIntegral <$> getReg cpu 1 :: IO Int32
            if denominator /= 0
                then do
                    let quotient = numerator `quot` denominator
                        remainder = numerator `rem` denominator
                    setReg cpu 0 (fromIntegral quotient)
                    setReg cpu 1 (fromIntegral remainder)
                    setReg cpu 3 (fromIntegral (abs quotient))
                else pure ()
            setReg cpu 15 nextPc

        -- Sqrt
        0x08 -> do
            value <- getReg cpu 0
            let root = floor (sqrt (fromIntegral value :: Double)) :: Word32
            setReg cpu 0 root
            setReg cpu 15 nextPc

        -- CpuSet
        0x0B -> do
            src <- getReg cpu 0
            dst <- getReg cpu 1
            ctrl <- getReg cpu 2
            let count = ctrl .&. 0x1FFFFF
                fixedSrc = testBit ctrl 24
                is32Bit = testBit ctrl 26
                step = if is32Bit then 4 else 2
            when (count > 0) $
                forM_ [0 .. count - 1] $ \i -> do
                    let srcAddress = if fixedSrc then src else src + i * step
                        dstAddress = dst + i * step
                    if is32Bit
                        then read32 bus srcAddress >>= write32 bus dstAddress
                        else read16 bus srcAddress >>= write16 bus dstAddress
            setReg cpu 15 nextPc

        -- CpuFastSet
        0x0C -> do
            src <- getReg cpu 0
            dst <- getReg cpu 1
            ctrl <- getReg cpu 2
            let count = (ctrl .&. 0x1FFFFF) .&. complement 7
                fixedSrc = testBit ctrl 24
                sReg = src `shiftR` 24
                dReg = dst `shiftR` 24
                sAligned = (src .&. 3) == 0
                dAligned = (dst .&. 3) == 0
            when (count > 0) $
                if not fixedSrc && sAligned && dAligned && sReg >= 0x08 && sReg <= 0x0C && (dReg == 0x02 || dReg == 0x03 || dReg == 0x06)
                    then do
                        let !sOff0 = fromIntegral (src .&. 0x01FFFFFF) :: Int
                            !dOff0 = fromIntegral (if dReg == 0x06 then (let o = dst .&. 0x1FFFF in if o >= 0x18000 then o - 0x8000 else o) else dst .&. (if dReg == 0x02 then 0x3FFFF else 0x7FFF)) :: Int
                            !dstVec = if dReg == 0x02 then ewram bus else if dReg == 0x03 then iwram bus else vram bus
                            !dstMask = if dReg == 0x02 then 0x3FFFC else if dReg == 0x03 then 0x7FFC else 0x17FFC
                            fastRomLoop !i
                                | i >= fromIntegral count = pure ()
                                | otherwise = do
                                    let !v = rdRom32 (rom bus) (sOff0 + i * 4)
                                    wrByteArr32 dstVec ((dOff0 + i * 4) .&. dstMask) v
                                    fastRomLoop (i + 1)
                        fastRomLoop 0
                        when (dReg == 0x03) $ do
                            g <- readScalarW64 (busScalars bus) 47
                            writeScalarW64 (busScalars bus) 47 (g + 1)
                        when (dReg == 0x06) $ do
                            g <- readScalarW64 (busScalars bus) 15
                            writeScalarW64 (busScalars bus) 15 (g + 1)
                    else
                        forM_ [0 .. count - 1] $ \i -> do
                            let srcAddress = if fixedSrc then src else src + i * 4
                                dstAddress = dst + i * 4
                            read32 bus srcAddress >>= write32 bus dstAddress
            setReg cpu 15 nextPc

        -- BgAffineSet
        0x0E -> do
            src <- getReg cpu 0
            dst <- getReg cpu 1
            count <- getReg cpu 2
            when (count > 0) $
                forM_ [0 .. count - 1] $ \i -> do
                    let s = src + i * 20
                        d = dst + i * 16
                    origX <- fromIntegral <$> read32 bus s :: IO Int32
                    origY <- fromIntegral <$> read32 bus (s + 4) :: IO Int32
                    dispX <- fromIntegral <$> read16 bus (s + 8) :: IO Int16
                    dispY <- fromIntegral <$> read16 bus (s + 10) :: IO Int16
                    sxRaw <- fromIntegral <$> read16 bus (s + 12) :: IO Int16
                    syRaw <- fromIntegral <$> read16 bus (s + 14) :: IO Int16
                    theta <- read16 bus (s + 16)
                    let sx = fromIntegral sxRaw / 256.0 :: Double
                        sy = fromIntegral syRaw / 256.0 :: Double
                        radians = (fromIntegral theta / 65536.0) * 2.0 * pi
                        pa = round (sx * cos radians * 256.0) :: Int16
                        pb = round (negate sx * sin radians * 256.0) :: Int16
                        pcValue = round (sy * sin radians * 256.0) :: Int16
                        pd = round (sy * cos radians * 256.0) :: Int16
                        dx = fromIntegral dispX :: Int32
                        dy = fromIntegral dispY :: Int32
                        startX = origX - (fromIntegral pa * dx + fromIntegral pb * dy)
                        startY = origY - (fromIntegral pcValue * dx + fromIntegral pd * dy)
                    write16 bus d (fromIntegral pa)
                    write16 bus (d + 2) (fromIntegral pb)
                    write16 bus (d + 4) (fromIntegral pcValue)
                    write16 bus (d + 6) (fromIntegral pd)
                    write32 bus (d + 8) (fromIntegral startX)
                    write32 bus (d + 12) (fromIntegral startY)
            setReg cpu 15 nextPc

        -- ObjAffineSet
        0x0F -> do
            src <- getReg cpu 0
            dst <- getReg cpu 1
            count <- getReg cpu 2
            stride <- getReg cpu 3
            when (count > 0) $
                forM_ [0 .. count - 1] $ \i -> do
                    let s = src + i * 8
                        d = dst + i * stride * 4
                    sxRaw <- fromIntegral <$> read16 bus s :: IO Int16
                    syRaw <- fromIntegral <$> read16 bus (s + 2) :: IO Int16
                    theta <- read16 bus (s + 4)
                    let sx = fromIntegral sxRaw / 256.0 :: Double
                        sy = fromIntegral syRaw / 256.0 :: Double
                        radians = (fromIntegral theta / 65536.0) * 2.0 * pi
                        pa = round (sx * cos radians * 256.0) :: Int16
                        pb = round (negate sx * sin radians * 256.0) :: Int16
                        pcValue = round (sy * sin radians * 256.0) :: Int16
                        pd = round (sy * cos radians * 256.0) :: Int16
                    write16 bus d (fromIntegral pa)
                    write16 bus (d + stride) (fromIntegral pb)
                    write16 bus (d + stride * 2) (fromIntegral pcValue)
                    write16 bus (d + stride * 3) (fromIntegral pd)
            setReg cpu 15 nextPc

        -- SoundBias
        0x19 -> do
            level <- getReg cpu 0
            let target = if level == 0 then 0x0000 else 0x0200 :: Word16
            write16 bus 0x04000088 target
            setReg cpu 15 nextPc

        -- ArcTan (0x09) & ArcTan2 (0x0A)
        0x09 -> do
            tanVal <- fromIntegral <$> getReg cpu 0 :: IO Int16
            let rad = atan (fromIntegral tanVal / 16384.0 :: Double)
                res = round ((rad / (2.0 * pi)) * 65536.0) :: Int16
            setReg cpu 0 (fromIntegral res)
            setReg cpu 15 nextPc

        0x0A -> do
            xVal <- fromIntegral <$> getReg cpu 0 :: IO Int16
            yVal <- fromIntegral <$> getReg cpu 1 :: IO Int16
            let rad = atan2 (fromIntegral yVal :: Double) (fromIntegral xVal :: Double)
                res = round ((rad / (2.0 * pi)) * 65536.0) :: Word16
            setReg cpu 0 (fromIntegral res)
            setReg cpu 15 nextPc

        -- MidiKey2Freq
        0x1F -> do
            waveAddr <- getReg cpu 0
            mk       <- getReg cpu 1
            fp       <- getReg cpu 2
            freq     <- read32 bus (waveAddr + 4)
            let semitones = ((fromIntegral mk - 180.0) + (fromIntegral fp / 256.0)) / 12.0 :: Double
                scaled    = (fromIntegral freq :: Double) * (2.0 ** semitones)
            setReg cpu 0 (truncate scaled :: Word32)
            setReg cpu 15 nextPc

        -- Stop (low power mode; wakes on Keypad/GamePak/Serial IRQ)
        0x03 -> do
            writeIORef (halted bus) True >> writeScalarInt (busScalars bus) 27 1
            setReg cpu 15 nextPc

        -- GetBiosChecksum
        0x0D -> do
            setReg cpu 0 0xBAAE187F
            setReg cpu 15 nextPc

        -- SoundDriverInit (0x1A) / SoundDriverMode (0x1B) / SoundDriverMain (0x1C) / SoundDriverVSync (0x1D) / SoundChannelClear (0x1E)
        0x1A -> do
            sa <- getReg cpu 0
            hleSoundDriverInit bus sa
            setReg cpu 15 nextPc

        0x1B -> do
            mode <- getReg cpu 0
            hleSoundDriverMode bus mode
            setReg cpu 15 nextPc

        0x1C -> do
            hleSoundDriverMain bus
            setReg cpu 15 nextPc

        0x1D -> do
            hleSoundDriverVSync bus
            setReg cpu 15 nextPc

        0x1E -> do
            hleSoundChannelClear bus
            setReg cpu 15 nextPc

        -- SoundWhatever0..5 (0x20..0x24)
        0x20 -> setReg cpu 15 nextPc
        0x21 -> setReg cpu 15 nextPc
        0x22 -> setReg cpu 15 nextPc
        0x23 -> setReg cpu 15 nextPc
        0x24 -> setReg cpu 15 nextPc

        -- MultiBoot (returns 1 = failure/no slave connected)
        0x25 -> do
            setReg cpu 0 1
            setReg cpu 15 nextPc

        -- HardReset
        0x26 -> do
            resetRam bus 0x1F
            writeCPSR cpu 0x0000001F
            setReg cpu 13 0x03007F00
            setReg cpu 14 0
            setReg cpu 15 0x08000000

        -- CustomHalt (writes r2 to HALTCNT 0x04000301)
        0x27 -> do
            val <- fromIntegral <$> getReg cpu 2 :: IO Word8
            write8 bus 0x04000301 val
            setReg cpu 15 nextPc

        -- SoundDriverVSyncOff (0x28) / SoundDriverVSyncOn (0x29) / SoundGetJumpList (0x2A)
        0x28 -> do
            hleSoundDriverVSyncOff bus
            setReg cpu 15 nextPc
        0x29 -> do
            hleSoundDriverVSyncOn bus
            setReg cpu 15 nextPc
        0x2A -> do
            dst <- getReg cpu 0
            when (dst /= 0) $
                forM_ [0 .. 35 :: Word32] $ \i ->
                    write32 bus (dst + i * 4) (0x00000100 + i * 8)
            setReg cpu 15 nextPc

        -- BitUnPack
        0x10 -> do
            src  <- getReg cpu 0
            dst  <- getReg cpu 1
            info <- getReg cpu 2
            srcLen   <- fromIntegral <$> read16 bus info :: IO Word32
            srcWidth <- fromIntegral <$> read8 bus (info + 2) :: IO Int
            dstWidth <- fromIntegral <$> read8 bus (info + 3) :: IO Int
            dataOffRaw <- read32 bus (info + 4)
            let dataOffset = dataOffRaw .&. 0x7FFFFFFF
                zeroFlag   = testBit dataOffRaw 31
                srcMask    = (1 `shiftL` srcWidth) - 1 :: Word32
                go sOff dAddr outWord outBits
                    | sOff >= srcLen = do
                        when (outBits > 0) $
                            write32 bus dAddr outWord
                    | otherwise = do
                        b <- fromIntegral <$> read8 bus (src + sOff) :: IO Word32
                        let stepBits bitPos dA wA oB
                                | bitPos >= 8 = go (sOff + 1) dA wA oB
                                | otherwise = do
                                    let unit = (b `shiftR` bitPos) .&. srcMask
                                        val  = if unit == 0 && not zeroFlag
                                               then 0
                                               else unit + dataOffset
                                        wA'  = wA .|. (val `shiftL` oB)
                                        oB'  = oB + dstWidth
                                    if oB' >= 32
                                        then do
                                            write32 bus dA wA'
                                            stepBits (bitPos + srcWidth) (dA + 4) 0 0
                                        else stepBits (bitPos + srcWidth) dA wA' oB'
                        stepBits 0 dAddr outWord outBits
            go 0 dst 0 0
            setReg cpu 15 nextPc

        -- LZ77UnCompWram / LZ77UnCompVram
        0x11 -> do
            src <- getReg cpu 0
            dst <- getReg cpu 1
            lz77Decompress bus src dst False
            setReg cpu 15 nextPc

        0x12 -> do
            src <- getReg cpu 0
            dst <- getReg cpu 1
            lz77Decompress bus src dst True
            setReg cpu 15 nextPc

        -- HuffUnComp
        0x13 -> do
            src <- getReg cpu 0
            dst <- getReg cpu 1
            huffDecompress bus src dst
            setReg cpu 15 nextPc

        -- RLUnCompWram / RLUnCompVram
        0x14 -> do
            src <- getReg cpu 0
            dst <- getReg cpu 1
            rlDecompress bus src dst False
            setReg cpu 15 nextPc

        0x15 -> do
            src <- getReg cpu 0
            dst <- getReg cpu 1
            rlDecompress bus src dst True
            setReg cpu 15 nextPc

        -- Diff8bitUnFilterWram / Diff8bitUnFilterVram / Diff16bitUnFilter
        0x16 -> do
            src <- getReg cpu 0
            dst <- getReg cpu 1
            diff8Unfilter bus src dst False
            setReg cpu 15 nextPc

        0x17 -> do
            src <- getReg cpu 0
            dst <- getReg cpu 1
            diff8Unfilter bus src dst True
            setReg cpu 15 nextPc

        0x18 -> do
            src <- getReg cpu 0
            dst <- getReg cpu 1
            diff16Unfilter bus src dst
            setReg cpu 15 nextPc

        n | n >= 0x80 && n <= 0xA3 ->
            setReg cpu 15 nextPc

        _ -> do
            putStrLn ("Unimplemented SWI 0x" <> showHexWord (fromIntegral num) <> " at PC=0x" <> showHexWord pc)
            setReg cpu 15 nextPc

lz77Decompress :: Bus -> Word32 -> Word32 -> Bool -> IO ()
lz77Decompress bus src0 dst0 _isVram16 = do
    header <- read32 bus src0
    let totalLen = header `shiftR` 8
        endDst = dst0 + totalLen

        go :: Word32 -> Word32 -> Int -> Word8 -> IO ()
        go src dst bitsLeft flags
            | dst >= endDst = pure ()
            | bitsLeft == 0 = do
                newFlags <- read8 bus src
                go (src + 1) dst 8 newFlags
            | otherwise = do
                let bitIdx = bitsLeft - 1
                if not (testBit flags bitIdx)
                    then do
                        byte <- read8 bus src
                        writeLzByte dst byte
                        go (src + 1) (dst + 1) bitIdx flags
                    else do
                        b1 <- read8 bus src
                        b2 <- read8 bus (src + 1)
                        let copyLen = fromIntegral (b1 `shiftR` 4) + 3 :: Word32
                            displacement =
                                ((fromIntegral (b1 .&. 0x0F) `shiftL` 8)
                                    .|. fromIntegral b2) + 1 :: Word32
                            actual = min copyLen (endDst - dst)
                        forM_ [0 .. actual - 1] $ \i -> do
                            byte <- read8 bus (dst - displacement + i)
                            writeLzByte (dst + i) byte
                        go (src + 2) (dst + actual) bitIdx flags

        writeLzByte :: Word32 -> Word8 -> IO ()
        writeLzByte address byte
            | (address `shiftR` 24) == 0x06 = do
                let rawOffset = fromIntegral (address .&. 0x1FFFF)
                    offset =
                        if rawOffset >= 0x18000
                            then rawOffset - 0x8000
                            else rawOffset
                MV.unsafeWrite (vram bus) offset byte
            | otherwise = write8 bus address byte

    go (src0 + 4) dst0 0 0


writeDecompByte :: Bus -> Bool -> Word32 -> Word8 -> IO ()
writeDecompByte bus _isVram16 address byte
    | (address `shiftR` 24) == 0x06 = do
        let rawOffset = fromIntegral (address .&. 0x1FFFF)
            offset = if rawOffset >= 0x18000 then rawOffset - 0x8000 else rawOffset
        MV.unsafeWrite (vram bus) offset byte
    | otherwise = write8 bus address byte

rlDecompress :: Bus -> Word32 -> Word32 -> Bool -> IO ()
rlDecompress bus src0 dst0 isVram16 = do
    header <- read32 bus src0
    let totalLen = header `shiftR` 8
        endDst   = dst0 + totalLen
        go src dst
            | dst >= endDst = pure ()
            | otherwise = do
                flag <- read8 bus src
                if testBit flag 7
                    then do
                        let runLen = min (fromIntegral (flag .&. 0x7F) + 3 :: Word32) (endDst - dst)
                        val <- read8 bus (src + 1)
                        forM_ [0 .. runLen - 1] $ \i ->
                            writeDecompByte bus isVram16 (dst + i) val
                        go (src + 2) (dst + runLen)
                    else do
                        let runLen = min (fromIntegral (flag .&. 0x7F) + 1 :: Word32) (endDst - dst)
                        forM_ [0 .. runLen - 1] $ \i -> do
                            val <- read8 bus (src + 1 + i)
                            writeDecompByte bus isVram16 (dst + i) val
                        go (src + 1 + runLen) (dst + runLen)
    go (src0 + 4) dst0

diff8Unfilter :: Bus -> Word32 -> Word32 -> Bool -> IO ()
diff8Unfilter bus src0 dst0 isVram16 = do
    header <- read32 bus src0
    let totalLen = header `shiftR` 8
        go i acc
            | i >= totalLen = pure ()
            | otherwise = do
                d <- read8 bus (src0 + 4 + i)
                let next = acc + d
                writeDecompByte bus isVram16 (dst0 + i) next
                go (i + 1) next
    when (totalLen > 0) $ do
        first <- read8 bus (src0 + 4)
        writeDecompByte bus isVram16 dst0 first
        go 1 first

diff16Unfilter :: Bus -> Word32 -> Word32 -> IO ()
diff16Unfilter bus src0 dst0 = do
    header <- read32 bus src0
    let totalLen = header `shiftR` 8
        go off acc
            | off >= totalLen = pure ()
            | otherwise = do
                d <- read16 bus (src0 + 4 + off)
                let next = acc + d
                write16 bus (dst0 + off) next
                go (off + 2) next
    when (totalLen >= 2) $ do
        first <- read16 bus (src0 + 4)
        write16 bus dst0 first
        go 2 first

huffDecompress :: Bus -> Word32 -> Word32 -> IO ()
huffDecompress bus src0 dst0 = do
    header <- read32 bus src0
    let bitSize  = fromIntegral (header .&. 0x0F) :: Int
        totalLen = header `shiftR` 8
        endDst   = dst0 + totalLen
    treeLenByte <- read8 bus (src0 + 4)
    let treeSize = (fromIntegral treeLenByte + 1) * 2 :: Word32
        rootAddr = src0 + 5
        dataStart = src0 + 4 + treeSize

        emitByte :: Word32 -> Word32 -> Int -> Word8 -> IO (Word32, Word32, Int)
        emitByte dst wordAcc byteCnt b = do
            let nextWord = wordAcc .|. (fromIntegral b `shiftL` (byteCnt * 8))
                nextCnt  = byteCnt + 1
            if nextCnt == 4
                then do
                    write32 bus dst nextWord
                    pure (dst + 4, 0, 0)
                else pure (dst, nextWord, nextCnt)

        go :: Word32 -> Int -> Word32 -> Word32 -> Word32 -> Word32 -> Int -> Maybe Word8 -> IO ()
        go dataPtr bitPos curWord nodeAddr dst wordAcc byteCnt halfNib
            | dst >= endDst = pure ()
            | bitPos < 0 = do
                w <- read32 bus dataPtr
                go (dataPtr + 4) 31 w nodeAddr dst wordAcc byteCnt halfNib
            | otherwise = do
                nodeByte <- read8 bus nodeAddr
                let branchRight = testBit curWord bitPos
                    isLeaf = if branchRight then testBit nodeByte 6 else testBit nodeByte 7
                    offset = fromIntegral (nodeByte .&. 0x3F) :: Word32
                    childAddr = (nodeAddr .&. complement 1) + 2 + offset * 2 + (if branchRight then 1 else 0)
                if not isLeaf
                    then go dataPtr (bitPos - 1) curWord childAddr dst wordAcc byteCnt halfNib
                    else do
                        leafVal <- read8 bus childAddr
                        if bitSize == 8
                            then do
                                (dst1, w1, c1) <- emitByte dst wordAcc byteCnt leafVal
                                go dataPtr (bitPos - 1) curWord rootAddr dst1 w1 c1 Nothing
                            else case halfNib of
                                Nothing ->
                                    go dataPtr (bitPos - 1) curWord rootAddr dst wordAcc byteCnt (Just (leafVal .&. 0x0F))
                                Just lo -> do
                                    let packed = lo .|. ((leafVal .&. 0x0F) `shiftL` 4)
                                    (dst1, w1, c1) <- emitByte dst wordAcc byteCnt packed
                                    go dataPtr (bitPos - 1) curWord rootAddr dst1 w1 c1 Nothing

    when (totalLen > 0) $ do
        w0 <- read32 bus dataStart
        go (dataStart + 4) 31 w0 rootAddr dst0 0 0 Nothing



-- ============================================================================
-- HLE GBA BIOS MusicPlayer2000 (M4A) Sound Driver (SWI 0x1A..0x1E, 0x28..0x29)
-- ============================================================================

pcmSamplesTable :: [Int]
pcmSamplesTable = [96, 132, 176, 224, 264, 304, 352, 448, 528, 608, 672, 704]

hleSoundDriverInit :: Bus -> Word32 -> IO ()
hleSoundDriverInit bus sa = do
    write32 bus 0x03007FF0 sa
    forM_ [0, 4 .. 0x34C :: Word32] $ \off ->
        write32 bus (sa + off) 0
    write8  bus (sa + 0x06) 8
    write8  bus (sa + 0x07) 15
    write8  bus (sa + 0x0B) 1
    write16 bus 0x04000084 0x008F
    write16 bus 0x04000082 0x9A0E
    write16 bus 0x04000088 0x0200
    let pcmBuf = sa + 0x350
    write32 bus 0x040000BC pcmBuf
    write32 bus 0x040000C0 0x040000A0
    write32 bus 0x040000C8 (pcmBuf + 0x630)
    write32 bus 0x040000CC 0x040000A4
    hleSoundDriverMode bus 0x00040000
    write32 bus sa 0x68736D53

hleSoundDriverMode :: Bus -> Word32 -> IO ()
hleSoundDriverMode bus mode = do
    sa <- read32 bus 0x03007FF0
    when (sa /= 0) $ do
        let reverb   = fromIntegral (mode .&. 0x7F) :: Word8
            revOn    = testBit mode 7
            maxCh    = fromIntegral ((mode `shiftR` 8) .&. 0x0F) :: Word8
            mVol     = fromIntegral ((mode `shiftR` 12) .&. 0x0F) :: Word8
            freqCode = fromIntegral ((mode `shiftR` 16) .&. 0x0F) :: Int
            dacBits  = fromIntegral ((mode `shiftR` 20) .&. 0x0F) :: Word8
        write8 bus (sa + 0x05) (if revOn then reverb .|. 0x80 else reverb)
        when (maxCh > 0 && maxCh <= 12) $ write8 bus (sa + 0x06) maxCh
        when (mVol > 0) $ write8 bus (sa + 0x07) mVol
        when (dacBits > 0) $ do
            bias <- read16 bus 0x04000088
            let resBits = (fromIntegral (dacBits - 8) .&. 3) `shiftL` 14
            write16 bus 0x04000088 ((bias .&. 0x3FFF) .|. resBits)
        when (freqCode >= 1 && freqCode <= 12) $ do
            let samplesPerVb = pcmSamplesTable !! (freqCode - 1)
                dmaPeriod    = max 1 (0x630 `div` samplesPerVb)
                pcmFreq      = (597275 * samplesPerVb + 5000) `div` 10000
                divFreq      = (16777216 `div` max 1 pcmFreq + 1) `shiftR` 1
                timerReload  = fromIntegral (65536 - divFreq) :: Word16
            write8  bus (sa + 0x08) (fromIntegral freqCode)
            write8  bus (sa + 0x0B) (fromIntegral dmaPeriod)
            write32 bus (sa + 0x10) (fromIntegral samplesPerVb)
            write32 bus (sa + 0x14) (fromIntegral pcmFreq)
            write32 bus (sa + 0x18) (fromIntegral divFreq)
            write16 bus 0x04000102 0x0000
            write16 bus 0x04000100 timerReload
            write16 bus 0x04000102 0x0080

hleSoundDriverVSyncOff :: Bus -> IO ()
hleSoundDriverVSyncOff bus = do
    c1 <- read16 bus 0x040000C6
    c2 <- read16 bus 0x040000D2
    write16 bus 0x040000C6 (clearBit c1 15)
    write16 bus 0x040000D2 (clearBit c2 15)

hleSoundDriverVSyncOn :: Bus -> IO ()
hleSoundDriverVSyncOn bus = do
    sa <- read32 bus 0x03007FF0
    when (sa /= 0) $ do
        period <- read8 bus (sa + 0x0B)
        write8 bus (sa + 0x04) (max 1 period)
        hleSoundDriverVSync bus

hleSoundDriverVSync :: Bus -> IO ()
hleSoundDriverVSync bus = do
    sa <- read32 bus 0x03007FF0
    when (sa /= 0) $ do
        ident <- read32 bus sa
        when (ident == 0x68736D53) $ do
            cnt    <- read8 bus (sa + 0x04)
            period <- max 1 <$> read8 bus (sa + 0x0B)
            let nextCnt = cnt + 1
            if nextCnt < period
                then write8 bus (sa + 0x04) nextCnt
                else do
                    write8 bus (sa + 0x04) 0
                    let pcmBuf = sa + 0x350
                    write16 bus 0x040000C6 0x0400
                    write16 bus 0x040000D2 0x0400
                    scH <- read16 bus 0x04000082
                    write16 bus 0x04000082 (scH .|. 0x8800)
                    write32 bus 0x040000BC pcmBuf
                    write32 bus 0x040000C0 0x040000A0
                    write16 bus 0x040000C4 4
                    write16 bus 0x040000C6 0xB600
                    write32 bus 0x040000C8 (pcmBuf + 0x630)
                    write32 bus 0x040000CC 0x040000A4
                    write16 bus 0x040000D0 4
                    write16 bus 0x040000D2 0xB600

hleSoundChannelClear :: Bus -> IO ()
hleSoundChannelClear bus = do
    sa <- read32 bus 0x03007FF0
    when (sa /= 0) $ do
        maxCh <- fromIntegral <$> read8 bus (sa + 0x06) :: IO Int
        forM_ [0 .. min 11 (maxCh - 1)] $ \i -> do
            let chAddr = sa + 0x50 + fromIntegral (i * 0x40)
            write8 bus chAddr 0
        let pcmBuf = sa + 0x350
        forM_ [0, 4 .. 0xC5C :: Word32] $ \off ->
            write32 bus (pcmBuf + off) 0

hleSoundDriverMain :: Bus -> IO ()
hleSoundDriverMain bus = do
    sa <- read32 bus 0x03007FF0
    when (sa /= 0) $ do
        ident <- read32 bus sa
        when (ident == 0x68736D53) $ do
            write32 bus sa (ident + 1)
            samplesPerVb <- fromIntegral <$> read32 bus (sa + 0x10) :: IO Int
            pcmFreq      <- fromIntegral <$> read32 bus (sa + 0x14) :: IO Int
            dmaCnt       <- fromIntegral <$> read8 bus (sa + 0x04) :: IO Int
            maxCh        <- fromIntegral <$> read8 bus (sa + 0x06) :: IO Int
            masterVol    <- fromIntegral <$> read8 bus (sa + 0x07) :: IO Int
            revRaw       <- read8 bus (sa + 0x05)
            let revAmt   = fromIntegral (revRaw .&. 0x7F) :: Int
                bufOff   = fromIntegral (dmaCnt * samplesPerVb) :: Word32
                rightDst = sa + 0x350 + bufOff
                leftDst  = sa + 0x350 + 0x630 + bufOff

            when (samplesPerVb > 0 && samplesPerVb <= 0x630) $ do
                let mixL = MV.slice 0 samplesPerVb (hleMixL bus)
                    mixR = MV.slice 0 samplesPerVb (hleMixR bus)
                MV.set mixL 0
                MV.set mixR 0

                when (revAmt > 0) $
                    forM_ [0 .. samplesPerVb - 1] $ \i -> do
                        oldR <- fromIntegral <$> (fromIntegral <$> read8 bus (rightDst + fromIntegral i) :: IO Int8) :: IO Int32
                        oldL <- fromIntegral <$> (fromIntegral <$> read8 bus (leftDst + fromIntegral i) :: IO Int8) :: IO Int32
                        let avg = ((oldR + oldL) * fromIntegral revAmt) `shiftR` 8
                        MV.unsafeWrite mixR i avg
                        MV.unsafeWrite mixL i avg

                forM_ [0 .. min 11 (maxCh - 1)] $ \chIdx -> do
                    let ch = sa + 0x50 + fromIntegral (chIdx * 0x40)
                    st <- read8 bus ch
                    when ((st .&. 0xC7) /= 0) $ do
                        chType  <- read8 bus (ch + 0x01)
                        rVol    <- fromIntegral <$> read8 bus (ch + 0x02) :: IO Int
                        lVol    <- fromIntegral <$> read8 bus (ch + 0x03) :: IO Int
                        att     <- fromIntegral <$> read8 bus (ch + 0x04) :: IO Int
                        dec     <- fromIntegral <$> read8 bus (ch + 0x05) :: IO Int
                        sus     <- fromIntegral <$> read8 bus (ch + 0x06) :: IO Int
                        rel     <- fromIntegral <$> read8 bus (ch + 0x07) :: IO Int
                        envVol0 <- fromIntegral <$> read8 bus (ch + 0x09) :: IO Int
                        wavAddr <- read32 bus (ch + 0x28)

                        let (st1, envVol1)
                                | testBit st 6 =
                                    let v' = (envVol0 * rel) `shiftR` 8
                                    in if v' <= 1 then (0, 0) else (st, v')
                                | testBit st 7 =
                                    let v' = min 255 (envVol0 + att)
                                    in if v' >= 255
                                        then ((st .&. complement 0x83) .|. 0x02, 255)
                                        else ((st .&. complement 0x83) .|. 0x03, v')
                                | (st .&. 0x03) == 0x02 =
                                    let v' = (envVol0 * dec) `shiftR` 8
                                    in if v' <= sus
                                        then ((st .&. complement 0x03) .|. 0x01, sus)
                                        else (st, v')
                                | (st .&. 0x03) == 0x01 =
                                    (st, envVol0)
                                | otherwise =
                                    let v' = (envVol0 * rel) `shiftR` 8
                                    in if v' <= 1 then (0, 0) else (st, v')

                        if st1 == 0 || wavAddr == 0
                            then write8 bus ch 0
                            else do
                                let amp   = (envVol1 * (masterVol + 1)) `shiftR` 4
                                    gainR = fromIntegral ((amp * rVol) `shiftR` 8) :: Int32
                                    gainL = fromIntegral ((amp * lVol) `shiftR` 8) :: Int32
                                write8 bus ch st1
                                write8 bus (ch + 0x09) (fromIntegral envVol1)
                                write8 bus (ch + 0x0A) (fromIntegral gainR)
                                write8 bus (ch + 0x0B) (fromIntegral gainL)

                                count0 <- read32 bus (ch + 0x1C)
                                fw0    <- read32 bus (ch + 0x20)
                                freq   <- read32 bus (ch + 0x24)
                                curPtr <- read32 bus (ch + 0x2C)

                                wavType   <- read8 bus wavAddr
                                loopFlag  <- read8 bus (wavAddr + 0x03)
                                loopStart <- read32 bus (wavAddr + 0x08)
                                wavSize   <- read32 bus (wavAddr + 0x0C)
                                let dataStart = wavAddr + 0x10
                                    dataEnd   = dataStart + wavSize
                                    isLooped  = testBit loopFlag 6 || testBit st1 4
                                    fixedRate = testBit chType 3 || testBit wavType 3
                                    fw :: Word32
                                    fw
                                        | fixedRate = 0x00800000
                                        | pcmFreq > 0 =
                                            fromIntegral (((fromIntegral freq :: Int64) `shiftL` 23) `div` fromIntegral pcmFreq)
                                        | otherwise = fw0

                                write32 bus (ch + 0x20) fw

                                let initPtr = if curPtr < dataStart || curPtr >= dataEnd then dataStart else curPtr
                                    loopTarget = dataStart + loopStart

                                    mixLoop !i !ptr !cnt
                                        | i >= samplesPerVb = pure (ptr, cnt, True)
                                        | ptr >= dataEnd =
                                            if isLooped && loopStart < wavSize
                                                then mixLoop i loopTarget cnt
                                                else pure (ptr, cnt, False)
                                        | otherwise = do
                                            rawS <- fromIntegral <$> (fromIntegral <$> read8 bus ptr :: IO Int8) :: IO Int32
                                            curR <- MV.unsafeRead mixR i
                                            curL <- MV.unsafeRead mixL i
                                            MV.unsafeWrite mixR i (curR + ((rawS * gainR) `shiftR` 8))
                                            MV.unsafeWrite mixL i (curL + ((rawS * gainL) `shiftR` 8))
                                            let !nextCnt = cnt + fw
                                                !adv     = nextCnt `shiftR` 23
                                                !remCnt  = nextCnt .&. 0x007FFFFF
                                            mixLoop (i + 1) (ptr + adv) remCnt

                                (endPtr, endCnt, alive) <- mixLoop 0 initPtr (count0 .&. 0x007FFFFF)
                                if alive
                                    then do
                                        write32 bus (ch + 0x1C) endCnt
                                        write32 bus (ch + 0x2C) endPtr
                                    else write8 bus ch 0

                let clamp8 x = fromIntegral (max (-128) (min 127 x) :: Int32) :: Word8
                forM_ [0 .. samplesPerVb - 1] $ \i -> do
                    rVal <- MV.unsafeRead mixR i
                    lVal <- MV.unsafeRead mixL i
                    write8 bus (rightDst + fromIntegral i) (clamp8 rVal)
                    write8 bus (leftDst  + fromIntegral i) (clamp8 lVal)

            write32 bus sa ident
