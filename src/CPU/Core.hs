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
    , stepOneInstruction
    , runCycles
    , triggerIRQ
    ) where

import CPU.ALU (barrelShiftImm, evalAlu)
import CPU.Arm (decodeArm, decodeCondition)
import CPU.Instruction
import CPU.SWI (SwiCpuOps(..), executeSwi)
import CPU.Thumb (decodeThumb)
import Control.Monad (unless, when)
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
import Data.Word (Word16, Word32)
import Memory.Bus
    ( Bus(..)
    , read8
    , read16
    , read32
    , write8
    , write16
    , write32
    , ScalarSlot(..)
    , slotPrefetchAfterFetch, slotSeqWait, slotCurPc, slotPrefetchEn
    , stepTimers
    , readScalarInt, writeScalarInt, readScalarW64, writeScalarW64
    , rdRom16, rdRom32, rdByteArr16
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
readRegStore :: CPU -> Word32 -> Bool -> Int -> IO Word32
readRegStore cpu pc thumb idx
    | idx == 15 = pure (pc + if thumb then 6 else 12)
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

triggerUndef :: CPU -> Word32 -> Bool -> IO ()
triggerUndef cpu pc thumb = do
    flags <- MV.unsafeRead (cpsr cpu) 0
    MV.unsafeWrite (spsr cpu) 5 flags
    let undFlags = (flags .&. complement 0x3F) .|. 0x9B
    writeCPSR cpu undFlags
    setReg cpu 14 (pc + if thumb then 2 else 4)
    setReg cpu 15 0x00000004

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
    deficit <- readScalarInt (busScalars bus) 14
    let !budget = totalCycles - deficit
    if budget <= 0
        then writeScalarInt (busScalars bus) 14 (negate budget)
        else do
            pc0    <- getReg cpu 15
            flags0 <- MV.unsafeRead (cpsr cpu) 0
            go budget 0 pc0 flags0
  where
    go !remaining !acc !pc !flags
        | remaining <= 0 = do
            writeScalarInt (busScalars bus) 14 (negate remaining)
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

stepOneInstruction :: CPU -> Bus -> IO Int
stepOneInstruction cpu bus = do
    pc     <- getReg cpu 15
    flags  <- MV.unsafeRead (cpsr cpu) 0
    let ScalarSlot pcSlot = slotCurPc
    if pc < 0x4000
        then writeScalarW64 (busScalars bus) pcSlot (fromIntegral pc)
        else do
            lastPc <- readScalarW64 (busScalars bus) pcSlot
            when (lastPc < 0x4000) $
                writeScalarW64 (busScalars bus) pcSlot (fromIntegral pc)
    let isThumb   = testBit flags 5
        stepBytes = if isThumb then 2 else 4 :: Word32
        region    = fromIntegral (pc `shiftR` 24) :: Int
    stepSingleInstr cpu bus pc flags isThumb stepBytes region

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

compileThumbBlock :: Bus -> Word32 -> BlockFn
compileThumbBlock bus !startPc =
    let !baseOff = fromIntegral (startPc .&. 0x01FFFFFE) :: Int
        !wsIdx = (fromIntegral ((startPc `shiftR` 24) .&. 7) :: Int) + 8
        !maxInstrs = min 16 ((0x100 - fromIntegral (startPc .&. 0xFF)) `shiftR` 1)
        build !k !curPc !off !accBaseCyc
            | k >= maxInstrs = finalize curPc accBaseCyc k
            | otherwise =
                let !hw = rdRom16 (rom bus) off
                    !inst = decodeThumb hw
                    !nextPc = curPc + 2
                    !nextOff = off + 2
                    !c = estimateInstructionCycles inst
                in case inst of
                    Alu op rd lhs rhs setFlags | rd /= 15 && not setFlags ->
                        let !rest = build (k + 1) nextPc nextOff (accBaseCyc + c)
                        in \cpu b fl -> do
                            executeAluFast cpu curPc fl True op rd lhs rhs
                            rest cpu b fl
                    LoadStore load w rn rd offOp pre add wb | rd /= 15 ->
                        let !totBase = accBaseCyc + c
                        in \cpu b fl -> do
                            let !ps = pipeState cpu
                            MV.unsafeWrite ps 0 curPc
                            MV.unsafeWrite ps 2 1
                            MV.unsafeWrite ps 3 1
                            MV.unsafeWrite ps 4 nextPc
                            let !p16 = rdRom16 (rom b) (fromIntegral ((curPc + 4) .&. 0x01FFFFFE))
                                !op32 = (fromIntegral p16 .|. (fromIntegral p16 `shiftL` 16)) :: Word32
                            writeScalarW64 (busScalars b) 20 (fromIntegral op32)
                            _ <- executeLoadStore cpu b curPc fl True load w rn rd offOp pre add wb
                            sW <- MV.unsafeRead (waitStates b) wsIdx
                            pure (max 1 (totBase + sW * (k + 1) + 2))
                    AddSP isSub amt ->
                        let !rest = build (k + 1) nextPc nextOff (accBaseCyc + c)
                        in \cpu b fl -> do
                            sp <- getReg cpu 13
                            setReg cpu 13 (if isSub then sp - amt else sp + amt)
                            rest cpu b fl
                    AddPCSP useSp rd amt ->
                        let !basePc = (curPc + 4) .&. complement 3
                            !rest = build (k + 1) nextPc nextOff (accBaseCyc + c)
                        in \cpu b fl -> do
                            base <- if useSp then getReg cpu 13 else pure basePc
                            setReg cpu rd (base + amt)
                            rest cpu b fl
                    _ ->
                        let !totBase = accBaseCyc + c
                        in \cpu b fl -> do
                            let !ps = pipeState cpu
                            MV.unsafeWrite ps 0 curPc
                            MV.unsafeWrite ps 2 1
                            MV.unsafeWrite ps 3 1
                            MV.unsafeWrite ps 4 nextPc
                            ok <- executeInstruction cpu b curPc fl True inst
                            if ok
                                then do
                                    sW <- MV.unsafeRead (waitStates b) wsIdx
                                    let !fw = sW * (k + 1) + 2
                                    pure (max 1 (totBase + fw))
                                else pure 0
        finalize !endPc !totBase !k =
            \cpu b _fl -> do
                let !ps = pipeState cpu
                MV.unsafeWrite ps 0 (endPc - 2)
                MV.unsafeWrite ps 2 1
                MV.unsafeWrite ps 3 1
                MV.unsafeWrite ps 4 endPc
                setReg cpu 15 endPc
                sW <- MV.unsafeRead (waitStates b) wsIdx
                pure (max 1 (totBase + sW * k + 2))
    in if maxInstrs <= 0
        then \cpu b fl -> stepSingleInstr cpu b startPc fl True 2 (fromIntegral (startPc `shiftR` 24))
        else build 0 startPc baseOff 0

compileArmBlock :: Bus -> Word32 -> BlockFn
compileArmBlock bus !startPc =
    let !baseOff = fromIntegral (startPc .&. 0x01FFFFFC) :: Int
        !wsIdx = (fromIntegral ((startPc `shiftR` 24) .&. 7) :: Int) + 8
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
                        let !totBase = accBaseCyc + c
                        in \cpu b fl -> do
                            let !ps = pipeState cpu
                            MV.unsafeWrite ps 0 curPc
                            MV.unsafeWrite ps 2 1
                            MV.unsafeWrite ps 3 0
                            MV.unsafeWrite ps 4 nextPc
                            let !p32 = rdRom32 (rom b) (fromIntegral ((curPc + 8) .&. 0x01FFFFFC))
                            writeScalarW64 (busScalars b) 20 (fromIntegral p32)
                            _ <- executeLoadStore cpu b curPc fl False load w rn rd offOp pre add wb
                            sW <- MV.unsafeRead (waitStates b) wsIdx
                            pure (max 1 (totBase + sW * 2 * (k + 1) + 2))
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
                                            sW <- MV.unsafeRead (waitStates b) wsIdx
                                            pure (max 1 (totBase + sW * 2 * (k + 1) + 2))
                                        else pure 0
                                else do
                                    setReg cpu 15 nextPc
                                    sW <- MV.unsafeRead (waitStates b) wsIdx
                                    pure (max 1 (accBaseCyc + 1 + sW * 2 * (k + 1) + 2))
        finalize !endPc !totBase !k =
            \cpu b _fl -> do
                let !ps = pipeState cpu
                MV.unsafeWrite ps 0 (endPc - 4)
                MV.unsafeWrite ps 2 1
                MV.unsafeWrite ps 3 0
                MV.unsafeWrite ps 4 endPc
                setReg cpu 15 endPc
                sW <- MV.unsafeRead (waitStates b) wsIdx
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
                        (flags .&. complement 0xE0000000)
                        .|. (if testBit result 31 then 0x80000000 else 0)
                        .|. (if result == 0 then 0x40000000 else 0)
                        .|. (if testBit b 31 then 0x20000000 else 0)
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
                        (flags .&. complement 0xE0000000)
                        .|. (if testBit hi 31 then 0x80000000 else 0)
                        .|. (if hi == 0 && lo == 0 then 0x40000000 else 0)
                        .|. (if testBit b 31 then 0x20000000 else 0)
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
            if useSPSR
                then when (idx /= 0) $ do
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
            executeSwi (swiOps cpu) bus pc (if thumb then 2 else 4) num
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

        Unknown _ -> do
            triggerUndef cpu pc thumb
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
              value <- readRegStore cpu pc thumb dest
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
            | otherwise = readRegStore cpu pc thumb r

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
                                else readRegStore cpu pc thumb reg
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

swiOps :: CPU -> SwiCpuOps
swiOps cpu = SwiCpuOps
    { swiGetReg      = getReg cpu
    , swiSetReg      = setReg cpu
    , swiGetCpsr     = MV.unsafeRead (cpsr cpu) 0
    , swiWriteCpsr   = writeCPSR cpu
    , swiResetBanks  = do
        MV.unsafeWrite (bankUsr cpu) 5 0x03007F00
        MV.unsafeWrite (bankUsr cpu) 6 0
        MV.unsafeWrite (bankIrq cpu) 0 0x03007FA0
        MV.unsafeWrite (bankIrq cpu) 1 0
        MV.unsafeWrite (bankSvc cpu) 0 0x03007FE0
        MV.unsafeWrite (bankSvc cpu) 1 0
    , swiShowHexWord = showHexWord
    }
