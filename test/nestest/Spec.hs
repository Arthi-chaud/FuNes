module Main (main) where

import Control.Exception
import Control.Monad (forM, forM_, when)
import Control.Monad.IO.Class
import qualified Control.Monad.State.Strict as State
import Data.Bifunctor
import Data.Bits
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.ByteString.Char8 (pack)
import qualified Data.ByteString.Char8 as BSC
import Data.Char (isAlphaNum)
import Data.Functor
import Data.IORef (IORef, modifyIORef, newIORef, readIORef)
import Data.Int
import qualified Data.Map as Map
import Nes.APU.State.Filter.Thread
import Nes.Bus.State
import Nes.CPU.Instructions.Addressing
import Nes.CPU.Instructions.Map
import Nes.CPU.Interpreter (runProgram')
import Nes.CPU.Monad
import Nes.CPU.State
import Nes.Cartridge
import Nes.Internal.MonadState
import Nes.Mapper (Mapper (NRom))
import Nes.Memory
import Nes.Rom (Rom (header), fromFile)
import Test.Hspec
import Text.Printf (printf)

-- Source:
-- https://www.qmtpro.com/~nes/misc/nestest.txt

main :: IO ()
main = hspec spec

spec :: Spec
spec = it "Trace should match logfile" $ do
    expectedTrace <- loadExpectedRawTrace
    -- BS.writeFile "expected.log" $ BSC.unlines expectedTrace
    rom <- do
        eitherRom <- fromFile "test/assets/rom.nes"
        either fail return eitherRom
    cartridgePointers <- cartridgePointersFromRomHeader rom.header
    bus <- newBusState rom cartridgePointers NRom (\_ -> pure ()) pure (\_ -> pure ()) (curry return) newNoopFilterThread
    traceRef <- newIORef (T [] 0)
    let st = newCPUState{_pc = 0xc000}
    -- TODO why is the tick count set to 7 ? Reset?
    _ <- try @IOException $ runProgram' st (bus{cycles = 7}) (True <$ trace traceRef)
    actualTrace <- fmap fixStackValue . beforeAPUAccess . toRawTrace <$> readIORef traceRef
    -- BS.writeFile "actual.log" $ BSC.unlines actualTrace
    length actualTrace `shouldBe` length expectedTrace
    forM_ [0 .. length expectedTrace - 1] $ \i -> do
        let expected = expectedTrace !! i
        let actual = actualTrace !! i
        actual `shouldBe` expected

data Trace = T ![String] !Int

type RawTrace = [ByteString]

toRawTrace :: Trace -> RawTrace
toRawTrace (T stack _) = pack <$> reverse stack

trace :: IORef Trace -> CPU ()
trace traceRef = do
    pc' <- use pc
    when (pc' == 0x0088) $ fail "End" -- TODO should not be needed
    newEntry <- getTrace
    liftIO $ modifyIORef traceRef (push newEntry)
  where
    push :: String -> Trace -> Trace
    push s (T list len) = T (s : list) (len + 1)

getTrace :: CPU String
getTrace = do
    pc' <- getPCTrace
    opcode <- getOpCodeTrace
    st <- getCPUStateTrace
    cycl <- getCycleTrace
    return $ unwords [pc', opcode, st, cycl]

getPCTrace :: CPU String
getPCTrace = printf "%04X " . unAddr <$> use pc

getOpCodeTrace :: CPU String
getOpCodeTrace = do
    pc' <- use pc
    opcodeByte <- unsafeLiftBus $ readByte pc' ()
    (opname, _, addressing, type_) <-
        maybe
            (fail $ printf "Unknown opcode: %02X" $ unByte opcodeByte)
            return
            (Map.lookup opcodeByte opcodeMap)
    instrArgs <- forM [1 .. (getOperandSize addressing)] $
        \offset -> unsafeLiftBus $ readByte (Addr $ unAddr pc' + fromIntegral offset) ()
    let fmtBytesList = unwords (printf "%02X" . unByte <$> (opcodeByte : instrArgs))
        fmtOpname = (if type_ == Unofficial then '*' else ' ') : BSC.unpack opname
    asm <- do
        incrementPC
        asm <- getOpCodeAsmArg opcodeByte (pc' + 1) addressing
        modify $ \st -> st{_pc = pc'}
        return asm
    return $ printf "%-8s %s %-27s" fmtBytesList fmtOpname asm

getOpCodeAsmArg :: Byte -> Addr -> AddressingMode -> CPU String
getOpCodeAsmArg opcode ptr addressing = do
    (memAddr, storedVal) <- getMemAddrAndStoredValue
    addressByte <- unByte <$> unsafeLiftBus (readByte ptr ())
    addressAddr <- unAddr <$> unsafeLiftBus (readAddr ptr ())

    x <- use registerX
    y <- use registerY
    case opcode of
        0x4c -> return $ printf "$%04X" memAddr
        0x20 -> return $ printf "$%04X" memAddr
        0x6c -> do
            jmpAddr <-
                if addressAddr .&. 0x00ff == 0x00ff
                    then do
                        low <- fromIntegral . unByte <$> unsafeLiftBus (readByte (Addr addressAddr) ())
                        high <- fromIntegral . unByte <$> unsafeLiftBus (readByte (Addr addressAddr .&. 0xff00) ())
                        return $ high `shiftL` 8 .|. low
                    else unsafeLiftBus $ readAddr (Addr addressAddr) ()
            return $ printf "($%04X) = %04X" addressAddr $ unAddr jmpAddr
        _ -> return $ case addressing of
            Accumulator -> "A "
            Immediate -> printf "#$%02X" addressByte
            ZeroPage -> printf "$%02X = %02X" memAddr storedVal
            ZeroPageX -> printf "$%02X,X @ %02X = %02X" addressByte memAddr storedVal
            ZeroPageY -> printf "$%02X,Y @ %02X = %02X" addressByte memAddr storedVal
            IndirectX ->
                printf
                    "($%02X,X) @ %02X = %04X = %02X"
                    addressByte
                    (addressByte + unByte x)
                    memAddr
                    storedVal
            IndirectY ->
                printf
                    "($%02X),Y = %04X @ %04X = %02X"
                    addressByte
                    (unAddr $ Addr memAddr - byteToAddr y)
                    memAddr
                    storedVal
            Relative -> printf "$%04X" $ (addrToInt ptr + 1) + fromIntegral (fromIntegral addressByte :: Int8)
            Absolute -> printf "$%04X = %02X" memAddr storedVal
            AbsoluteX -> printf "$%04X,X @ %04X = %02X" addressAddr memAddr storedVal
            AbsoluteY -> printf "$%04X,Y @ %04X = %02X" addressAddr memAddr storedVal
            _ -> ""
  where
    getMemAddrAndStoredValue = case addressing of
        Immediate -> return (0, 0)
        None -> return (0, 0)
        Accumulator -> return (0, 0)
        _ -> do
            addr <- fst <$> withoutTick (getOperandAddr' addressing)

            byte <- unsafeLiftBus $ readByte addr ()
            return (unAddr addr, unByte byte)

getCycleTrace :: CPU String
getCycleTrace = printf "CYC:%d" <$> unsafeLiftBus (gets cycles)

getCPUStateTrace :: CPU String
getCPUStateTrace = gets $ \st ->
    printf
        "A:%02X X:%02X Y:%02X P:%02X SP:%02X"
        (unByte $ _registerA st)
        (unByte $ _registerX st)
        (unByte $ _registerY st)
        (unByte $ unSR $ _status st)
        (unByte $ _registerS st)

beforeAPUAccess :: [ByteString] -> [ByteString]
beforeAPUAccess =
    takeWhile
        (\line -> not $ "C68B" `BS.isPrefixOf` line)

loadExpectedRawTrace :: IO RawTrace
loadExpectedRawTrace = do
    fileContent <- BS.readFile "test/assets/rom_trace.log"
    let rawTrace = fixStackValue <$> BSC.lines fileContent
    return $ withoutPPUCycles <$> beforeAPUAccess rawTrace
  where
    withoutPPUCycles bs =
        let beforePPU = fst . BS.breakSubstring " PPU:" $ bs
            afterPPU = snd . BS.breakSubstring " CYC:" $ bs
         in BS.concat [beforePPU, afterPPU]

-- In nestest, the B flag and bit 5 are preserved when popped from the stack
-- In the Accuracy coin tests, that's not the case. Thus, we modify nestest's output
-- so that P = P & 0b11001111
fixStackValue :: ByteString -> ByteString
fixStackValue bs =
    let
        (prefix, bs') = BS.breakSubstring " P:" bs
        stringP = drop 3 $ BSC.unpack bs'
        p = read ("0x" ++ takeWhile isAlphaNum stringP) :: Int
        fixedP = p .&. 0b11001111
     in
        if p == fixedP
            then bs
            else BS.concat [prefix, " P:", BSC.pack $ printf "%02X" fixedP, BS.drop 5 bs']

withoutTick :: CPU a -> CPU a
withoutTick (MkCPU f) = MkCPU $ State.StateT $ \(st, bus) -> do
    State.runStateT f (st, bus{cycleCallback = curry pure}) <&> second (second (\bus' -> bus'{cycles = bus.cycles}))
