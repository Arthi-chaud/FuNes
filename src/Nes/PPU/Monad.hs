module Nes.PPU.Monad (
    -- * Monad
    PPU (..),
    runPPU,

    -- * Ticks
    tick,

    -- * State
    withPointers,

    -- * Vram
    readData,
    writeData,
    mirrorVramAddr,
    incrementVramAddr,

    -- * Registers
    writeToAddressRegister,
    writeToControlRegister,
    setScrollRegister,

    -- * Status
    readStatus,

    -- * OAM
    readOamData,
    writeOamData,
    writeListToOam,
) where

import Control.Monad
import Control.Monad.IO.Class
import Control.Monad.State.Strict (StateT)
import qualified Control.Monad.State.Strict as State
import Data.Bits
import qualified Data.ByteString as BS
import Data.Foldable (foldlM)
import Data.Functor ((<&>))
import Data.Ix
import Nes.FlagRegister
import Nes.Internal.MonadState
import Nes.Memory
import Nes.Memory.Unsafe ()
import Nes.PPU.Constants
import Nes.PPU.Pointers
import Nes.PPU.State
import Nes.Rom (Mirroring (..), Rom, chrRom)

newtype PPU a = MkPPU
    { unPPU ::
        StateT
            ( PPUState
            , PPUPointers
            , Rom
            )
            IO
            a
    }
    deriving newtype (Functor, Applicative, Monad, MonadIO)

{-# INLINE runPPU #-}
runPPU :: PPUState -> PPUPointers -> Rom -> PPU a -> IO (a, PPUState)
runPPU st ptrs rom (MkPPU f) = State.runStateT f (st, ptrs, rom) <&> \(a, (st', _, _)) -> (a, st')

instance MonadState PPUState PPU where
    {-# INLINE get #-}
    get = MkPPU $ State.gets (\(st, _, _) -> st)
    {-# INLINE set #-}
    set st' = MkPPU $ State.modify (\(_, ptrs, rom) -> (st', ptrs, rom))

tick :: Int -> PPU ()
tick ticks = do
    prevCycles <- use cycles
    let newCycles = prevCycles + ticks
    hits <- isSpriteZeroHit newCycles
    when hits $ statusRegister %= setFlag SpriteZeroHit
    if newCycles < 341
        then cycles .= newCycles
        else do
            cycles .= 0
            scanline += 1
            currScanline <- use scanline
            when (currScanline == 241) $ do
                -- Start NMI
                statusRegister %= (setFlag VBlankStarted . clearFlag SpriteZeroHit)
                shouldStartNmi <- uses controlRegister $ getFlag GenerateNMI
                nmiInterrupt .= shouldStartNmi
            when (currScanline == 261) $ do
                -- End NMI
                statusRegister %= (clearFlag SpriteZeroHit . clearFlag VBlankStarted)
                nmiInterrupt .= False
            let frameIsReady = currScanline >= 262
            when frameIsReady $ scanline .= 0
            tick (newCycles - 341)

isSpriteZeroHit :: Int -> PPU Bool
isSpriteZeroHit cycle_ = do
    scanline_ <- use scanline
    line <- unAddr . byteToAddr <$> (readByte 0 =<< withPointers oamData)
    col <- byteToInt <$> (readByte 3 =<< withPointers oamData)
    showSprites <- uses maskRegister $ getFlag ShowSprites
    return $ (line == scanline_) && col <= cycle_ && showSprites

{-# INLINE withPointers #-}
withPointers :: (PPUPointers -> a) -> PPU a
withPointers f = MkPPU $ State.gets (\(_, ptrs, _) -> f ptrs)

{-# INLINE incrementVramAddr #-}
incrementVramAddr :: PPU ()
incrementVramAddr = do
    incr <- uses controlRegister vramAddrIncrement
    addressRegister %= addressRegisterIncrement incr

readStatus :: PPU Byte
readStatus = do
    byte <- uses statusRegister unSR
    statusRegister %= clearFlag VBlankStarted
    addressRegister %= addressRegisterResetLatch
    scrollRegister %= scrollRegisterResetLatch
    return byte

readOamData :: PPU Byte
readOamData = do
    oam <- withPointers oamData
    addr <- use oamOffset
    readByte (byteToAddr addr) oam

writeOamData :: Byte -> PPU ()
writeOamData byte = do
    oam <- withPointers oamData
    addr <- use oamOffset
    writeByte byte (byteToAddr addr) oam
    oamOffset .= (addr + 1)

{-# INLINE writeListToOam #-}
writeListToOam :: [Byte] -> PPU ()
writeListToOam = foldlM (\_ item -> writeOamData item) ()

{-# INLINE writeToAddressRegister #-}
writeToAddressRegister :: Byte -> PPU ()
writeToAddressRegister byte = addressRegister %= addressRegisterUpdate byte

writeToControlRegister :: Byte -> PPU ()
writeToControlRegister byte = do
    oldNmi <- uses controlRegister $ getFlag GenerateNMI
    let newCR = MkCR byte
        newNmi = getFlag GenerateNMI newCR
    controlRegister .= newCR
    isInVBlank <- uses statusRegister $ getFlag VBlankStarted
    when (not oldNmi && newNmi && isInVBlank) $
        nmiInterrupt .= True

{-# INLINE setScrollRegister #-}
setScrollRegister :: Byte -> PPU ()
setScrollRegister byte = scrollRegister %= scrollRegisterWrite byte

{-# INLINE withCartridge #-}
withCartridge :: (Rom -> a) -> PPU a
withCartridge f = MkPPU $ State.gets (\(_, _, rom) -> f rom)

readData :: PPU Byte
readData = do
    addr <- uses addressRegister addressRegisterGet
    res <- go addr
    incrementVramAddr
    return res
  where
    go addr
        | inRange chrRomRange addr = do
            res <- use internalBuffer
            value <- Byte <$> (withCartridge chrRom <&> (`BS.index` addrToInt addr))
            internalBuffer .= value
            return res
        | inRange vramRange addr = do
            res <- use internalBuffer
            mirr <- use mirroring
            value <- readByte (mirrorVramAddr mirr addr) =<< withPointers vram
            internalBuffer .= value
            return res
        | inRange unusedAddrRange addr = do
            liftIO $ putStrLn "Address range should not be accessed"
            return 0
        | inRange paletteTableRange addr = do
            plt <- withPointers paletteTable
            -- https://github.com/bugzmanov/nes_ebook/blob/785b9ed8b803d9f4bd51274f4d0c68c14a1b3a8b/code/ch6.1/src/ppu/mod.rs#L169
            let addr1 =
                    if addr `elem` paletteIndexes
                        then addr - 0x10
                        else addr
            liftIO $ readByte (addr1 - 0x3f00) plt
        | otherwise = do
            liftIO $ putStrLn "Unexpected access to mirrored space"
            return 0

writeData :: Byte -> PPU ()
writeData byte = do
    addr <- uses addressRegister addressRegisterGet
    incrementVramAddr
    go addr
  where
    go addr
        | inRange chrRomRange addr = liftIO $ putStrLn "Invalid write to CHR Rom"
        | inRange vramRange addr = do
            mirr <- use mirroring
            writeByte byte (mirrorVramAddr mirr addr) =<< withPointers vram
        | inRange unusedAddrRange addr = liftIO $ putStrLn "Invalid write in address space"
        | inRange paletteTableRange addr = do
            plt <- withPointers paletteTable
            let addr1 =
                    if addr `elem` paletteIndexes
                        then addr - 0x10
                        else addr
            liftIO $ writeByte byte (addr1 - 0x3f00) plt
        | otherwise = liftIO $ putStrLn "Unexpected access to mirrored space"

{-# INLINE mirrorVramAddr #-}
mirrorVramAddr :: Mirroring -> Addr -> Addr
mirrorVramAddr mirr addr = case (mirr, nameTable) of
    (Vertical, 2) -> vramIndex - 0x800
    (Vertical, 3) -> vramIndex - 0x800
    (Horizontal, 2) -> vramIndex - 0x400
    (Horizontal, 1) -> vramIndex - 0x400
    (Horizontal, 3) -> vramIndex - 0x800
    _ -> vramIndex
  where
    mirroredVram = addr .&. 0b10111111111111
    vramIndex = mirroredVram - 0x2000
    nameTable = unAddr vramIndex `div` 0x400

-- TODO It is a memory interface
