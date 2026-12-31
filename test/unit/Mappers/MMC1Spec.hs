module Mappers.MMC1Spec (spec) where

import Control.Monad
import Control.Monad.State
import Nes.Mapper.MMC1
import Test.Hspec

spec :: Spec
spec = do
    it "should write value one shift register is full" $
        flip evalStateT (newMMC1State SxRom) $ do
            let targetAddr = 0xbfff -- chr bank 0
            forM_ [True, True, False, True, False] $ \bit -> do
                dest <- gets (byte . chrBank0)
                lift $ dest `shouldBe` 0
                modify $ writeToMMC1 (fromIntegral $ fromEnum bit) targetAddr

            actual <- gets (byte . chrBank0)
            lift $ actual `shouldBe` 0b01011
            sr <- gets shiftRegister
            lift $ sr.value `shouldBe` 0
            lift $ sr.freeBits `shouldBe` 5

    it "should reset the mapper" $ do
        let st = (newMMC1State SxRom){controlRegister = ControlRegister Vertical FixFirstBank Switch8kb}
            st' = writeToMMC1 0b10000000 0x8000 $ writeToMMC1 0b1 0x8000 st
        st'.shiftRegister.value `shouldBe` 0
        st'.controlRegister.nametableArrangement `shouldBe` Vertical
        st'.controlRegister.chrBankMode `shouldBe` Switch8kb
        st'.controlRegister.prgRomBankMode `shouldBe` FixLastBank
