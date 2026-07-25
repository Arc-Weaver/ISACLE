-- | Wishbone (wait-state) bus demo, exercising the new bus features together:
--
--   * a __Wishbone__ data bus (stall-capable),
--   * a __wait-state__ stalling peripheral (asserts stall for N cycles),
--   * __bus-to-bus__: the wait-state peripheral sits on a Wishbone /sub-bus/
--     nested into the data bus via 'attachBus',
--   * the CPU driving a stalling bus (its @stall@ input is fed from the bus).
--
-- The capability rule is enforced by the types: 'createWaitStates' carries
-- @Cap proto ~ 'Stalling@ and 'attachBus' carries @Subsumes (Cap parent) (Cap
-- child)@, so the stalling sub-bus is legal under the Wishbone parent — and the
-- same code with a 'SimpleBus' parent would not compile.
--
-- > cabal build isacle
-- > cabal exec runghc examples/WbSoc.hs -- --out build/wb_soc
{-# LANGUAGE DataKinds           #-}
{-# LANGUAGE TypeApplications    #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE DeriveGeneric       #-}
{-# LANGUAGE DeriveAnyClass      #-}
module Main where

import GHC.Generics (Generic)
import Isacle.System.CLI
import Isacle.System.HdlCircuit (GpioPhys(..))
import Isacle.ISA.Chip          (Chip(..))
import Isacle.ISA.Example.Tiny  (TinyCore, TinyAlu, tinyCPUDef, tinyISA)

tinyChip :: Chip TinyCore TinyAlu 8 8 8 8
tinyChip = Chip tinyCPUDef tinyISA

main :: IO ()
main = systemMain "wb_soc" wbSoc

data WbOut = WbOut
    { gpio_port :: Sig Sys (Unsigned 8)
    , gpio_ddr  :: Sig Sys (Unsigned 8)
    } deriving (Generic, Named)

wbSoc :: Port "gpio_in" (Sig Sys (Unsigned 8)) -> SysNet WbOut
wbSoc (Port gpioIn) = do
    gpio0   <- createGpio      "gpio0"  gpioIn
    waitst  <- createWaitStates 5       "waitst"    -- a stalling leaf (5 wait states)
    coderom <- createRom 256 (RomImage [] :: RomImage (Unsigned 8)) "coderom0"

    -- A Wishbone sub-bus holding the stalling peripheral — bus-to-bus.
    (subBus, ()) <- createBus @_ @Wishbone "subbus"
        (attachPeripheral 0x80 waitst >> pure ())

    (codeBus, ()) <- createBus @_ @SimpleBus "codebus"
        (attachPeripheral 0x0 coderom >> pure ())

    -- The data bus is Wishbone: GPIO directly, plus the stalling sub-bus nested at
    -- 0x80 (a non-stalling GPIO under a stalling parent is fine; the stalling
    -- sub-bus is legal only because the parent is stalling too).
    (dataBus, gpioOut) <- createBus @_ @Wishbone "databus" $ do
        g <- attachPeripheral 0x60 gpio0
        attachBus 0x80 0x10 subBus
        pure g

    dormant <- noIrq
    createHarvardCPU "cpu0" tinyChip codeBus dataBus dormant
    pure WbOut { gpio_port = gpioPort gpioOut, gpio_ddr = gpioDdr gpioOut }
