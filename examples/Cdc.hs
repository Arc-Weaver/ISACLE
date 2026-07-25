{-# LANGUAGE DataKinds, DeriveGeneric, DeriveAnyClass, TypeApplications, FlexibleContexts #-}
-- | Clock-domain-crossing demo: a two-domain entity (Fast 100 MHz → Slow 25 MHz)
-- using the 'Hdl.Cdc' synchroniser primitives — 'syncFF' for a level and
-- 'pulseSync' for a strobe.  Emits @cdc.vhd@; @cdc_tb.vhd@ (a 4:1 two-clock
-- testbench) checks the slow domain sees the level and exactly 3 crossed pulses.
--
-- > cabal exec -- runghc -package isacle examples/Cdc.hs build/cdc
-- > ghdl -a --std=08 --workdir=build/cdc build/cdc/cdc.vhd examples/cdc_tb.vhd
-- > ghdl -e --std=08 --workdir=build/cdc cdc_tb
-- > ghdl -r --std=08 --workdir=build/cdc cdc_tb --stop-time=2000ns
-- >   => "cdc ok: lvl_out=1  pulses_seen=3"
module Main where

import GHC.Generics (Generic)
import System.Environment (getArgs)
import System.Directory (createDirectoryIfMissing)

import Hdl.Net
import Hdl.Sig (Sig, KnownDom(..))
import Hdl.Prim (Unsigned)
import Hdl.Types (Named)
import Hdl.Entity (elaborateTop)
import Hdl.Emit.Vhdl (emitVhdlDesignFiles)
import Hdl.Cdc (syncFF, pulseSync, syncEnabled)
import Hdl.Enabled (Enabled(..), enabled)

data Fast
instance KnownDom Fast where domId _ = DomId "clk_fast" 100000000 Rising ActiveHigh "rst_fast"
data Slow
instance KnownDom Slow where domId _ = DomId "clk_slow" 25000000  Rising ActiveHigh "rst_slow"

data CdcIn = CdcIn
    { lvl_in   :: Sig Fast Bool
    , pulse_in :: Sig Fast Bool
    , word_in  :: Sig Fast (Unsigned 8)
    , word_en  :: Sig Fast Bool
    } deriving (Generic, Named)

data CdcOut = CdcOut
    { lvl_out    :: Sig Slow Bool
    , pulse_out  :: Sig Slow Bool
    , word_out   :: Sig Slow (Unsigned 8)
    , word_valid :: Sig Slow Bool
    , word_ready :: Sig Fast Bool
    } deriving (Generic, Named)

body :: CdcIn -> NetM (CdcOut, ())
body CdcIn{ lvl_in = l, pulse_in = p, word_in = w, word_en = we } = do
    lo <- syncFF l                              -- Fast -> Slow level (2-FF)
    po <- pulseSync p                            -- Fast -> Slow pulse (toggle + edge)
    (rdy, wOut) <- syncEnabled (enabled we w)    -- Fast -> Slow Enabled word (handshake)
    pure (CdcOut { lvl_out = lo, pulse_out = po
                 , word_out = enData wOut, word_valid = enValid wOut
                 , word_ready = rdy }, ())

main :: IO ()
main = do
    (dir:_) <- getArgs
    createDirectoryIfMissing True dir
    let (_, _, design) = elaborateTop "cdc" body
    emitVhdlDesignFiles dir design
    putStrLn ("emitted cdc -> " ++ dir)
