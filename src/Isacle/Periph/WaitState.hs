{-# LANGUAGE RecursiveDo         #-}
{-# LANGUAGE DataKinds           #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | A read-only wait-state slave — the minimal /stalling/ peripheral, for
-- exercising a wait-state bus (e.g. 'Isacle.System.BusArch.Wishbone').
--
-- A read of offset 0 asserts 'assertStall' for @n@ cycles, then returns @n@.  The
-- returned value is only valid once the stall clears, so a master that ignored
-- stall would sample the early (wrong) value — which is exactly what makes it a
-- discriminating end-to-end test of the wait-state handshake.
module Isacle.Periph.WaitState
    ( WaitState
    , waitStateDef
    ) where

import Prelude
import Data.Kind (Type)

import Hdl.Monad (Hdl, registerEn)
import Hdl.Sig
import Isacle.System.Periph

-- | Peripheral kind tag.
data WaitState

-- | @waitStateDef n@ — a slave whose read of offset 0 takes @n@ wait states and
-- then reads @n@.  Being an 'assertStall' user makes it a stalling slave.
waitStateDef
    :: forall (dom :: Type) dat m.
       (Hdl Sig m, KnownDom dom, HdlType dat, Num dat)
    => Int
    -> PeriphDef WaitState (Sig dom) m dat ()
waitStateDef n = mdo
    -- A transaction targeting our register holds its request across the wait, so
    -- @sel@ stays high while the counter climbs to @n@.
    sel <- readSelected 0
    cnt <- liftHdl (registerEn (0 :: dat) sel cntNext)
    let done    = sigNot (cnt .<. fromInteger (fromIntegral n))   -- cnt >= n
        cntNext = mux done 0 (cnt + 1)                            -- reset once complete
    assertStall (sel .&&. sigNot done)   -- hold the master until the wait elapses
    onRead 0 cnt                         -- settled read value (= n when the stall clears)
