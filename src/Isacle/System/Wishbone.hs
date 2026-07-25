{-# LANGUAGE DataKinds           #-}
{-# LANGUAGE DeriveGeneric       #-}
{-# LANGUAGE DeriveAnyClass      #-}
{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE FlexibleInstances   #-}
{-# LANGUAGE StandaloneDeriving  #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE UndecidableInstances #-}
-- | Wishbone B4 __classic__ signalling bundles, with the standard signal names.
--
-- These are the port contract at the boundary between the SoC and a Wishbone
-- slave — generated or hand-authored.  A record's field names /are/ the emitted
-- VHDL port names (via 'Named'), so a hand-written slave whose entity declares
-- @wb_cyc_i@, @wb_stb_i@, … , @wb_dat_o@, @wb_ack_o@ matches this contract
-- pin-for-pin and can be dropped in with 'Isacle.System.SystemDSL.externEntity'.
--
-- Directions are named from the __slave's__ perspective (the @_i@/@_o@ suffix is
-- what the slave sees): @wb_cyc_i@ is an input to the slave, @wb_ack_o@ an output.
-- Classic handshake: the master asserts @cyc@+@stb@ and holds; the slave asserts
-- @ack@ for the cycle the transfer completes (a read's @dat_o@ valid alongside).
-- Wait states are the slave delaying @ack@.
module Isacle.System.Wishbone
    ( WbSlaveIn(..)
    , WbSlaveOut(..)
    , WbMasterOut(..)
    ) where

import Prelude (Bool)
import GHC.Generics (Generic)

import Hdl.Sig    (Sig, HdlType, KnownDom)
import Hdl.Types  (Named, Clock, Reset)

-- | Signals a Wishbone master drives __into__ a slave (slave inputs), including
-- the slave's clock and reset — a Wishbone slave is synchronous, so its clock and
-- reset are part of the port contract.  'Clock'/'Reset' fields bind to domain
-- @dom@'s clock/reset; the remaining fields are data.
data WbSlaveIn dom addr dat = WbSlaveIn
    { wb_clk_i :: Clock dom      -- ^ slave clock (binds to @dom@'s clock)
    , wb_rst_i :: Reset dom      -- ^ slave reset (binds to @dom@'s reset)
    , wb_cyc_i :: Sig dom Bool   -- ^ bus cycle in progress
    , wb_stb_i :: Sig dom Bool   -- ^ this slave is strobed (address-selected)
    , wb_we_i  :: Sig dom Bool   -- ^ 1 = write, 0 = read
    , wb_adr_i :: Sig dom addr   -- ^ transaction address
    , wb_dat_i :: Sig dom dat    -- ^ write data (master → slave)
    } deriving Generic

deriving instance (KnownDom dom, HdlType addr, HdlType dat)
    => Named (WbSlaveIn dom addr dat)

-- | Signals a Wishbone slave drives __back__ to the master (slave outputs).
data WbSlaveOut dom dat = WbSlaveOut
    { wb_dat_o :: Sig dom dat    -- ^ read data (slave → master), valid with @ack@
    , wb_ack_o :: Sig dom Bool   -- ^ transfer complete this cycle
    } deriving Generic

deriving instance (KnownDom dom, HdlType dat)
    => Named (WbSlaveOut dom dat)

-- | The master-side drive an interconnect hands to a slave attachment point — the
-- same payload as 'WbSlaveIn', named from the master's perspective.  Not a port
-- bundle itself; it is the plain carrier returned by
-- 'Isacle.System.SystemDSL.attachSlave' so the caller can feed a slave (a
-- generated one, or a foreign block's 'WbSlaveIn').
data WbMasterOut dom addr dat = WbMasterOut
    { wbmCyc :: Sig dom Bool
    , wbmStb :: Sig dom Bool
    , wbmWe  :: Sig dom Bool
    , wbmAdr :: Sig dom addr
    , wbmDat :: Sig dom dat
    }
