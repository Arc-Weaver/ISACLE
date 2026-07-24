{-# LANGUAGE RecursiveDo         #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE FlexibleContexts    #-}
-- | Clock-domain-crossing (CDC) synchroniser primitives.
--
-- These are the /safe/ way to move a signal between clock domains.  The raw
-- crossing itself is 'Hdl.Monad.forceConnect' — a bare relabel of the net from
-- one domain to another, with no logic and therefore no metastability protection.
-- Each primitive here uses 'forceConnect' for that physical hop and then adds the
-- destination-domain registers that make the crossing safe, so design code never
-- calls 'forceConnect' directly.
--
-- What these do NOT do: multi-bit /data/ buses cannot be crossed by bit-banging
-- each wire through 'syncFF' (the bits would resolve on different cycles).  Use a
-- handshake or an async FIFO for a word — 'pulseSync' plus a held data register,
-- or dedicated IP.
module Hdl.Cdc
    ( syncFF
    , syncFFn
    , pulseSync
    ) where

import Prelude (Bool(..), Int, max, subtract, (<=), otherwise, (>>=), pure)

import Hdl.Types (KnownDom, sigBwXor)
import Hdl.Monad (Hdl(..))

-- | An @n@-flop bit synchroniser: bring a one-bit /level/ from domain @d1@ into
-- domain @d2@ through a chain of @n@ (minimum 1, typically 2) registers clocked in
-- @d2@.  The first flop may go metastable on the crossing; the rest give it time
-- to resolve.  For a single-cycle pulse use 'pulseSync' instead — a level that is
-- high for only one @d1@ cycle can be missed or stretched by the destination.
syncFFn :: forall s m d1 d2. (Hdl s m, KnownDom d2)
        => Int              -- ^ number of synchroniser flops (clamped to >= 1)
        -> s d1 Bool        -- ^ level in the source domain
        -> m (s d2 Bool)    -- ^ synchronised level in the destination domain
syncFFn n src = do
    raw <- forceConnect src            -- the physical crossing (unsynchronised)
    let chain :: Int -> s d2 Bool -> m (s d2 Bool)
        chain k sig
            | k <= 1    = register False sig
            | otherwise = register False sig >>= chain (subtract 1 k)
    chain (max 1 n) raw

-- | The common two-flop bit synchroniser (@'syncFFn' 2@).
syncFF :: (Hdl s m, KnownDom d2) => s d1 Bool -> m (s d2 Bool)
syncFF = syncFFn 2

-- | A pulse (single-cycle strobe) synchroniser.  A one-cycle pulse in @d1@ becomes
-- exactly one one-cycle pulse in @d2@, regardless of the clock ratio — a plain
-- level synchroniser cannot do this (a fast-to-slow pulse would be dropped, a
-- slow-to-fast one stretched).
--
-- Mechanism: a toggle flip-flop in @d1@ flips on each input pulse; the toggle
-- /level/ crosses safely via 'syncFF'; an edge detector in @d2@ turns each toggle
-- transition back into a one-cycle pulse.
pulseSync :: forall s m d1 d2. (Hdl s m, KnownDom d1, KnownDom d2)
          => s d1 Bool      -- ^ one-cycle pulse in the source domain
          -> m (s d2 Bool)  -- ^ one-cycle pulse in the destination domain
pulseSync pin = do
    rec tog <- register False (tog `sigBwXor` pin)   -- toggle in d1 on each input pulse
    synced  <- syncFF tog                             -- cross the toggle level to d2
    delayed <- register False synced                  -- d2 one-cycle delay
    pure (synced `sigBwXor` delayed)                  -- edge -> single d2 pulse
