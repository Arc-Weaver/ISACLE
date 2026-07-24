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
    , syncWord
    , syncEnabled
    ) where

import Prelude (Bool(..), Int, Num, max, subtract, (<=), otherwise, (>>=), pure)

import Hdl.Types   (KnownDom, HdlType, sigBwXor, sigNot, (.&&.), (.||.))
import Hdl.Monad   (Hdl(..))
import Hdl.Enabled (Enabled(..))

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

-- | A multi-bit /data/ synchroniser using a four-phase req\/ack handshake.  The
-- data bus itself crosses on a bare 'Hdl.Monad.forceConnect' — no per-bit flop —
-- and is safe because the handshake holds it stable in the source domain for the
-- whole time the destination samples it.  Only the two /control/ bits (req, ack)
-- are true CDC crossings, and each rides a 'syncFF'.
--
-- Protocol: raise @en@ (a level) to hand off @dataIn@ whenever @ready@ is high;
-- the word is captured, carried across, and re-emitted in the destination domain
-- with a one-cycle @valid@ pulse.  While a transfer is in flight @ready@ is low
-- (one word in flight at a time — this is a handshake, not a FIFO), so it is best
-- for occasional/slow-moving values (config words, status), not per-cycle streams.
syncWord
    :: forall s m d1 d2 a. (Hdl s m, HdlType a, Num a, KnownDom d1, KnownDom d2)
    => s d1 a          -- ^ data to send (source domain)
    -> s d1 Bool       -- ^ send enable — hand off @dataIn@ while @ready@ is high
    -> m ( s d1 Bool   -- ^ ready: the source may issue a new word this cycle
         , s d2 a       -- ^ data out, held in the destination domain
         , s d2 Bool )  -- ^ valid: one-cycle pulse when @data out@ updates
syncWord dataIn en = do
    rec
        -- Source domain (d1): latch the word and run the req side of the handshake.
        let ready   = sigNot reqReg .&&. sigNot ackD1          -- idle: no req, no ack
            latchEn = ready .&&. en                            -- accept a new word
            -- set on hand-off, hold until acknowledged, then clear:
            reqNext = (latchEn .||. reqReg) .&&. sigNot (reqReg .&&. ackD1)
        dataReg <- registerEn (0 :: a) latchEn dataIn          -- held stable until acked
        reqReg  <- register False reqNext
        ackD1   <- syncFF ackD2                                -- ack: d2 -> d1

        -- Destination domain (d2): see req, sample the (stable) data, ack back.
        reqD2   <- syncFF reqReg                               -- req: d1 -> d2
        reqD2d  <- register False reqD2
        dataX   <- forceConnect dataReg                        -- raw data bus into d2
        let reqRise = reqD2 .&&. sigNot reqD2d                 -- capture edge
        outReg  <- registerEn (0 :: a) reqRise dataX           -- capture the word
        -- 'valid' trails the capture by one cycle so it coincides with @outReg@
        -- holding the new word (@outReg@ is registered — updates the edge after
        -- @reqRise@), not the cycle @reqRise@ is asserted (when @outReg@ is stale).
        validOut <- register False reqRise
        ackD2    <- register False reqD2                       -- ack follows req (4-phase)
    pure (ready, outReg, validOut)

-- | Cross an 'Enabled' signal between clock domains — the 'syncWord' handshake in
-- 'Enabled' terms.  The source strobe ('enValid') hands the word off (when
-- @ready@); the destination sees it as an 'Enabled' whose 'enValid' is the
-- one-cycle delivery pulse.
syncEnabled
    :: forall s m d1 d2 a. (Hdl s m, HdlType a, Num a, KnownDom d1, KnownDom d2)
    => Enabled s d1 a          -- ^ producer in the source domain
    -> m ( s d1 Bool           -- ^ ready: the source may issue a new word
         , Enabled s d2 a )     -- ^ the word re-emitted in the destination domain
syncEnabled (Enabled en d) = do
    (ready, dout, v) <- syncWord d en
    pure (ready, Enabled v dout)
