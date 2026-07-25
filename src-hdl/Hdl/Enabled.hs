{-# LANGUAGE DataKinds            #-}
{-# LANGUAGE DeriveGeneric        #-}
{-# LANGUAGE FlexibleContexts     #-}
{-# LANGUAGE FlexibleInstances    #-}
{-# LANGUAGE StandaloneDeriving   #-}
{-# LANGUAGE ScopedTypeVariables  #-}
{-# LANGUAGE UndecidableInstances #-}
-- | An /enabled/ signal: a data value paired with a one-bit @valid@ strobe.  The
-- value is only meaningful on the cycles @valid@ is high — the standard shape for
-- "here is a word, now" producers (a decoded bus read, a UART byte, a CDC
-- handoff, an FSM result).
--
-- It is parametric over the signal backend @s@, so it works in the abstract
-- 'Hdl.Types.Signal' surface and, at @s = 'Hdl.Sig.Sig'@, is a 'Named' port
-- bundle (its fields become the @valid@ / @data@ ports).
module Hdl.Enabled
    ( Enabled(..)
    , enabled
    , mapE
    , gate
    ) where

import Prelude (Bool)
import GHC.Generics (Generic)

import Hdl.Sig   (Sig)
import Hdl.Types (Signal, Named, KnownDom, HdlType, (.&&.))

-- | A value @'enData'@ qualified by a @'enValid'@ strobe.
data Enabled s dom a = Enabled
    { enValid :: s dom Bool   -- ^ high on cycles the value is meaningful
    , enData  :: s dom a      -- ^ the payload (valid only when 'enValid')
    } deriving Generic

-- | At the concrete backend an 'Enabled' is a port bundle (@valid@ + data ports).
deriving instance (KnownDom dom, HdlType a) => Named (Enabled Sig dom a)

-- | Construct an enabled signal from its strobe and payload.
enabled :: s dom Bool -> s dom a -> Enabled s dom a
enabled = Enabled

-- | Transform the payload, keeping the same strobe.
mapE :: (s dom a -> s dom b) -> Enabled s dom a -> Enabled s dom b
mapE f (Enabled v d) = Enabled v (f d)

-- | Further qualify the strobe with an extra condition (@valid && cond@).
gate :: Signal s => s dom Bool -> Enabled s dom a -> Enabled s dom a
gate cond (Enabled v d) = Enabled (v .&&. cond) d
