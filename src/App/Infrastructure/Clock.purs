-- | What time it is, as a capability, so the services can be tested with a clock that stands
-- | still.
module App.Infrastructure.Clock
  ( Clock
  , CLOCK
  , clockLayer
  , systemClock
  , stoppedAt
  ) where

import Mog.Prelude

import Data.DateTime.Instant (Instant)
import Effect.Now (now)

type Clock = { now :: Effect Instant }

type CLOCK r = (clock :: Clock | r)

clockLayer :: MogLayer () () (CLOCK + ())
clockLayer = layer (pure { clock: systemClock })

systemClock :: Clock
systemClock = { now }

stoppedAt :: Instant -> Clock
stoppedAt instant = { now: pure instant }
