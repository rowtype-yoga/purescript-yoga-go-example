-- | What time it is, as a capability, so the services can be tested with a clock that stands
-- | still.
module App.Infrastructure.Clock
  ( Clock
  , clockLayer
  , systemClock
  , stoppedAt
  ) where

import Prelude

import Data.DateTime.Instant (Instant)
import Effect (Effect)
import Effect.Now (now)
import Yoga.Om.Layer (OmLayer, Scope, makeLayer)

type Clock = { now :: Effect Instant }

clockLayer :: OmLayer (scope :: Scope) () { clock :: Clock }
clockLayer = makeLayer (pure { clock: systemClock })

systemClock :: Clock
systemClock = { now }

stoppedAt :: Instant -> Clock
stoppedAt instant = { now: pure instant }
