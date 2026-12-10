-- | The service's settings, read from `config.yaml` into a typed record at startup. A missing or
-- | misspelled setting stops the service before it opens a port, with the line that's wrong.
module App.Config
  ( Config
  , configLayer
  ) where

import Prelude

import Data.Either (either)
import Data.Maybe (Maybe)
import Effect.Class (liftEffect)
import Effect.Exception (throw)
import Go.Config.YAML as YAML
import Go.FilePath (FilePath(..))
import Yoga.Om.Layer (OmLayer, Scope, makeLayer)

type Config =
  { server :: { host :: String, port :: Int }
  , database :: { path :: String }
  , logging :: { level :: String, format :: String }
  , telemetry :: { service :: String, traces :: String, otlpEndpoint :: Maybe String }
  , auth :: { signingSecret :: String, tokenLifetimeMinutes :: Number }
  }

configLayer :: OmLayer (scope :: Scope) () { config :: Config }
configLayer = makeLayer do
  config <- YAML.readFile @Config (FilePath "config.yaml") >>= either failToStart pure # liftEffect
  pure { config }
  where
  failToStart problem = throw ("config.yaml: " <> show problem)
