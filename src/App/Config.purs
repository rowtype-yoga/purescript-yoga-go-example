-- | The service's settings, read from `config.yaml` into a typed record at startup. A missing or
-- | misspelled setting stops the service before it opens a port, with the line that's wrong.
module App.Config
  ( Config
  , configLayer
  ) where

import Prelude

import Data.Either (either)
import Data.Maybe (Maybe)
import Go.Config.YAML as YAML
import Go.FilePath (FilePath(..))
import Mog (liftEffect, throw)
import Yoga.HTTP.Mog (Host, Port)
import Mog.Layer (MogLayer, layer)

type Config =
  { server :: { host :: Host, port :: Port }
  , database :: { path :: String }
  , logging :: { level :: String, format :: String }
  , telemetry :: { service :: String, traces :: String, otlpEndpoint :: Maybe String }
  , auth :: { signingSecret :: String, tokenLifetimeMinutes :: Number }
  }

configLayer :: MogLayer () (configInvalid :: String) (config :: Config)
configLayer = layer do
  read <- YAML.readFile @Config (FilePath "config.yaml") # liftEffect
  config <- read # either (throw @"configInvalid" <<< show) pure
  pure { config }
