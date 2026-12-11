-- | The service's settings, read from `config.yaml` into a typed record at startup. A missing or
-- | misspelled setting stops the service before it opens a port, with the line that's wrong.
module App.Config
  ( Config
  , CONFIG
  , CONFIG_INVALID
  , configLayer
  ) where

import Mog.Prelude

import Go.Config.YAML as YAML
import Go.FilePath (FilePath(..))
import Yoga.HTTP.Mog (Host, Port)

type Config =
  { server :: { host :: Host, port :: Port }
  , database :: { path :: String }
  , logging :: { level :: String, format :: String }
  , telemetry :: { service :: String, traces :: String, otlpEndpoint :: Maybe String }
  , auth :: { signingSecret :: String, tokenLifetimeMinutes :: Number, cookieSecret :: String, secureCookies :: Boolean }
  }

type CONFIG r = (config :: Config | r)

type CONFIG_INVALID r = (configInvalid :: String | r)

configLayer :: MogLayer () (CONFIG_INVALID + ()) (CONFIG + ())
configLayer = layer do
  read <- YAML.readFile @Config (FilePath "config.yaml") # mog
  config <- read # either invalid pure
  pure { config }
  where
  invalid problem = throw { configInvalid: show problem }
