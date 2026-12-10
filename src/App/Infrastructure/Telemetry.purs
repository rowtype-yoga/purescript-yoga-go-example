-- | OpenTelemetry for the service: traces to stdout or an OTLP collector, as the config says, and
-- | metrics for Prometheus to scrape at `/metrics`. The layer flushes and shuts it all down when
-- | the service stops.
module App.Infrastructure.Telemetry
  ( telemetryLayer
  ) where

import Prelude

import App.Config (Config)
import Data.Either (Either, either)
import Data.Maybe (Maybe(..))
import Effect.Aff.Class (liftAff)
import Effect.Exception (error)
import Go.Error (GoError)
import Go.IO (IO, throwIO, toAff)
import Go.IO.Context (background)
import Go.OTel (Sampler(..), SpanExporter, batched, setup, shutdown)
import Go.OTel.Exporter.OTLPHttp as OTLP
import Go.OTel.Exporter.Stdout as Stdout
import Go.Prometheus (Prometheus)
import Go.Prometheus as Prometheus
import Yoga.Om as Om
import Yoga.Om.Layer (OmLayer, Scope, acquireRelease, makeLayer)

telemetryLayer :: OmLayer (scope :: Scope, config :: Config) () { prometheus :: Prometheus }
telemetryLayer = makeLayer do
  { config } <- Om.ask
  { prometheus } <- acquireRelease (startTelemetry config # toAff # liftAff) stopTelemetry
  pure { prometheus }
  where
  startTelemetry config = do
    prometheus <- Prometheus.new { runtime: true } >>= orThrow
    exporters <- spanExportersFor config.telemetry
    telemetry <- setup
      { service: config.telemetry.service
      , sampler: ParentBased AlwaysOn
      , spans: exporters
      , metrics: [ Prometheus.metricReader prometheus ]
      }
      {}
      >>= orThrow
    pure { prometheus, telemetry }

  stopTelemetry { telemetry } = shutdown background telemetry >>= orThrow # toAff

spanExportersFor :: { traces :: String, otlpEndpoint :: Maybe String | _ } -> IO (Array SpanExporter)
spanExportersFor { traces, otlpEndpoint } = case traces of
  "stdout" -> Stdout.spans { pretty: false } >>= orThrow <#> \exporter -> [ batched exporter ]
  "otlp" -> OTLP.spans (OTLP.defaultOptions { endpoint = otlpEndpoint, insecure = true }) >>= orThrow <#> \exporter -> [ batched exporter ]
  _ -> pure []

orThrow :: forall a. Either GoError a -> IO a
orThrow = either (throwIO <<< error <<< show) pure
