-- | OpenTelemetry for the service: traces to stdout or an OTLP collector, as the config says, and
-- | metrics for Prometheus to scrape at `/metrics`. The layer flushes and shuts it all down when
-- | the service stops.
module App.Infrastructure.Telemetry
  ( TELEMETRY
  , telemetryLayer
  ) where

import Mog.Prelude

import App.Config (CONFIG)
import Effect.Exception (error)
import Go.Error (GoError)
import Go.IO (throwIO)
import Go.IO.Context (background)
import Go.OTel (Sampler(..), SpanExporter, Telemetry, batched, setup, shutdown)
import Go.OTel.Exporter.OTLPHttp as OTLP
import Go.OTel.Exporter.Stdout as Stdout
import Go.Prometheus (Prometheus)
import Go.Prometheus as Prometheus

type TELEMETRY r = (prometheus :: Prometheus, telemetry :: Telemetry | r)

telemetryLayer :: MogLayer (CONFIG + LOGGER + GO_CONTEXT + ()) () (TELEMETRY + ())
telemetryLayer = scopedLayer startTelemetry stopTelemetry
  where
  startTelemetry = do
    { config } <- ask
    started <- mog do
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
    logInfo "telemetry started" { traces: config.telemetry.traces }
    pure started

  stopTelemetry { telemetry } = do
    shutdown background telemetry >>= orThrow # mog
    logInfo "telemetry flushed" {}

spanExportersFor :: forall r. { traces :: String, otlpEndpoint :: Maybe String | r } -> IO (Array SpanExporter)
spanExportersFor { traces, otlpEndpoint } = case traces of
  "stdout" -> Stdout.spans { pretty: false } >>= orThrow <#> \exporter -> [ batched exporter ]
  "otlp" -> OTLP.spans (OTLP.defaultOptions { endpoint = otlpEndpoint, insecure = true }) >>= orThrow <#> \exporter -> [ batched exporter ]
  _ -> pure []

orThrow :: forall a. Either GoError a -> IO a
orThrow = either (throwIO <<< error <<< show) pure
