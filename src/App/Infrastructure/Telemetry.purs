-- | OpenTelemetry for the service: traces to stdout or an OTLP collector, as the config says, and
-- | metrics for Prometheus to scrape at `/metrics`. The layer flushes and shuts it all down when
-- | the service stops.
module App.Infrastructure.Telemetry
  ( telemetryLayer
  ) where

import Prelude

import App.Config (Config)
import Data.Either (Either, either)
import Data.Maybe (Maybe)
import Effect.Exception (error)
import Effect.Ref (Ref)
import Go.Error (GoError)
import Go.IO (IO, throwIO)
import Go.IO.Context (Context, background)
import Go.Log.Slog (Logger)
import Go.OTel (Sampler(..), SpanExporter, Telemetry, batched, setup, shutdown)
import Go.OTel.Exporter.OTLPHttp as OTLP
import Go.OTel.Exporter.Stdout as Stdout
import Go.Prometheus (Prometheus)
import Go.Prometheus as Prometheus
import Mog (ask, liftIO)
import Mog.Layer (MogLayer, scopedLayer)
import Mog.Slog (logInfo)

telemetryLayer :: MogLayer (config :: Config, logger :: Logger, goContext :: Ref Context) () (prometheus :: Prometheus, telemetry :: Telemetry)
telemetryLayer = scopedLayer startTelemetry stopTelemetry
  where
  startTelemetry = do
    { config } <- ask
    prometheus <- Prometheus.new { runtime: true } >>= orThrow # liftIO
    exporters <- spanExportersFor config.telemetry # liftIO
    telemetry <- setup
      { service: config.telemetry.service
      , sampler: ParentBased AlwaysOn
      , spans: exporters
      , metrics: [ Prometheus.metricReader prometheus ]
      }
      {}
      >>= orThrow
      # liftIO
    logInfo "telemetry started" { traces: config.telemetry.traces }
    pure { prometheus, telemetry }

  stopTelemetry { telemetry } = do
    shutdown background telemetry >>= orThrow # liftIO
    logInfo "telemetry flushed" {}

spanExportersFor :: forall r. { traces :: String, otlpEndpoint :: Maybe String | r } -> IO (Array SpanExporter)
spanExportersFor { traces, otlpEndpoint } = case traces of
  "stdout" -> Stdout.spans { pretty: false } >>= orThrow <#> \exporter -> [ batched exporter ]
  "otlp" -> OTLP.spans (OTLP.defaultOptions { endpoint = otlpEndpoint, insecure = true }) >>= orThrow <#> \exporter -> [ batched exporter ]
  _ -> pure []

orThrow :: forall a. Either GoError a -> IO a
orThrow = either (throwIO <<< error <<< show) pure
