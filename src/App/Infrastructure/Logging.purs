-- | One slog logger for the whole service, as the config asks for it: text for people, JSON for
-- | a log pipeline. Everything logs through `Mog.Slog`, which takes it from the context and adds
-- | the trace and span ids.
module App.Infrastructure.Logging
  ( loggingLayer
  ) where

import Mog.Prelude

import App.Config (CONFIG)
import Go.Log.Slog (Format(..), Level(..), Output(..))
import Go.Log.Slog as Slog

loggingLayer :: MogLayer (CONFIG + ()) () (LOGGER + ())
loggingLayer = layer do
  { config } <- ask
  logger <- Slog.newLogger (optionsFor config.logging) # mog
  pure { logger }
  where
  optionsFor { level, format } =
    { level: levelNamed level, format: formatNamed format, output: Stdout, timestamps: true }

  levelNamed = case _ of
    "debug" -> Debug
    "warn" -> Warn
    "error" -> Error
    _ -> Info

  formatNamed = case _ of
    "json" -> JSON
    _ -> Text
