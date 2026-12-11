-- | The service, from the top: build its capabilities in layers, serve the REST and GraphQL APIs
-- | on one server with a trace per request, and stop cleanly on Ctrl-C or `kill`, releasing the
-- | layers last first.
module Main where

import Yoga.HTTP.Mog.Prelude

import App.Api.GraphQL as GraphQL
import App.Api.Rest (API, restHandlers)
import App.Api.Sessions (SESSIONS, sessionsLayer)
import App.Config (CONFIG, configLayer)
import App.Infrastructure.Clock (CLOCK, clockLayer)
import App.Infrastructure.Database (DATABASE, databaseLayer)
import App.Infrastructure.Logging (loggingLayer)
import App.Infrastructure.Telemetry (TELEMETRY, telemetryLayer)
import App.Posts.Repository (POSTS, sqlitePostRepository)
import App.Users.Repository (USERS, sqliteUserRepository)
import Data.Foldable (sequence_)
import Data.Time.Duration (Milliseconds(..))
import Data.Variant (match)
import Effect.Class.Console as Console
import Effect.Exception (message)
import Go.IO (launchIO_)
import Go.OS (ExitCode(..))
import Go.OS as OS
import Go.OS.Signal (shutdownGracefully)
import Go.Prometheus as Prometheus
import Prospero.GoHTTP (serveGraphQL)
import Yoga.HTTP.Mog (close, createServer, defaultServerOptions, listen, registerAPIWith, useMiddleware)
import Yoga.HTTP.Mog.Telemetry (tracing)

main :: Effect Unit
main = launchIO_ do
  outcome <- runLayers serviceLayers serve
  outcome # either reportFailure pure
  where
  serviceLayers = wireLayers
    { config: configLayer
    , goContext: backgroundContextLayer
    , logging: loggingLayer
    , telemetry: telemetryLayer
    , database: databaseLayer
    , clock: clockLayer
    , sessions: sessionsLayer
    , repositories: repositoriesLayer
    }

  reportFailure failure = liftEffect do
    Console.error ("the service stopped: " <> describe failure)
    OS.exit (ExitCode 1)

  describe = match
    { configInvalid: \problem -> "config.yaml: " <> problem
    , exception: message
    }

-- | The repositories, on the database the database layer opened.
repositoriesLayer :: MogLayer (DATABASE + ()) () (USERS + POSTS + ())
repositoriesLayer = layer do
  { database } <- ask
  pure { users: sqliteUserRepository database, posts: sqlitePostRepository database }

-- | What the service runs on, built by the layers above.
type Services = { | CONFIG + GO_CONTEXT + LOGGER + TELEMETRY + DATABASE + USERS + POSTS + CLOCK + SESSIONS + () }

serve :: forall err. Mog Services err Unit
serve = do
  { config, logger, prometheus, database, users, posts, clock, sessions } <- ask
  server <- createServer defaultServerOptions # mog
  sequence_
    ( [ useMiddleware tracing
      , registerAPIWith @API { users, posts, clock, logger, sessions, database } (restHandlers sessions)
      , serveGraphQL GraphQL.schema { users, posts, clock, logger }
      , takeOver @GET @"metrics" (const (Prometheus.metrics prometheus))
      ] <@> server
    )
    # mog
  address <- server # listen config.server # mog
  logInfo "listening" { host: config.server.host, port: address.port }
  stopped <- shutdownGracefully (Milliseconds 10000.0) (close server) # mog
  logInfo "server stopped" { how: show stopped }
