-- | The service, from the top: build its capabilities in layers, serve the REST and GraphQL APIs
-- | on one server with a trace per request, and stop cleanly on Ctrl-C or `kill`.
module Main where

import Prelude

import App.Api.GraphQL as GraphQL
import App.Api.Rest (API, restHandlers)
import App.Api.Sessions (Sessions, sessionsLayer)
import App.Config (Config, configLayer)
import App.Infrastructure.Clock (Clock, clockLayer)
import App.Infrastructure.Database (Database, databaseLayer)
import App.Infrastructure.Logging (loggingLayer)
import App.Infrastructure.Telemetry (telemetryLayer)
import App.Posts.Repository (PostRepository, sqlitePostRepository)
import App.Users.Repository (UserRepository, sqliteUserRepository)
import Data.Newtype (un)
import Data.Time.Duration (Milliseconds(..))
import Effect (Effect)
import Effect.Aff (Aff, launchAff_)
import Effect.Class (liftEffect)
import Go.Log.Slog (Logger)
import Go.Log.Slog as Slog
import Go.OS.Signal (shutdownGracefullyAff)
import Go.Prometheus (Prometheus)
import Go.Prometheus as Prometheus
import Prospero.GoHTTP (serveGraphQL)
import Yoga.Go.HTTP.Om (Host(..), Port(..), addTakeOver, closeAff, createServer, defaultServerOptions, listenAff, registerAPIWith, useMiddleware)
import Yoga.Go.HTTP.Om.Telemetry (tracing)
import Yoga.Om as Om
import Yoga.Om.Layer (OmLayer, Scope, makeLayer, wireLayers, withScoped)

main :: Effect Unit
main = launchAff_ (withScoped serviceLayers serve)
  where
  serviceLayers = wireLayers
    { config: configLayer
    , logging: loggingLayer
    , telemetry: telemetryLayer
    , database: databaseLayer
    , clock: clockLayer
    , sessions: sessionsLayer
    , repositories: repositoriesLayer
    }

-- | The repositories, on the database the database layer opened.
repositoriesLayer :: OmLayer (scope :: Scope, database :: Database) () { users :: UserRepository, posts :: PostRepository }
repositoriesLayer = makeLayer do
  { database } <- Om.ask
  pure { users: sqliteUserRepository database, posts: sqlitePostRepository database }

-- | What the service runs on, built by the layers above.
type Services r =
  { config :: Config
  , logger :: Logger
  , prometheus :: Prometheus
  , database :: Database
  , users :: UserRepository
  , posts :: PostRepository
  , clock :: Clock
  , sessions :: Sessions
  | r
  }

serve :: forall r. Services r -> Aff Unit
serve { config, logger, prometheus, database, users, posts, clock, sessions } = do
  server <- createServer defaultServerOptions # liftEffect
  liftEffect do
    useMiddleware tracing server
    registerAPIWith @API { users, posts, clock, logger, sessions, database } (restHandlers sessions) server
    serveGraphQL GraphQL.schema { users, posts, clock, logger } server
    addTakeOver "GET" "/metrics" (const (Prometheus.metrics prometheus)) server
  address <- listenAff { host: Host config.server.host, port: Port config.server.port } server
  Slog.info logger "listening" { host: config.server.host, port: un Port address.port }
  stopped <- shutdownGracefullyAff (Milliseconds 10000.0) (closeAff server)
  Slog.info logger "stopped" { how: show stopped }
