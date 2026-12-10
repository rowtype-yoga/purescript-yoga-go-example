-- | The service, from the top: build its capabilities in layers, serve the REST and GraphQL APIs
-- | on one server with a trace per request, and stop cleanly on Ctrl-C or `kill`, releasing the
-- | layers last first.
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
import Data.Either (either)
import Data.Newtype (un)
import Data.Time.Duration (Milliseconds(..))
import Data.Variant as Variant
import Effect (Effect)
import Effect.Class.Console as Console
import Effect.Exception (message)
import Type.Proxy (Proxy(..))
import Go.OTel (Telemetry)
import Effect.Ref (Ref)
import Go.IO (launchIO_)
import Go.IO.Context (Context)
import Go.Log.Slog (Logger)
import Go.OS (ExitCode(..))
import Go.OS as OS
import Go.OS.Signal (shutdownGracefully)
import Go.Prometheus (Prometheus)
import Go.Prometheus as Prometheus
import Mog (Mog, ask, liftEffect, liftIO)
import Mog.Layer (MogLayer, backgroundContextLayer, layer, runLayers, wireLayers)
import Mog.Slog (logInfo)
import Prospero.GoHTTP (serveGraphQL)
import Yoga.Go.HTTP.Om (Host(..), Port(..), addTakeOver, close, createServer, defaultServerOptions, listen, registerAPIWith, useMiddleware)
import Yoga.Go.HTTP.Om.Telemetry (tracing)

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

  describe = Variant.on (Proxy :: Proxy "configInvalid") (\problem -> "config.yaml: " <> problem)
    (Variant.on (Proxy :: Proxy "exception") message Variant.case_)

-- | The repositories, on the database the database layer opened.
repositoriesLayer :: MogLayer (database :: Database) () (users :: UserRepository, posts :: PostRepository)
repositoriesLayer = layer do
  { database } <- ask
  pure { users: sqliteUserRepository database, posts: sqlitePostRepository database }

-- | What the service runs on, built by the layers above.
type Services =
  { config :: Config
  , goContext :: Ref Context
  , logger :: Logger
  , prometheus :: Prometheus
  , database :: Database
  , users :: UserRepository
  , posts :: PostRepository
  , clock :: Clock
  , sessions :: Sessions
  , telemetry :: Telemetry
  }

serve :: forall err. Mog Services err Unit
serve = do
  { config, logger, prometheus, database, users, posts, clock, sessions } <- ask
  server <- createServer defaultServerOptions # liftEffect
  liftEffect do
    useMiddleware tracing server
    registerAPIWith @API { users, posts, clock, logger, sessions, database } (restHandlers sessions) server
    serveGraphQL GraphQL.schema { users, posts, clock, logger } server
    addTakeOver "GET" "/metrics" (const (Prometheus.metrics prometheus)) server
  address <- listen { host: Host config.server.host, port: Port config.server.port } server # liftIO
  logInfo "listening" { host: config.server.host, port: un Port address.port }
  stopped <- shutdownGracefully (Milliseconds 10000.0) (close server) # liftIO
  logInfo "server stopped" { how: show stopped }
