# yoga-go-example

A small blog service in PureScript that compiles to one Go binary. It's here to show what a
service looks like when it's written in layers with `Mog`, Om on Go: REST and GraphQL on one
server, structured logs that name their trace, OpenTelemetry traces and metrics, a SQLite
database, and JWT sessions with argon2id passwords.

```bash
googoo run          # reads config.yaml, creates blog.db, listens on :8080
googoo test         # the domain rules, against in-memory repositories
```

```bash
curl -X POST localhost:8080/users -H 'content-type: application/json' \
  -d '{"email":"ada@example.com","displayName":"Ada","password":"correct horse"}'
TOKEN=$(curl -s -X POST localhost:8080/sessions -H 'content-type: application/json' \
  -d '{"email":"ada@example.com","password":"correct horse"}' | jq -r .token)
curl -X POST localhost:8080/posts -H "Authorization: Bearer $TOKEN" -H 'content-type: application/json' \
  -d '{"title":"Hello, Go","body":"PureScript all the way down."}'
curl localhost:8080/graphql -H 'content-type: application/json' \
  -d '{"query":"{ user(id: 1) { displayName posts { title } } }"}'
curl localhost:8080/metrics
```

## The layers, top down

### Main: wiring

`Main` says what the service is made of and lets `wireLayers` work out the order: the config
first, then everything that reads it.

```purescript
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
```

When the service stops, the layers close in reverse: the database closes and the telemetry
flushes its last spans. `serve` puts the APIs on one server and waits for Ctrl-C or `kill`:

```purescript
  liftEffect do
    useMiddleware tracing server
    registerAPIWith @API { users, posts, clock, logger, sessions, database } (restHandlers sessions) server
    serveGraphQL GraphQL.schema { users, posts, clock, logger } server
    addTakeOver "GET" "/metrics" (const (Prometheus.metrics prometheus)) server
  ...
  stopped <- shutdownGracefullyAff (Milliseconds 10000.0) (closeAff server)
```

### API: routes and handlers

Each route is a type, and each handler reads like what the route does. A service error becomes
an answer only where the handler names it; any other one is a 500.

```purescript
type SignUp = Route POST "users"
  { body :: JSON { email :: Email, displayName :: DisplayName, password :: String } }
  (created :: { body :: User }, conflict :: Problem)

signUp :: Handler SignUp RestContext
signUp = handle do
  { body: { email, displayName, password } } <- ask
  user <- Users.register { email, displayName, password: Password password }
    # catch @"emailTaken" \_ -> reject @"conflict" { error: "that email is already registered" }
  respond @"created" user
```

Publishing needs a login; the bearer middleware checks the token and hands over its claims:

```purescript
  , publishPost: authenticated @Claims sessions.verifier { audience } publishPost
```

GraphQL (`App.Api.GraphQL`) reads through the same services, so the rules and the logs don't
depend on how a client asks.

### Services: the rules

A service function is a `Mog`: it takes what it needs from its context, and its type lists the
ways it can fail.

```purescript
register :: forall r err. Registration -> Mog (UsersContext r) (emailTaken :: Email | err) User
register { email, displayName, password } = withSpan "register user" { email } do
  { users } <- ask
  alreadyRegistered <- users.findByEmail email # liftIO
  when (isJust alreadyRegistered) (throw @"emailTaken" email)
  passwordHash <- hashPassword password # liftEffect
  user <- users.insert { email, displayName, passwordHash } # liftIO
  logUserRegistered user
  increment registrations {}
  pure user
```

### Logging

`Mog.Slog` logs with the logger from the context and adds the trace and span ids, so a log
line and its trace find each other. Each domain has its own sentences:

```purescript
logUserRegistered user = logInfo "user registered" { user: user.id, email: user.email }
logLoginFailed email = logWarn "login failed" { email }
```

`withLogFields` adds fields to every line inside it:

```purescript
publish { author, title, body } = withSpan "publish post" { author } $ withLogFields { author } do
  ...
  logPostPublished post        -- also carries author=1
```

```
level=INFO msg="user registered" trace_id=a8d3af37… span_id=e2e59ef1… email=ada@example.com user=1
level=WARN msg="login failed" trace_id=7fc73f0d… span_id=46ae4734… email=ada@example.com
level=INFO msg="post published" author=1 trace_id=4bf92f35… span_id=ed5aca35… post=1 title="Hello, Go"
```

Domain values are newtypes, and each one is a log field, a span attribute and JSON by deriving:

```purescript
newtype UserId = UserId Int

derive newtype instance Loggable UserId
derive newtype instance ToAttributeValue UserId
derive newtype instance WriteForeign UserId
```

### Repositories

A repository is a record of functions. The service runs with the SQLite one; the tests run with
the in-memory one, so they need no database.

```purescript
type UserRepository =
  { findById :: UserId -> IO (Maybe User)
  , findByEmail :: Email -> IO (Maybe StoredUser)
  , insert :: NewUser -> IO User
  }
```

### Infrastructure

`App.Infrastructure` holds one layer each for the logger, the telemetry, the database and the
clock, and `App.Config` reads `config.yaml` into a typed record.

## Tracing

Each request gets a span named after its route (`POST /posts`) that continues the caller's
`traceparent`; the services' `withSpan`s nest under it. By default the spans go to stdout. Set
`telemetry.traces: otlp` and start Jaeger to see them in a UI:

```bash
docker compose up -d       # Jaeger at http://localhost:16686, OTLP on :4318
```

## Before publishing

The `extraPackages` take Mog, yoga-go-http-om and prospero from local paths. They go back to git
tags once those are released.
