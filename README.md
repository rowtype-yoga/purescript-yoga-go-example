# yoga-go-example

A small blog service in PureScript that compiles to one Go binary. It's here to show what a
service looks like when it's written in layers with `Mog`, Om on Go: REST and GraphQL on one
server, structured logs that name their trace, OpenTelemetry traces and metrics, a SQLite
database, and JWT sessions with argon2id passwords.

```bash
googoo run          # reads config.yaml, creates blog.db, listens on :8080
googoo test         # the domain rules, against in-memory repositories
```

You need googoo 0.1.19-go.6 or newer (`brew install i-am-the-slime/tap/googoo`) and Go 1.27.

Every module opens with one import, `Mog.Prelude` (or `Yoga.HTTP.Mog.Prelude` for handlers), plus its
own domain's modules:

```purescript
module App.Users.Service where

import Mog.Prelude

import App.Users.Log (logLoginFailed, logUserRegistered)
import App.Users.Repository (USERS)
import App.Users.Types (Credentials, Email, Registration, User, UserId)
import Go.Crypto.Password (hashPassword, verifyPassword)
```

```bash
curl -X POST localhost:8080/users -H 'content-type: application/json' \
  -d '{"email":"ada@example.com","displayName":"Ada","password":"correct horse"}'
curl -c cookies -X POST localhost:8080/sessions -H 'content-type: application/json' \
  -d '{"email":"ada@example.com","password":"correct horse"}'   # sets the session cookie, answers a token too
curl -b cookies -X POST localhost:8080/posts -H 'content-type: application/json' \
  -d '{"title":"Hello, Go","body":"PureScript all the way down."}'
curl localhost:8080/users
curl localhost:8080/posts
curl -b cookies -X DELETE localhost:8080/posts/1   # only the author may
curl -b cookies -c cookies -X DELETE localhost:8080/sessions   # logs out
curl localhost:8080/graphql -H 'content-type: application/json' \
  -d '{"query":"{ users { displayName posts { title } } }"}'
curl localhost:8080/graphql -H 'content-type: application/json' \
  -d '{"query":"{ posts { title author { displayName posts { title } } } }"}'
curl localhost:8080/metrics
```

Open http://127.0.0.1:8080/graphql in a browser to try the GraphQL API in Apollo Sandbox (it loads from jsDelivr and Apollo, so the browser needs the internet). `users` and `posts` list the newest 50, newest first; `user(id:)` and `post(id:)` pick one.

The mutations do what the REST routes do:

```graphql
mutation { signUp(email: "ada@example.com", displayName: "Ada", password: "correct horse") { id } }
mutation { logIn(email: "ada@example.com", password: "correct horse") { token } }
{ me { displayName } }
mutation { publishPost(title: "Hello, Go", body: "PureScript all the way down.") { id title } }
mutation { deletePost(id: 1) }
mutation { logOut }
```

In the Sandbox, run `logIn` once, then everything works: it sets a session cookie (sealed,
`HttpOnly`, `SameSite=Lax`) that the browser sends with every query after it, so `me`,
`publishPost` and `deletePost` know who you are, until `logOut` clears it. A client that isn't a
browser sends the token `logIn` answers as `Authorization: Bearer <token>` instead. Only a post's
author can delete it. A refused mutation answers with a GraphQL error that says why: "that
email is already registered", "wrong email or password", "only its author can delete a post".

## The layers, top down

### Main: wiring

Everything is `Mog`, from the first layer to the last request; there is no `Aff`. `Main` lists the
layers the service is made of, and `wireLayers` builds them in the order their needs ask for, each
once:

```purescript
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
```

A layer's type says what it needs, how it can fail and what it provides. A scoped one also says how
to release what it acquired, and logs like any other `Mog`:

```purescript
databaseLayer :: MogLayer (CONFIG + LOGGER + GO_CONTEXT + ()) () (DATABASE + ())
databaseLayer = scopedLayer openDatabase closeDatabase
  where
  ...
  closeDatabase { database } = do
    SQL.close database >>= orThrow # mog
    logInfo "database closed" {}
```

Each capability has a row alias next to what provides it, `type DATABASE r = (database :: Database | r)`,
and types add them up with `+`. A need no layer provides, or a capability two layers provide, is a compile error. On Ctrl-C or
`kill` the server stops and the layers release last first. A bad `config.yaml` stops the service
before anything opens, with exit status 1. The failure is described with a record of handlers:

```purescript
  describe = match
    { configInvalid: \problem -> "config.yaml: " <> problem
    , exception: message
    }
```

```
level=INFO msg="database ready" path=blog.db
level=INFO msg="telemetry started" traces=stdout
level=INFO msg=listening host=127.0.0.1 port=8080
...
level=INFO msg="server stopped" how="(Stopped Terminate)"
level=INFO msg="telemetry flushed"
level=INFO msg="database closed"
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
    # handleErrors { emailTaken: \_ -> reject @"conflict" { error: "that email is already registered" } }
  respond @"created" user
```

The server is set up one line per thing it serves, the server last, all of it lifted once:

```purescript
  mog do
    useMiddleware tracing server
    registerAPIWith @API { users, posts, clock, logger, sessions, database } restHandlers server
    serveGraphQL GraphQL.schema { users, posts, clock, logger, sessions } server
    takeOver @GET @"metrics" (const (Prometheus.metrics prometheus)) server
```

Publishing needs a login. The route asks for the session cookie and the `Authorization` header,
and `signedIn` takes whichever it finds:

```purescript
type PublishPost = Route POST "posts"
  { headers :: { authorization :: Maybe String }, cookies :: { session :: Maybe String }, body :: JSON { title :: Title, body :: Body } }
  (created :: { body :: Post }, unprocessableEntity :: Problem, unauthorized :: Problem)

publishPost = handle do
  { body: { title, body }, headers, cookies } <- ask
  author <- signedIn { authorization: headers.authorization, cookie: cookies.session }
```

GraphQL (`App.Api.GraphQL`) reads and writes through the same services, so the rules and the logs
don't depend on how a client asks. A mutation that needs a login reads the session cookie or the
`Authorization` header from `requestHeaders`, which prospero-go puts in every resolver's context
(`logIn` sets the cookie with `responseHeaders.set "Set-Cookie" …`), and the services'
errors become GraphQL errors with a reason:

```purescript
deletePost { id } = do
  someone <- signedIn
  Posts.deletePost someone id
    $> true
    # handleErrors
        { postNotFound: \_ -> refuse "no such post"
        , notTheAuthor: \_ -> refuse "only its author can delete a post"
        }
```

### Services: the rules

A service function is a `Mog`: it takes what it needs from its context, and its type lists the
ways it can fail. Errors get row aliases where they come from, `type EMAIL_TAKEN r = (emailTaken :: Email | r)`,
and are thrown as one-field records; `mog` lifts an `Effect` or an `IO` at the end of a line.

```purescript
register :: forall r err. Registration -> Mog { | USERS + LOGGER + GO_CONTEXT + r } (EMAIL_TAKEN + err) User
register { email, displayName, password } = withSpan "register user" { email } do
  { users } <- ask
  alreadyRegistered <- users.findByEmail email # mog
  throwWhen { emailTaken: email } (isJust alreadyRegistered)
  passwordHash <- hashPassword password # mog
  user <- users.insert { email, displayName, passwordHash } # mog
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

Domain values are newtypes, and each one is a log field, a span attribute, JSON, a GraphQL
field and argument, and a SQL parameter, so no layer ever unwraps one to hand it on:

```purescript
newtype UserId = UserId Int

derive newtype instance Loggable UserId
derive newtype instance ToAttributeValue UserId
derive newtype instance WriteForeign UserId
derive newtype instance FromInputValue UserId
instance IsGql Transparent "UserId" UserId       -- an Int! in the GraphQL schema

byId = sql ("SELECT … FROM users WHERE id = " ^ arg @UserId @"id")

logInfo "listening" { host: config.server.host, port: address.port }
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

