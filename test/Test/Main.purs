-- | The domain's rules, run against in-memory repositories and a clock that stands still.
module Test.Main where

import Mog.Prelude

import App.Api.Sessions (Sessions, sessionsFrom)
import App.Api.Sessions as Sessions
import App.Infrastructure.Clock (CLOCK, stoppedAt)
import App.Posts.Repository (POSTS, inMemoryPostRepository)
import App.Posts.Service as Posts
import App.Posts.Types (Body(..), PostId(..), PublishedAt(..), Title(..))
import App.Users.Repository (USERS, inMemoryUserRepository)
import App.Users.Service as Users
import App.Users.Types (DisplayName(..), Email(..), UserId(..))
import Data.Array as Array
import Data.DateTime.Instant (instant)
import Data.Maybe (fromJust)
import Data.String as String
import Data.Time.Duration (Milliseconds(..))
import Effect.Aff (Aff)
import Control.Monad.Error.Class (throwError)
import Effect.Exception (Error, error)
import Data.Symbol (class IsSymbol, reflectSymbol)
import Prim.Row as Row
import Type.Proxy (Proxy(..))
import Test.Spec.Assertions (fail)
import Effect.Ref as Ref
import Go.Crypto.Password (Password(..))
import Go.JWT (Token(..))
import Go.IO (toAff)
import Go.IO.Context (background)
import Go.Log.Slog as Slog
import Mog (runMog)
import Partial.Unsafe (unsafePartial)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)
import Test.Spec.Reporter (consoleReporter)
import Test.Spec.Runner.Go (runSpecAndExitProcess)

main :: Effect Unit
main = runSpecAndExitProcess [ consoleReporter ] do
  usersSpec
  postsSpec
  sessionsSpec

type TestContext = { | USERS + POSTS + CLOCK + LOGGER + GO_CONTEXT + () }

usersSpec :: Spec Unit
usersSpec = describe "Users" do
  it "registers a user and finds them by id" do
    context <- freshContext
    registered <- succeeds context (Users.register ada)
    found <- succeeds context (Users.findUser registered.id)
    found `shouldEqual` registered

  it "refuses an email that is already registered" do
    context <- freshContext
    _ <- succeeds context (Users.register ada)
    context # failsWith @"emailTaken" (Users.register ada { displayName = DisplayName "Ada again" })

  it "logs a user in with the right password" do
    context <- freshContext
    registered <- succeeds context (Users.register ada)
    loggedIn <- succeeds context (Users.logIn { email: ada.email, password: ada.password })
    loggedIn `shouldEqual` registered

  it "refuses a wrong password and an unknown email the same way" do
    context <- freshContext
    _ <- succeeds context (Users.register ada)
    context # failsWith @"wrongCredentials" (Users.logIn { email: ada.email, password: Password "guess" })
    context # failsWith @"wrongCredentials" (Users.logIn { email: Email "bob@example.com", password: ada.password })

  it "lists users, newest first" do
    context <- freshContext
    first <- succeeds context (Users.register ada)
    second <- succeeds context (Users.register bob)
    newest <- succeeds context Users.newestUsers
    map _.id newest `shouldEqual` [ second.id, first.id ]

  it "says which user it couldn't find" do
    context <- freshContext
    context # failsWith @"userNotFound" (Users.findUser (UserId 42))
  where
  ada = { email: Email "ada@example.com", displayName: DisplayName "Ada", password: Password "correct horse" }
  bob = { email: Email "bob@example.com", displayName: DisplayName "Bob", password: Password "battery staple" }

postsSpec :: Spec Unit
postsSpec = describe "Posts" do
  it "publishes a draft at the clock's time" do
    context <- freshContext
    post <- succeeds context (Posts.publish draft)
    post.publishedAt `shouldEqual` PublishedAt noon
    found <- succeeds context (Posts.findPost post.id)
    found `shouldEqual` post

  it "refuses a draft without a title" do
    context <- freshContext
    context # failsWith @"titleMissing" (Posts.publish draft { title = Title "   " })

  it "refuses a title that doesn't fit the front page" do
    context <- freshContext
    context # failsWith @"titleTooLong" (Posts.publish draft { title = Title (String.joinWith "" (Array.replicate 121 "x")) })

  it "lists an author's posts, newest first" do
    context <- freshContext
    first <- succeeds context (Posts.publish draft)
    second <- succeeds context (Posts.publish draft { title = Title "Second" })
    byAuthor <- succeeds context (Posts.postsBy draft.author)
    map _.id byAuthor `shouldEqual` [ second.id, first.id ]

  it "lists everyone's posts, newest first" do
    context <- freshContext
    first <- succeeds context (Posts.publish draft)
    second <- succeeds context (Posts.publish draft { author = UserId 2, title = Title "Elsewhere" })
    newest <- succeeds context Posts.newestPosts
    map _.id newest `shouldEqual` [ second.id, first.id ]

  it "says which post it couldn't find" do
    context <- freshContext
    context # failsWith @"postNotFound" (Posts.findPost (PostId 7))

  it "lets an author delete their post" do
    context <- freshContext
    post <- succeeds context (Posts.publish draft)
    succeeds context (Posts.deletePost draft.author post.id)
    context # failsWith @"postNotFound" (Posts.findPost post.id)

  it "doesn't let anyone else delete it" do
    context <- freshContext
    post <- succeeds context (Posts.publish draft)
    context # failsWith @"notTheAuthor" (Posts.deletePost (UserId 2) post.id)
    found <- succeeds context (Posts.findPost post.id)
    found `shouldEqual` post

  it "says which post it couldn't delete" do
    context <- freshContext
    context # failsWith @"postNotFound" (Posts.deletePost draft.author (PostId 7))
  where
  draft = { author: UserId 1, title: Title "Hello", body: Body "World" }

noon :: Number
noon = 1796904000000.0

freshContext :: Aff TestContext
freshContext = liftEffect do
  users <- inMemoryUserRepository
  posts <- inMemoryPostRepository
  logger <- Slog.newLogger (Slog.defaultOptions { level = Slog.Error })
  goContext <- Ref.new background
  pure { users, posts, clock: stoppedAt (unsafePartial (fromJust (instant (Milliseconds noon)))), logger, goContext }

succeeds :: forall err a. TestContext -> Mog TestContext err a -> Aff a
succeeds context action = runMog context action # toAff >>= either (\_ -> throwError (error "expected success, got a failure")) pure

-- | Passes when the action fails with the error named by the label.
failsWith
  :: forall @label value err errWith a
   . IsSymbol label
  => Row.Cons label value (exception :: Error | err) (exception :: Error | errWith)
  => Mog TestContext errWith a
  -> TestContext
  -> Aff Unit
failsWith action context = do
  outcome <- runMog context (action $> false # onError @label \_ -> pure true) # toAff
  case outcome of
    Right true -> pure unit
    _ -> fail ("expected the action to fail with " <> reflectSymbol (Proxy :: Proxy label))

sessionsSpec :: Spec Unit
sessionsSpec = describe "Sessions" do
  it "signs a browser in by the session cookie logIn sets" do
    let sessions = sessionsWith false
    token <- sessions.start someone # liftEffect
    cookie <- sessions.cookie.remember token # liftEffect
    signedIn sessions { authorization: Nothing, cookie: Just (cookieValue cookie) } >>= shouldEqual (Right someone.id)

  it "signs an API client in by its Authorization: Bearer token" do
    let sessions = sessionsWith false
    Token token <- sessions.start someone # liftEffect
    signedIn sessions { authorization: Just ("Bearer " <> token), cookie: Nothing } >>= shouldEqual (Right someone.id)

  it "refuses a request without a session" do
    signedIn (sessionsWith false) { authorization: Nothing, cookie: Nothing } >>= shouldEqual (Left "log in first")

  it "refuses a cookie it didn't seal" do
    signedIn (sessionsWith false) { authorization: Nothing, cookie: Just "forged" } >>= shouldEqual (Left "log in first")

  it "keeps the cookie from scripts and other sites, and off plain HTTP only when told to" do
    let sessions = sessionsWith false
    cookie <- sessions.start someone >>= sessions.cookie.remember # liftEffect
    cookie `shouldSatisfyAll` [ String.contains (String.Pattern "; HttpOnly"), String.contains (String.Pattern "; SameSite=Lax"), not <<< String.contains (String.Pattern "Secure") ]
    secureCookie <- (sessionsWith true).start someone >>= (sessionsWith true).cookie.remember # liftEffect
    secureCookie `shouldSatisfyAll` [ String.contains (String.Pattern "; Secure") ]

  it "logs out by clearing the cookie" do
    (sessionsWith false).cookie.forget `shouldSatisfyAll` [ String.contains (String.Pattern "session=;"), String.contains (String.Pattern "Max-Age=0") ]
  where
  someone = { id: UserId 7, email: Email "ada@example.com", displayName: DisplayName "Ada" }

  sessionsWith secureCookies = unsafePartial case sessionsFrom settings of
    Right sessions -> sessions
    where
    settings = { signingSecret: "a test secret of at least thirty-two bytes", tokenLifetimeMinutes: 5.0, cookieSecret: "a test cookie secret", secureCookies }

  cookieValue cookie = String.drop (String.length "session=") cookie # String.split (String.Pattern ";") # Array.head # fromMaybe ""

  shouldSatisfyAll text checks = for_ checks \check -> unless (check text) (fail ("unexpected cookie: " <> text))

-- | Who the credentials sign in, or why not.
signedIn :: Sessions -> { authorization :: Maybe String, cookie :: Maybe String } -> Aff (Either String UserId)
signedIn sessions credentials = do
  goContext <- Ref.new background # liftEffect
  outcome <- runMog { sessions, goContext } (Sessions.signedIn credentials <#> Right # handleErrors { notSignedIn: pure <<< Left }) # toAff
  pure (either (const (Left "failed")) identity outcome)
