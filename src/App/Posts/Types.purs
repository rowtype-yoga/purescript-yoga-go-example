-- | What a post is.
module App.Posts.Types
  ( PostId(..)
  , Title(..)
  , Body(..)
  , PublishedAt(..)
  , publishedAtOf
  , Post
  , Draft
  ) where

import Mog.Prelude

import App.Users.Types (UserId)
import Data.DateTime.Instant (Instant, unInstant)
import Data.Time.Duration (Milliseconds(..))
import Prospero.InputValue (class FromInputValue)
import Prospero.Metadata (class IsGql, Transparent)
import Yoga.JSON (class ReadForeign, class WriteForeign)

newtype PostId = PostId Int

derive instance Newtype PostId _
derive newtype instance Eq PostId
derive newtype instance Show PostId
derive newtype instance ReadForeign PostId
derive newtype instance WriteForeign PostId
derive newtype instance Loggable PostId
derive newtype instance ToAttributeValue PostId
derive newtype instance FromInputValue PostId
instance IsGql Transparent "PostId" PostId

newtype Title = Title String

derive instance Newtype Title _
derive newtype instance Eq Title
derive newtype instance Show Title
derive newtype instance ReadForeign Title
derive newtype instance WriteForeign Title
derive newtype instance Loggable Title
derive newtype instance FromInputValue Title
instance IsGql Transparent "Title" Title

newtype Body = Body String

derive instance Newtype Body _
derive newtype instance Eq Body
derive newtype instance Show Body
derive newtype instance ReadForeign Body
derive newtype instance WriteForeign Body
derive newtype instance FromInputValue Body
instance IsGql Transparent "Body" Body

-- | When a post went out, in milliseconds since the epoch.
newtype PublishedAt = PublishedAt Number

derive instance Newtype PublishedAt _
derive newtype instance Eq PublishedAt
derive newtype instance Show PublishedAt
derive newtype instance ReadForeign PublishedAt
derive newtype instance WriteForeign PublishedAt

-- | When a post published at this instant went out.
publishedAtOf :: Instant -> PublishedAt
publishedAtOf instant = case unInstant instant of
  Milliseconds sinceEpoch -> PublishedAt sinceEpoch

type Post = { id :: PostId, author :: UserId, title :: Title, body :: Body, publishedAt :: PublishedAt }

-- | What an author hands in to publish.
type Draft = { author :: UserId, title :: Title, body :: Body }
