-- | What a user is. Every value has a type of its own, so an email can't be passed where a
-- | display name belongs, and each one can be a log field, a span attribute and JSON.
module App.Users.Types
  ( UserId(..)
  , Email(..)
  , DisplayName(..)
  , User
  , Registration
  , Credentials
  ) where

import Mog.Prelude

import Go.Crypto.Password (Password)
import Prospero.InputValue (class FromInputValue)
import Prospero.Metadata (class IsGql, Transparent)
import Yoga.JSON (class ReadForeign, class WriteForeign)

newtype UserId = UserId Int

derive instance Newtype UserId _
derive newtype instance Eq UserId
derive newtype instance Show UserId
derive newtype instance ReadForeign UserId
derive newtype instance WriteForeign UserId
derive newtype instance Loggable UserId
derive newtype instance ToAttributeValue UserId
derive newtype instance FromInputValue UserId
instance IsGql Transparent "UserId" UserId

newtype Email = Email String

derive instance Newtype Email _
derive newtype instance Eq Email
derive newtype instance Show Email
derive newtype instance ReadForeign Email
derive newtype instance WriteForeign Email
derive newtype instance Loggable Email
derive newtype instance ToAttributeValue Email
derive newtype instance FromInputValue Email
instance IsGql Transparent "Email" Email

newtype DisplayName = DisplayName String

derive instance Newtype DisplayName _
derive newtype instance Eq DisplayName
derive newtype instance Show DisplayName
derive newtype instance ReadForeign DisplayName
derive newtype instance WriteForeign DisplayName
derive newtype instance Loggable DisplayName
derive newtype instance FromInputValue DisplayName
instance IsGql Transparent "DisplayName" DisplayName

type User = { id :: UserId, email :: Email, displayName :: DisplayName }

-- | What someone signs up with.
type Registration = { email :: Email, displayName :: DisplayName, password :: Password }

-- | What someone logs in with.
type Credentials = { email :: Email, password :: Password }
