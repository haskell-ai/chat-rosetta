{-# LANGUAGE OverloadedStrings #-}
module ChatRosetta.Types where

import Data.Aeson
import Data.Aeson.Types
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock.POSIX
import GHC.Generics

data Role = RoleUser | RoleAssistant
  deriving (Eq, Show, Ord, Generic)

instance ToJSON Role where
  toJSON r = String $ case r of
    RoleUser -> T.pack "user"
    RoleAssistant -> T.pack "assistant"

instance FromJSON Role where
  parseJSON = withText "Role" $ \t -> case T.toLower t of
    x | x == T.pack "user" -> pure RoleUser
      | x == T.pack "assistant" -> pure RoleAssistant
      | otherwise -> fail $ "Unknown role: " <> T.unpack x

data Message = Message
  { msgRole :: Role
  , msgContent :: Text
  , msgTimestamp :: Maybe POSIXTime
  }
  deriving (Eq, Show, Generic)

data Conversation = Conversation
  { convTitle :: Maybe Text
  , convSystem :: Maybe Text
  , convModel :: Maybe Text
  , convMessages :: [Message]
  }
  deriving (Eq, Show, Generic)

emptyConversation :: Conversation
emptyConversation = Conversation Nothing Nothing Nothing []

-- Helpers
nonEmptyText :: Text -> Maybe Text
nonEmptyText t = if T.null (T.strip t) then Nothing else Just t
