{-# LANGUAGE OverloadedStrings #-}
module ChatRosetta.OpenWebUI where

import ChatRosetta.Types
import Control.Monad
import Data.Aeson
import qualified Data.Aeson.Key as AKey
import Data.Aeson.KeyMap (KeyMap)
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types
import qualified Data.ByteString.Lazy as BL
import Data.Foldable
import Data.List
import Data.Maybe
import Data.Char (toLower)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock.POSIX
import Data.UUID
import Data.UUID.V4
import GHC.Generics
import Control.Applicative ((<|>))

-- Decoder for Open WebUI export: list with exactly one session

data OWSession = OWSession
  { owTitle :: Maybe Text
  , owChat :: OWChat
  }
  deriving (Eq, Show, Generic)

instance FromJSON OWSession where
  parseJSON = withObject "OWSession" $ \o -> do
    t <- o .:? "title"
    c <- o .: "chat"
    pure $ OWSession t c

data OWChat = OWChat
  { owcTitle :: Maybe Text
  , owcModels :: [Text]
  , owcParams :: OWParams
  , owcMessages :: Maybe [OWMsg]
  , owcHistory :: Maybe OWHistory
  }
  deriving (Eq, Show, Generic)

instance FromJSON OWChat where
  parseJSON = withObject "OWChat" $ \o -> do
    t <- o .:? "title"
    ms <- fromMaybe [] <$> o .:? "models"
    ps <- o .:? "params" .!= OWParams Nothing
    msgs <- o .:? "messages"
    hist <- o .:? "history"
    pure $ OWChat t ms ps msgs hist

newtype OWParams = OWParams { owSystem :: Maybe Text }
  deriving (Eq, Show, Generic)

instance FromJSON OWParams where
  parseJSON = withObject "OWParams" $ \o -> do
    s <- o .:? "system"
    pure $ OWParams s

data OWMsg = OWMsg
  { owMsgId :: Maybe Text
  , owMsgParentId :: Maybe Text
  , owMsgChildrenIds :: [Text]
  , owMsgRole :: Text
  , owMsgContent :: Text
  , owMsgTimestamp :: Maybe Int
  }
  deriving (Eq, Show, Generic)

instance FromJSON OWMsg where
  parseJSON = withObject "OWMsg" $ \o -> do
    i <- o .:? "id"
    p <- o .:? "parentId"
    cs <- fromMaybe [] <$> o .:? "childrenIds"
    r <- o .: "role"
    c <- o .:? "content" .!= ""
    ts <- o .:? "timestamp"
    pure $ OWMsg i p cs r c ts

data OWHistory = OWHistory
  { owhMessages :: KeyMap Value
  , owhCurrentId :: Maybe Text
  }
  deriving (Eq, Show)

instance FromJSON OWHistory where
  parseJSON = withObject "OWHistory" $ \o -> do
    msgs <- o .:? "messages" .!= mempty
    cid <- o .:? "currentId"
    pure $ OWHistory msgs cid

-- Parse exactly one session, keeping only current messages (no historical versions), discard thinking (not applicable here), preserve system prompt
parseOpenWebUI :: BL.ByteString -> Either String Conversation
parseOpenWebUI bs = do
  vals <- eitherDecode' bs :: Either String [OWSession]
  case vals of
    [OWSession sesTitle chat] -> do
      let sys = owSystem $ owcParams chat
          mdl = listToMaybe $ owcModels chat
          titleM = owcTitle chat <|> sesTitle
          msgs = case owcMessages chat of
            Just xs -> mapMaybe owToMsg xs
            Nothing ->
              -- Fallback: try to reconstruct a linear chain from history currentId if present
              maybe [] (const []) (owcHistory chat) -- For simplicity, skip history
      pure $ Conversation titleM sys mdl msgs
    [] -> Left "Open WebUI: expected exactly one session, found 0"
    _ -> Left "Open WebUI: expected exactly one session in array"
  where
    owToMsg (OWMsg _ _ _ r c ts) = do
      role <- case T.toLower r of
        "user" -> Just RoleUser
        "assistant" -> Just RoleAssistant
        _ -> Nothing
      let ts' = realToFrac . fromIntegral <$> ts
      pure $ Message role c ts'

-- Export to Open WebUI format as a single-session array

data OutOWMsg = OutOWMsg
  { oMsgId :: Text
  , oMsgParentId :: Maybe Text
  , oMsgChildrenIds :: [Text]
  , oMsgRole :: Text
  , oMsgContent :: Text
  , oMsgTimestamp :: Int
  , oMsgModel :: Maybe Text
  , oMsgModelName :: Maybe Text
  , oMsgModelIdx :: Maybe Int
  }
  deriving (Eq, Show, Generic)

data OutOWHistory = OutOWHistory
  { oHistMessages :: KeyMap Value
  , oHistCurrentId :: Text
  }
  deriving (Eq, Show, Generic)

data OutOWChat = OutOWChat
  { oChatId :: Text
  , oChatTitle :: Text
  , oChatModels :: [Text]
  , oChatParams :: Value
  , oChatHistory :: OutOWHistory
  , oChatMessages :: [OutOWMsg]
  }
  deriving (Eq, Show, Generic)

data OutOWSession = OutOWSession
  { oSesId :: Text
  , oSesUserId :: Text
  , oSesTitle :: Text
  , oSesChat :: OutOWChat
  , oSesUpdatedAt :: Int
  , oSesCreatedAt :: Int
  , oSesShareId :: Value
  , oSesArchived :: Bool
  , oSesPinned :: Bool
  , oSesMeta :: Value
  , oSesFolderId :: Value
  }
  deriving (Eq, Show, Generic)

aesonOpts :: Options
aesonOpts = defaultOptions
  { fieldLabelModifier = dropPrefix
  }
  where
    dropPrefix s
      | Just rest <- stripPrefix "oMsg" s = lowerHead rest
      | Just rest <- stripPrefix "oHist" s = lowerHead rest
      | Just rest <- stripPrefix "oChat" s = lowerHead rest
      | Just rest <- stripPrefix "oSes" s = lowerHead rest
      | otherwise = s
    lowerHead (x:xs) = toLower x : xs
    lowerHead [] = []

instance ToJSON OutOWMsg where
  toJSON = genericToJSON aesonOpts

instance ToJSON OutOWHistory where
  toJSON = genericToJSON aesonOpts

instance ToJSON OutOWChat where
  toJSON = genericToJSON aesonOpts

instance ToJSON OutOWSession where
  toJSON = genericToJSON aesonOpts

exportOpenWebUI :: Conversation -> IO BL.ByteString
exportOpenWebUI (Conversation titleM systemM modelM msgs) = do
  now <- round <$> getPOSIXTime
  sid <- uuidText
  let titleTxt = fromMaybe "Converted Chat" titleM
      modelTxt = "google/gemini-2.5-pro"
      modelNameTxt = "Google: Gemini 2.5 Pro"
  outMsgs <- buildMsgs modelTxt modelNameTxt now msgs
  let historyMap = KM.fromList [ (AKey.fromText (oMsgId m), toJSON m) | m <- outMsgs ]
      current = case reverse outMsgs of
        (m:_) -> oMsgId m
        [] -> sid
      paramsVal = case systemM of
        Just s -> object ["system" .= s]
        Nothing -> object mempty
      chatObj = OutOWChat
        { oChatId = ""
        , oChatTitle = titleTxt
        , oChatModels = [modelTxt]
        , oChatParams = paramsVal
        , oChatHistory = OutOWHistory historyMap current
        , oChatMessages = outMsgs
        }
      session = OutOWSession
        { oSesId = sid
        , oSesUserId = "exported"
        , oSesTitle = titleTxt
        , oSesChat = chatObj
        , oSesUpdatedAt = now
        , oSesCreatedAt = now
        , oSesShareId = Null
        , oSesArchived = False
        , oSesPinned = False
        , oSesMeta = object ["tags" .= ([] :: [Text])]
        , oSesFolderId = Null
        }
  pure $ encode [session]
  where
    uuidText = T.pack . toString <$> nextRandom
    buildMsgs :: Text -> Text -> Int -> [Message] -> IO [OutOWMsg]
    buildMsgs mdl mdlName baseTs = go Nothing 0
      where
        go _ _ [] = pure []
        go prevId n (Message r c mts : xs) = do
          mid <- uuidText
          let ts = maybe (baseTs + n) (round . realToFrac) mts
              base = OutOWMsg
                { oMsgId = mid
                , oMsgParentId = prevId
                , oMsgChildrenIds = []
                , oMsgRole = case r of
                    RoleUser -> "user"
                    RoleAssistant -> "assistant"
                , oMsgContent = c
                , oMsgTimestamp = ts
                , oMsgModel = Nothing
                , oMsgModelName = Nothing
                , oMsgModelIdx = Nothing
                }
              m = case r of
                    RoleAssistant -> base { oMsgModel = Just mdl
                                           , oMsgModelName = Just mdlName
                                           , oMsgModelIdx = Just 0 }
                    RoleUser -> base
          rest <- go (Just mid) (n + 1) xs
          pure (m:rest)
