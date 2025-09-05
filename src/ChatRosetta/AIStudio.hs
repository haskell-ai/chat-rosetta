{-# LANGUAGE OverloadedStrings #-}
module ChatRosetta.AIStudio where

import ChatRosetta.Types
import Data.Aeson
import Data.Aeson.Types
import qualified Data.ByteString.Lazy as BL
import Data.Foldable
import Data.List
import Data.Maybe
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics
import Data.Char (toLower)

-- Minimal, robust decoders for AI Studio JSON

-- systemInstruction is an object that may contain `text` and/or `parts` of text
data AIStudioSystem = AIStudioSystem
  { aisSysText :: Maybe Text
  , aisSysParts :: [AIStudioPart]
  }
  deriving (Eq, Show, Generic)

instance FromJSON AIStudioSystem where
  parseJSON = withObject "AIStudioSystem" $ \o -> do
    txt <- o .:? "text"
    parts <- fromMaybe [] <$> o .:? "parts"
    pure $ AIStudioSystem txt parts

data AIStudioPart = AIStudioPart
  { aisPartText :: Maybe Text
  , aisPartThought :: Maybe Bool
  }
  deriving (Eq, Show, Generic)

instance FromJSON AIStudioPart where
  parseJSON = withObject "AIStudioPart" $ \o -> do
    t <- o .:? "text"
    th <- o .:? "thought"
    pure $ AIStudioPart t th

data AIStudioChunk = AIStudioChunk
  { aisChunkRole :: Maybe Text
  , aisChunkText :: Maybe Text
  , aisChunkIsThought :: Maybe Bool
  , aisChunkParts :: [AIStudioPart]
  }
  deriving (Eq, Show, Generic)

instance FromJSON AIStudioChunk where
  parseJSON = withObject "AIStudioChunk" $ \o -> do
    r <- o .:? "role"
    t <- o .:? "text"
    ith <- o .:? "isThought"
    ps <- fromMaybe [] <$> o .:? "parts"
    pure $ AIStudioChunk r t ith ps

data AIStudioPrompt = AIStudioPrompt { aisChunks :: [AIStudioChunk] }
  deriving (Eq, Show, Generic)

instance FromJSON AIStudioPrompt where
  parseJSON = withObject "AIStudioPrompt" $ \o -> do
    cs <- fromMaybe [] <$> (o .:? "chunks")
    pure $ AIStudioPrompt cs

data AIRunSettings = AIRunSettings { aiModel :: Maybe Text }
  deriving (Eq, Show, Generic)

instance FromJSON AIRunSettings where
  parseJSON = withObject "AIRunSettings" $ \o -> do
    m <- o .:? "model"
    pure $ AIRunSettings m

data AIStudioFile = AIStudioFile
  { aiRunSettings :: AIRunSettings
  , aiSystem :: AIStudioSystem
  , aiChunked :: AIStudioPrompt
  }
  deriving (Eq, Show, Generic)

instance FromJSON AIStudioFile where
  parseJSON = withObject "AIStudioFile" $ \o -> do
    rs <- o .:? "runSettings" .!= AIRunSettings Nothing
    sys <- o .:? "systemInstruction" .!= AIStudioSystem Nothing []
    pr <- o .:? "chunkedPrompt" .!= AIStudioPrompt []
    pure $ AIStudioFile rs sys pr

-- Extract text from a systemInstruction, stripping thought parts
systemText :: AIStudioSystem -> Maybe Text
systemText (AIStudioSystem t parts) =
  case nonEmptyText $ T.intercalate "\n\n" $ catMaybes $ fmap partTextFiltered parts of
    Just txt -> Just txt
    Nothing -> nonEmptyText $ fromMaybe "" t
  where
    partTextFiltered (AIStudioPart mt mth)
      | Just True <- mth = Nothing
      | otherwise = case mt of
          Just s | T.strip s /= "" -> Just s
          _ -> Nothing

-- Extract visible chunk text (non-thought)
chunkText :: AIStudioChunk -> Maybe Text
chunkText (AIStudioChunk mrole mt misThought parts)
  | Just True <- misThought = Nothing
  | otherwise =
      let joinedParts = T.intercalate "\n\n" $ catMaybes $ fmap partTextFiltered parts
          base = fromMaybe "" mt
          combined = if not (T.null (T.strip base)) then base else joinedParts
       in nonEmptyText combined
  where
    partTextFiltered (AIStudioPart mt mth)
      | Just True <- mth = Nothing
      | otherwise = case mt of
          Just s | not (T.null (T.strip s)) -> Just s
          _ -> Nothing

-- Parse a single AI Studio file into normalized Conversation
parseAIStudio :: BL.ByteString -> Either String Conversation
parseAIStudio bs = do
  AIStudioFile rs sys prompt <- eitherDecode' bs
  let systemM = systemText sys
      modelM = aiModel rs
      msgs = mapMaybe chunkToMsg $ aisChunks prompt
  pure $ Conversation Nothing systemM modelM msgs
  where
    chunkToMsg ch = do
      roleTxt <- aisChunkRole ch
      txt <- chunkText ch
      role <- case T.toLower roleTxt of
        "user" -> Just RoleUser
        "model" -> Just RoleAssistant
        _ -> Nothing
      pure $ Message role txt Nothing

-- Emit a minimal AI Studio JSON from a Conversation
-- Note: We only include visible messages, no thinking, and a minimal runSettings
data OutAIRunSettings = OutAIRunSettings
  { temperature :: Double
  , model :: Text
  , topP :: Double
  , topK :: Int
  , maxOutputTokens :: Int
  , enableCodeExecution :: Bool
  , enableSearchAsATool :: Bool
  , enableBrowseAsATool :: Bool
  , enableAutoFunctionResponse :: Bool
  , thinkingBudget :: Int
  }
  deriving (Eq, Show, Generic)

instance ToJSON OutAIRunSettings

data OutAIChunk = OutAIChunk
  { oAIChunkText :: Text
  , oAIChunkRole :: Text
  }
  deriving (Eq, Show, Generic)

instance ToJSON OutAIChunk where
  toJSON = genericToJSON outChunkOpts

data OutAISystem = OutAISystem
  { oAISysText :: Text
  }
  deriving (Eq, Show, Generic)

instance ToJSON OutAISystem where
  toJSON = genericToJSON outSysOpts

data OutAIPrompt = OutAIPrompt
  { oAIChunks :: [OutAIChunk]
  , oAIPendingInputs :: [Value]
  }
  deriving (Eq, Show, Generic)

instance ToJSON OutAIPrompt where
  toJSON = genericToJSON outPromptOpts

data OutAIStudio = OutAIStudio
  { oAIRunSettings :: OutAIRunSettings
  , oAISystemInstruction :: Value
  , oAIChunkedPrompt :: OutAIPrompt
  }
  deriving (Eq, Show, Generic)

instance ToJSON OutAIStudio where
  toJSON = genericToJSON outStudioOpts

outChunkOpts :: Options
outChunkOpts = defaultOptions { fieldLabelModifier = dropChunk }
  where
    dropChunk s | Just rest <- stripPrefix "oAIChunk" s = lowerHead rest
                | otherwise = s
    lowerHead (x:xs) = toLower x : xs
    lowerHead [] = []

outSysOpts :: Options
outSysOpts = defaultOptions { fieldLabelModifier = dropSys }
  where
    dropSys s | Just rest <- stripPrefix "oAISys" s = lowerHead rest
              | otherwise = s
    lowerHead (x:xs) = toLower x : xs
    lowerHead [] = []

outPromptOpts :: Options
outPromptOpts = defaultOptions { fieldLabelModifier = f }
  where
    f "oAIChunks" = "chunks"
    f "oAIPendingInputs" = "pendingInputs"
    f other = other

outStudioOpts :: Options
outStudioOpts = defaultOptions { fieldLabelModifier = f }
  where
    f "oAIRunSettings" = "runSettings"
    f "oAISystemInstruction" = "systemInstruction"
    f "oAIChunkedPrompt" = "chunkedPrompt"
    f other = other

defaultRunSettings :: Text -> OutAIRunSettings
defaultRunSettings m = OutAIRunSettings
  { temperature = 1.0
  , model = m
  , topP = 0.95
  , topK = 64
  , maxOutputTokens = 65536
  , enableCodeExecution = False
  , enableSearchAsATool = False
  , enableBrowseAsATool = False
  , enableAutoFunctionResponse = False
  , thinkingBudget = 0
  }

exportAIStudio :: Conversation -> BL.ByteString
exportAIStudio (Conversation _ systemM modelM msgs) =
  let modelTxt = fromMaybe "models/gemini-2.5-flash" modelM
      rs = defaultRunSettings modelTxt
      outChunks = toChunk <$> msgs
      sysVal = maybe (Object mempty) (\t -> toJSON $ OutAISystem t) systemM
      prompt = OutAIPrompt outChunks []
      out = OutAIStudio rs sysVal prompt
   in encode out
  where
    toChunk (Message r c _) =
      OutAIChunk
        { oAIChunkText = c
        , oAIChunkRole = case r of
            RoleUser -> "user"
            RoleAssistant -> "model"
        }
