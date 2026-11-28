module Friend.API
  ( Message (..)
  , complete
  , describe
  , listModels
  ) where

import           Control.Exception        (Exception, Handler (..), IOException, catches, throwIO)
import           Control.Monad            (forM_, when)
import           Data.Aeson               hiding (Result)
import           Data.Aeson.Types         (Parser, parseEither)
import qualified Data.ByteString          as B
import qualified Data.ByteString.Char8    as C
import qualified Data.ByteString.Lazy     as L
import           Data.IORef
import           Data.Text                (Text)
import qualified Data.Text                as T
import qualified Data.Text.Encoding       as T
import           Data.Text.Encoding.Error (lenientDecode)
import           Friend.Config
import           Friend.HTTP
import           Friend.Render
import qualified System.Console.Haskeline as H
import           System.IO                (Handle, hIsEOF)

data Message
  = Message
      { role    :: Text
      , content :: Text
      }
  deriving (Show)

instance ToJSON Message where
  toJSON (Message r c) = object ["role" .= r, "content" .= c]

instance FromJSON Message where
  parseJSON = withObject "message" $ \v -> Message <$> v .: "role" <*> v .: "content"

arguments ∷ Config → [String]
arguments cfg = ["--max-time", show (timeout cfg), "--noproxy", "localhost,127.0.0.1,::1"]

headers ∷ Config → String → [(Text, Text)]
headers cfg path =
  [("url", T.pack $ reverse (dropWhile (== '/') $ reverse $ baseUrl cfg) <> path)
  ,("header", "Authorization: Bearer " <> T.pack (apiKey cfg))]

listModels ∷ Config → IO [Text]
listModels cfg = request (arguments cfg) (headers cfg "/models") >>= decodeWith parser
  where
    parser = withObject "model list" $ \v -> do
      items <- v .: "data"
      traverse (withObject "model" (.: "id")) items

decodeWith ∷ (Value → Parser a) → B.ByteString → IO a
decodeWith parser body = case eitherDecodeStrict' body >>= parseEither parser of
  Left _      -> throwIO $ Invalid "Unexpected OpenAI response. Is the base URL correct?"
  Right value -> pure value

describe ∷ Config → Failure → Text
describe cfg = \case
  Transport 28 _ -> "Timed out waiting for " <> url <> ". The NPU may be busy. Raise --timeout."
  Transport _ detail -> "Can't reach " <> url <> ". Is ovms running? " <> detail
  Http 404 msg -> "404 from " <> url <> ". Check the base URL path (OVMS uses /v3) or try /models. " <> msg
  Http n msg | n == 401 || n == 403 -> "Auth rejected by server. Set --api-key. " <> msg
  Http 400 msg -> "Server rejected the request (400): " <> msg
  Http n msg | n >= 500 -> "Server error " <> number n <> ". Check the server log. " <> msg
  Http n msg -> "HTTP " <> number n <> ": " <> msg
  Invalid msg -> msg
  where
    url = T.pack (baseUrl cfg)
    number = T.pack . show

data ToolReady = ToolReady
  deriving (Show)

instance Exception ToolReady

complete ∷ Text → Config → Text → [Message] → IO Result
complete label cfg selected messages = do
  renderer <- render label
  reason <- newIORef Nothing
  units <- newIORef 0
  let consume choice = do
        forM_ (reasoningText choice) $ reasoning renderer label (showThink cfg)
        forM_ (responseText choice) $ \text -> when (not $ T.null text) $ do
          modifyIORef' units (+ 1)
          feed renderer label (showThink cfg) (web cfg) text
        forM_ (responseReason choice) $ writeIORef reason . Just
      run
        | stream cfg = do
            (body, status) <- curl (arguments cfg) config $ readStream (\choice -> do
              consume choice
              ready <- toolReady renderer
              when ready $ throwIO ToolReady)
            case body of
              _ | status < 200 || status >= 300 -> throwIO $ Http status (maybe "" id body)
              Just _ -> throwIO $ Invalid "Expected an OpenAI event stream. Check the base URL or try --no-stream."
              Nothing -> pure ()
        | otherwise = do
            body <- request (arguments cfg) config
            (choices, usage) <- decodeWith nonStream body
            case choices of
              []        -> throwIO $ Invalid "The server returned no completion choices."
              first : _ -> consume first
            writeIORef units (maybe 0 id usage)
      finalize problems cancelled = do
        r <- readIORef reason
        n <- readIORef units
        finish renderer label (showThink cfg) r problems cancelled (max 0 n)
      failed failure = do
        result <- finalize [describe cfg failure] False
        if T.null (answer result) then throwIO failure else pure result
  (run >> finalize [] False) `catches`
    [ Handler $ \ToolReady -> finalize [] False
    , Handler $ \H.Interrupt -> finalize [] True
    , Handler $ \failure -> failed (failure :: Failure)
    , Handler $ \(e :: IOException) -> failed (Transport 0 $ T.pack $ show e)
    ]
  where
    nonStream value = do
      choices <- parseChoices "message" value
      usage <- withObject "completion" (\o -> o .:? "usage" >>= maybe (pure Nothing) (.:? "completion_tokens")) value
      pure (choices, usage)
    config = headers cfg "/chat/completions"
      <> [("header", "Content-Type: application/json"), ("data-binary", T.decodeUtf8 $ L.toStrict payload)]
    payload = encode $ object
      [ "model" .= selected, "messages" .= messages, "max_tokens" .= maxTokens cfg
      , "temperature" .= temperature cfg, "stream" .= stream cfg
      ]

data Choice
  = Choice
      { responseText   :: Maybe Text
      , reasoningText  :: Maybe Text
      , responseReason :: Maybe Text
      }

parseChoices ∷ Key → Value → Parser [Choice]
parseChoices key = withObject "completion" $ \v -> do
  choices <- v .: "choices"
  flip traverse choices $ withObject "choice" $ \c -> do
    message <- c .:? key .!= mempty
    Choice <$> message .:? "content" <*> message .:? "reasoning_content" <*> c .:? "finish_reason"

readStream ∷ (Choice → IO ()) → Handle → IO (Maybe Text)
readStream consume handle = loop False False [] ""
  where
    loop seen finished fields body = do
      eof <- hIsEOF handle
      if eof then do
        (seen', finished') <- event seen finished fields
        if seen' && not finished' then throwIO $ Transport 18 "Stream ended before completion"
        else pure (if seen' then Nothing else Just body)
      else do
        line <- C.dropWhileEnd (== '\r') <$> C.hGetLine handle
        case C.stripPrefix "data:" line of
          Just field -> loop True finished (C.dropWhile (== ' ') field : fields) body
          Nothing | B.null line -> do
            (seen', finished') <- event seen finished fields
            loop seen' finished' [] body
          Nothing -> loop seen finished fields $
            T.take 400 (body <> T.decodeUtf8With lenientDecode line <> " ")
    event seen finished [] = pure (seen, finished)
    event _ finished fields
      | payload == "[DONE]" = pure (True, True)
      | otherwise = do
          choices <- decodeWith (parseChoices "delta") payload
          forM_ (take 1 choices) consume
          pure (True, finished || any (maybe False (const True) . responseReason) choices)
      where
        payload = C.intercalate "\n" (reverse fields)
