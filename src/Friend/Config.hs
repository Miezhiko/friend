module Friend.Config
  ( Config (..)
  , options
  ) where

import           Data.Maybe          (fromMaybe)
import           Data.Text           (Text)
import qualified Data.Text           as T
import           Options.Applicative
import           System.Environment  (lookupEnv)

data Config
  = Config
      { baseUrl       :: String
      , apiKey        :: String
      , model         :: Maybe Text
      , maxTokens     :: Int
      , temperature   :: Double
      , context       :: Int
      , systemPrompt  :: Text
      , think         :: Bool
      , showThink     :: Bool
      , stream        :: Bool
      , timeout       :: Double
      , retries       :: Int
      , noThinkSuffix :: Text
      , web           :: Bool
      , maxSteps      :: Int
      , webChars      :: Int
      , allowPrivate  :: Bool
      }

options ∷ IO Config
options = do
  url <- fromMaybe "http://127.0.0.1:8000/v3" <$> lookupEnv "OVMS_URL"
  key <- fromMaybe "unused" <$> lookupEnv "OPENAI_API_KEY"
  wanted <- fmap T.pack <$> lookupEnv "CHAT_MODEL"
  execParser $ info (parser url key wanted <**> helper)
    (fullDesc <> progDesc "Terminal chat for an OVMS/OpenAI-compatible model")
  where
    parser url key wanted = Config
      <$> strOption (long "base-url" <> value url <> metavar "URL" <> help "Server API base URL (OVMS_URL)")
      <*> strOption (long "api-key" <> value key <> metavar "KEY" <> help "Server API key (OPENAI_API_KEY)")
      <*> (optional (strOption (long "model" <> metavar "NAME" <> help "Model name (CHAT_MODEL, or first available)"))
          <**> pure (<|> wanted))
      <*> numeric "max-tokens" 1024 (>= 16)
      <*> numeric "temperature" 0.7 (\x -> x >= 0 && x <= 2)
      <*> numeric "ctx" 8129 (>= 256)
      <*> strOption (long "system" <> value "You are a helpful assistant. Keep answers clear and reasonably concise."
                     <> metavar "TEXT" <> help "System prompt")
      <*> switch (long "think" <> help "Enable Qwen3 reasoning")
      <*> switch (long "show-think" <> help "Display reasoning text")
      <*> flag True False (long "no-stream" <> help "Disable streaming")
      <*> numeric "timeout" 300 (\x -> x > 0 && not (isInfinite x))
      <*> numeric "retries" 2 (>= 0)
      <*> strOption (long "no-think-suffix" <> value " /no_think" <> metavar "TEXT"
                     <> help "Suffix used when Qwen3 thinking is off")
      <*> (flag' True (long "web" <> help "Enable web tools (default)")
           <|> flag' False (long "no-web" <> help "Disable web tools") <|> pure True)
      <*> numeric "max-steps" 5 (>= 1)
      <*> numeric "web-chars" 3000 (>= 500)
      <*> switch (long "web-allow-private" <> help "Allow web tools to fetch private addresses")
    numeric name def valid = option (auto >>= \x -> if valid x then pure x else readerError "Value out of range")
      (long name <> value def <> showDefault <> metavar "N" <> help ("Set " <> name))
