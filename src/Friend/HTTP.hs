module Friend.HTTP
  ( Failure (..)
  , curl
  , request
  ) where

import           Control.Concurrent.Async (wait, withAsync)
import           Control.Exception        (Exception, throwIO)
import           Control.Monad            (unless)
import qualified Data.ByteString          as B
import           Data.Text                (Text)
import qualified Data.Text                as T
import qualified Data.Text.Encoding       as T
import           Data.Text.Encoding.Error (lenientDecode)
import           System.Exit              (ExitCode (..))
import           System.IO                (Handle, hClose)
import           System.Process
import           Text.Read                (readMaybe)

data Failure
  = Http Int Text
  | Transport Int Text
  | Invalid Text
  deriving (Show)

instance Exception Failure

-- curl's write-out goes to stderr. The response body remains a clean byte stream.
curl ∷ [String] → [(Text, Text)] → (Handle → IO a) → IO (a, Int)
curl args config consume =
  withCreateProcess process $ \input output errors child -> case (input, output, errors) of
    (Just stdinPipe, Just stdoutPipe, Just stderrPipe) ->
      withAsync (B.hGetContents stderrPipe) $ \diagnostics ->
        withAsync (B.hPut stdinPipe encoded >> hClose stdinPipe) $ \writer -> do
          result <- consume stdoutPipe
          wait writer
          code <- waitForProcess child
          details <- T.decodeUtf8With lenientDecode <$> wait diagnostics
          let (message, suffix) = T.breakOnEnd statusMarker details
          case code of
            ExitSuccess -> case readMaybe (T.unpack suffix) of
              Just status -> pure (result, status)
              Nothing     -> throwIO $ Invalid "Missing HTTP status"
            ExitFailure n -> throwIO $ Transport n (T.strip $ if T.null message then details else T.dropEnd (T.length statusMarker) message)
    _ -> throwIO $ Invalid "Could not open curl pipes"
  where
    statusMarker = "\nfriend-status:"
    process = (proc "curl" (["--disable", "--silent", "--show-error", "--no-buffer", "--globoff",
                            "--proto", "=http,https", "--connect-timeout", "5",
                            "--write-out", "%{stderr}\nfriend-status:%{http_code}", "--config", "-"] <> args))
      { std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe }
    encoded = T.encodeUtf8 $ T.unlines [key <> " = \"" <> T.concatMap escape value <> "\"" | (key, value) <- config]
    escape '"'  = "\\\""
    escape '\\' = "\\\\"
    escape '\n' = "\\n"
    escape '\r' = "\\r"
    escape '\t' = "\\t"
    escape c    = T.singleton c

request ∷ [String] → [(Text, Text)] → IO B.ByteString
request args config = do
  (body, status) <- curl args config B.hGetContents
  unless (status >= 200 && status < 300) $
    throwIO $ Http status (T.take 400 $ T.unwords $ T.words $ T.decodeUtf8With lenientDecode body)
  pure body
