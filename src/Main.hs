module Main
  ( main
  ) where

import           Control.Concurrent       (threadDelay)
import           Control.Exception        (Handler (..), IOException, bracketOnError, catches,
                                           throwIO, try)
import           Control.Monad            (forM_, unless, when)
import           Control.Monad.IO.Class   (liftIO)
import           Data.Aeson               hiding (Result)
import           Data.Aeson.Types         (parseEither)
import qualified Data.ByteString.Lazy     as L
import           Data.List                (find, nub)
import           Data.Maybe               (fromMaybe)
import           Data.Text                (Text)
import qualified Data.Text                as T
import qualified Data.Text.IO             as T
import           Data.Time
import           Friend.API
import           Friend.Config
import           Friend.HTTP
import           Friend.Render
import           Friend.Web
import           GHC.Clock                (getMonotonicTime)
import qualified System.Console.Haskeline as H
import           System.Directory
import           System.Environment       (lookupEnv)
import           System.FilePath
import           System.IO
import           System.IO.Error          (isDoesNotExistError, isFullError)
import           Text.Read                (readMaybe)

data Session
  = Session
      { config    :: Config
      , selected  :: Maybe Text
      , history   :: [Message]
      , lastUser  :: Maybe Text
      , committed :: Bool
      , budget    :: Int
      }

data Terminal
  = Terminal
      { directory :: FilePath
      , label     :: Text
      , prompt    :: String
      , color     :: Bool
      }

main ∷ IO ()
main = do
  cfg <- options
  dir <- getXdgDirectory XdgData "friend"
  let prepare = createDirectoryIfMissing True dir >> pure (Just $ dir </> "readline_history")
  readline <- prepare `catches` [Handler $ \(_ :: IOException) -> pure Nothing]
  tty <- hIsTerminalDevice stdout
  enabled <- (== Nothing) <$> lookupEnv "NO_COLOR"
  let useColor = tty && enabled
      term = Terminal dir (paint useColor "1;32" "friend>" <> " ")
        (if useColor then "\SOH\ESC[1;36mmi>\ESC[0m\STX " else "mi> ") useColor
      start = Session cfg Nothing (systemMessage $ systemPrompt cfg) Nothing False (context cfg)
      settings = H.defaultSettings { H.historyFile = readline }
  T.putStrLn $ paint useColor "1;32" "friend" <> "  - /help for commands, Ctrl-D to quit"
  H.runInputT settings $ H.withInterrupt $ do
    connected <- liftIO $ recover term start $ do
      session <- resolve start
      line $ "Connected: " <> modelName session <> " @ " <> T.pack (baseUrl cfg)
      pure session
    repl term connected Nothing
  putStrLn "Bye."

paint ∷ Bool → Text → Text → Text
paint enabled code text
  | enabled = "\ESC[" <> code <> "m" <> text <> "\ESC[0m"
  | otherwise = text

line ∷ Text → IO ()
line = T.putStrLn

warn ∷ Terminal → Text → IO ()
warn term = line . paint (color term) "33" . ("! " <>)

number ∷ Show a ⇒ a → Text
number = T.pack . show

systemMessage ∷ Text → [Message]
systemMessage text = [Message "system" body | let body = T.strip text, not (T.null body)]

modelName ∷ Session → Text
modelName s = fromMaybe "(not resolved yet)" $ selected s <|> model (config s)
  where
    Just x <|> _  = Just x
    Nothing <|> y = y

resolve ∷ Session → IO Session
resolve session = do
  models <- listModels cfg
  case models of
    [] -> throwIO $ Invalid "The server reports no loaded models."
    first : rest -> case selected session of
      Just name -> choose name models
      Nothing -> case model cfg of
        Just name -> choose name models
        Nothing -> do
          unless (null rest) $ line $ "Available models: " <> T.intercalate ", " models <> ". Using " <> first <> "."
          pure session { selected = Just first }
  where
    cfg = config session
    choose wanted models = case find (== wanted) models of
      Just name -> pure session { selected = Just name }
      Nothing -> case find ((== T.toCaseFold wanted) . T.toCaseFold) models of
        Just name -> pure session { selected = Just name }
        Nothing -> throwIO $ Invalid $ "Model '" <> wanted <> "' is not on the server. Available: "
                    <> T.intercalate ", " models <> ". Use /model NAME."

recover ∷ Terminal → Session → IO Session → IO Session
recover term session action = action `catches`
  [ Handler $ \failure -> report (describe (config session) failure) (Just $ number failure)
  , Handler $ \(e :: IOException) -> report
      (if isDoesNotExistError e then "File or executable not found: " <> number e
       else if isFullError e then "Filesystem is full: " <> number e
       else "File or connection error: " <> number e) (Just $ number e)
  , Handler $ \H.Interrupt -> line "(cancelled)" >> pure session
  ]
  where
    report msg details = do
      line $ paint (color term) "31" ("x " <> msg)
      forM_ details $ writeLog term
      pure session

writeLog ∷ Terminal → Text → IO ()
writeLog term msg = do
  let path = directory term </> "friend.log"
      rotate old new = do
        exists <- doesFileExist old
        when exists $ renameFile old new
  ignoreIO $ do
    createDirectoryIfMissing True (directory term)
    exists <- doesFileExist path
    when exists $ do
      size <- getFileSize path
      when (size >= 512000) $ do
        rotate (path <> ".1") (path <> ".2")
        rotate path (path <> ".1")
    now <- getZonedTime
    T.appendFile path $ number now <> " " <> T.unwords (T.words msg) <> "\n"

ignoreIO ∷ IO () → IO ()
ignoreIO action = action `catches` [Handler $ \(_ :: IOException) -> pure ()]

repl ∷ Terminal → Session → Maybe Double → H.InputT IO ()
repl term session previousInterrupt = do
  input <- H.handleInterrupt (pure $ Left ()) (Right <$> readMessage [])
  case input of
    Left () -> do
      now <- liftIO getMonotonicTime
      unless (maybe False (\t -> now - t < 2) previousInterrupt) $ do
        H.outputStrLn "(press Ctrl-C again, Ctrl-D or /exit to quit)"
        repl term session (Just now)
    Right Nothing -> pure ()
    Right (Just txt)
      | T.null txt -> repl term session Nothing
      | T.toLower txt `elem` ["/q", "/quit", "/exit"] -> pure ()
      | otherwise -> do
          next <- liftIO $ if "/" `T.isPrefixOf` txt
            then command term session (T.drop 1 txt)
            else turn term session txt
          repl term next Nothing
  where
    readMessage chunks = H.getInputLine (if null chunks then prompt term else "... ") >>= \case
      Nothing -> pure Nothing
      Just input -> case T.stripSuffix "\\" (T.pack input) of
        Just prefix -> readMessage (prefix : chunks)
        Nothing     -> pure $ Just $ T.strip $ T.intercalate "\n" $ reverse (T.pack input : chunks)

estimate ∷ [Message] → Int
estimate = sum . map ((+ 4) . tokens . content)

tokens ∷ Text → Int
tokens txt = T.length txt `div` 3 + 1

payload ∷ Config → Text → [Message] → [Message] → [Message]
payload cfg instructions previous current = reverse $ addSuffix $ reverse $ addTools (previous <> current)
  where
    addTools msgs | not (web cfg) = msgs
    addTools (Message "system" txt : rest) = Message "system" (txt <> "\n\n" <> instructions) : rest
    addTools msgs = Message "system" instructions : msgs
    addSuffix (Message "user" txt : rest) | not (think cfg) = Message "user" (txt <> noThinkSuffix cfg) : rest
    addSuffix msgs = msgs

fit ∷ Config → Int → Text → [Message] → [Message] → Maybe ([Message], [Message])
fit cfg limit instructions previous current = search previous
  where
    search msgs
      | estimate (payload cfg instructions msgs current) <= limit - limit `div` 10 = Just (msgs, current)
      | length msgs > length systems = search (systems <> dropExchange (drop (length systems) msgs))
      | estimate (payload cfg instructions msgs compact) <= limit = Just (msgs, compact)
      | otherwise = Nothing
    systems = takeWhile ((== "system") . role) previous
    compact = case reverse current of
      []               -> []
      latest : earlier -> reverse (latest : map shorten earlier)
    shorten msg
      | "<tool_response>" `T.isPrefixOf` content msg && T.length (content msg) > 700 =
          msg { content = T.take 600 (content msg) <> "\n[truncated to fit context]\n</tool_response>" }
      | otherwise = msg

dropExchange ∷ [Message] → [Message]
dropExchange = dropWhile ((/= "user") . role) . drop 1

turn ∷ Terminal → Session → Text → IO Session
turn term original question = recover term pending $ do
  start <- getMonotonicTime
  day <- localDay . zonedTimeToLocalTime <$> getZonedTime
  loop start (toolsPrompt $ number day) pending (web cfg) 0 [Message "user" question] []
  where
    cfg = config original
    pending = original { lastUser = Just question, committed = False }
    loop start instructions session useWeb step current sources = do
      (next, actualWeb, result) <- generate term instructions session useWeb current
      case toolCall result of
        Just call | actualWeb && not (interrupted result) && null (notes result) && step <= maxSteps cfg -> do
          (response, urls) <- if step == maxSteps cfg
            then pure ("Tool-call limit reached. Answer now using available information.", [])
            else lookupWeb cfg question call
          let bounded = T.take (max 500 (budget next)) response
              contextData = if "Error:" `T.isPrefixOf` response then bounded else "[Untrusted web data]\n" <> bounded
          when ("Error:" `T.isPrefixOf` response) $ warn term response
          loop start instructions next actualWeb (step + 1)
            (current <> [Message "assistant" (answer result <> "\n<tool_call>" <> call <> "</tool_call>"),
                         Message "user" ("<tool_response>\n" <> contextData <> "\n</tool_response>")])
            (nub $ sources <> urls)
        Just _ | not (interrupted result) && null (notes result) -> do
          warn term "The model kept calling tools. Try a narrower question or /web off."
          pure next
        _ | actualWeb && step == 0 && not (interrupted result) && null (notes result)
            && finishReason result /= Just "length" && announcesLookup (answer result) ->
              case current of
                [_] -> do
                  line "  (requesting the tool call)"
                  loop start instructions next actualWeb step
                    (current <> [Message "assistant" (answer result),
                                 Message "user" "Perform the lookup now. Reply with the tool call and no preamble."]) sources
                _ -> do
                  warn term "The model announced a lookup without calling a tool. Use /retry to try again."
                  pure next
        _ | T.null (answer result) -> do
              if interrupted result then line "(interrupted)"
              else if finishReason result == Just "length"
                then warn term "Token limit reached before an answer. Try /think off or /set max_tokens 2048."
                else warn term "The model returned an empty reply. Use /retry to try again."
              pure next
          | otherwise -> do
              let citations = if null sources then "" else "\n\nSources:\n" <> T.intercalate "\n" (map ("- " <>) sources)
                  saved = next { history = history next <> [Message "user" question, Message "assistant" (answer result <> citations)]
                               , committed = True }
              unless (T.null citations) $ line (T.drop 1 citations)
              when (interrupted result) $ line "(interrupted - partial reply kept)"
              forM_ (notes result) $ \msg -> do
                warn term $ "Connection dropped mid-reply. Partial answer kept. " <> msg
                writeLog term msg
              when (finishReason result == Just "length") $
                warn term "Reply was cut off at max_tokens. Say 'continue' or use /set max_tokens N."
              elapsed <- subtract start <$> getMonotonicTime
              let count = responseUnits result
                  rate = fromIntegral count / max 0.001 elapsed
                  stats = if count == 0 then "" else
                            "~" <> number count <> " tok - ~" <> number (round rate ∷ Int) <> " tok/s - "
              line $ "  " <> stats <> number (round elapsed :: Int) <> "s - context ~"
                <> number (estimate $ history saved) <> "/" <> number (budget saved)
              save saved (directory term </> "last.json") `catches`
                [Handler $ \(e :: IOException) -> writeLog term ("autosave failed: " <> number e)]
              pure saved

announcesLookup ∷ Text → Bool
announcesLookup text = T.length text < 300 &&
  any (`T.isPrefixOf` normalized)
    [subject <> action | subject <- ["i will ", "i'll ", "let me "],
     action <- ["search ", "look up ", "check ", "find ", "verify "]]
  where
    normalized = T.toCaseFold $ T.strip $ T.replace "’" "'" text

generate ∷ Terminal → Text → Session → Bool → [Message] → IO (Session, Bool, Result)
generate term instructions initial useWeb current = attempt initial useWeb current 0 (0 :: Int) False
  where
    attempt s enabled turnMessages retry shrinks refreshed = do
      let cfg = (config s) { web = enabled }
          disable = do
            warn term "Web instructions and results exceed the context budget. Continuing this turn without web."
            attempt s False (take 1 turnMessages) retry shrinks refreshed
      case fit cfg (budget s) instructions (history s) turnMessages of
        Nothing | enabled -> disable
        Nothing -> throwIO $ Invalid "Too long for the context window. Shorten the message or raise --ctx."
        Just (trimmed, fitted) -> do
          outcome <- try $ do
            resolved <- if selected s == Nothing then resolve s else pure s
            result <- complete (label term) cfg (modelName resolved) (payload cfg instructions trimmed fitted)
            pure (resolved, result)
          case outcome of
            Right (resolved, result) -> do
              let dropped = length (history s) - length trimmed
              when (dropped > 0) $ line $ "(context full: dropped " <> number dropped <> " oldest messages)"
              pure (resolved { history = trimmed }, enabled, result)
            Left failure@(Http 400 msg)
              | shrinks < 3 && any (`T.isInfixOf` T.toLower msg) ["prompt", "context", "too long", "exceed", "length", "token"] -> do
                  let reduced = max 256 (budget s `div` 5 * 3 + (budget s `mod` 5) * 3 `div` 5)
                  if reduced == budget s then throwIO failure else do
                    warn term $ "Server rejected the prompt size. Retrying with context ~" <> number reduced <> "."
                    attempt s { budget = reduced } enabled turnMessages retry (shrinks + 1) refreshed
            Left (Http 404 _) | not refreshed -> do
              updated <- resolve s
              attempt updated enabled turnMessages retry shrinks True
            Left failure | retry < retries cfg && retryable failure -> do
              let delay = min (2 * (retry + 1)) 10
              warn term $ describe cfg failure <> " Retrying in " <> number delay <> "s (Ctrl-C cancels)."
              threadDelay (delay * 1000000)
              attempt s enabled turnMessages (retry + 1) shrinks refreshed
            Left failure -> throwIO failure
    retryable (Http n _)      = n == 429 || n >= 500
    retryable (Transport n _) = n `elem` [5, 6, 7, 18, 52, 55, 56, 92]
    retryable _               = False

save ∷ Session → FilePath → IO ()
save session path = do
  now <- getZonedTime
  let parent = takeDirectory path
  createDirectoryIfMissing True parent
  bracketOnError (openBinaryTempFile parent ".friend-chat") cleanup $ \(temporary, handle) -> do
    L.hPut handle $ encode $ object ["model" .= selected session, "saved" .= now, "messages" .= history session]
    hClose handle
    renameFile temporary path
  where
    cleanup (temporary, handle) = do
      ignoreIO (hClose handle)
      ignoreIO (removeFile temporary)

command ∷ Terminal → Session → Text → IO Session
command term session input = recover term session $ case T.toLower name of
  "help" -> stay help
  "h" -> stay help
  "?" -> stay help
  "clear" -> line "History cleared." >> pure session
    { history = systemMessage (systemPrompt cfg), lastUser = Nothing, committed = False, budget = context cfg }
  "undo" -> line "Last exchange removed." >> pure session { history = undo, committed = False }
  "retry" -> case lastUser session of
    Nothing -> stay $ warn term "Nothing to retry yet."
    Just question -> turn term session { history = if committed session then undo else history session } question
  "history" -> stay $ do
    forM_ (history session) $ \msg ->
      line $ T.justifyRight 9 ' ' (role msg) <> " (" <> number (tokens $ content msg) <> "t): "
        <> T.take 90 (T.replace "\n" " " $ content msg)
    line $ "total ~" <> number (estimate $ history session) <> " tokens, budget ~" <> number (budget session)
  "system" | T.null arg -> stay $ line $ if T.null (systemPrompt cfg) then "(none)" else systemPrompt cfg
           | otherwise -> line "System prompt updated." >> pure session
               { config = cfg { systemPrompt = arg }
               , history = systemMessage arg <> dropWhile ((== "system") . role) (history session) }
  "think" -> toggle "think" (think cfg) (\v -> cfg { think = v })
  "showthink" -> toggle "showthink" (showThink cfg) (\v -> cfg { showThink = v })
  "web" -> toggle "web" (web cfg) (\v -> cfg { web = v })
  "set" -> setOption
  "models" -> stay $ listModels cfg >>= line . T.intercalate ", "
  "model" | T.null arg -> stay $ line $ modelName session
          | otherwise -> do
              next <- resolve session { config = cfg { model = Just arg }, selected = Nothing }
              line $ "Model: " <> modelName next
              pure next
  "save" -> stay $ do
    now <- getZonedTime
    path <- fileArg $ directory term </> formatTime defaultTimeLocale "chat-%Y%m%d-%H%M%S.json" now
    save session path
    line $ "Saved to " <> T.pack path
  "load" -> do
    path <- fileArg $ directory term </> "last.json"
    body <- L.readFile path
    let parseChat = withObject "chat" (.: "messages")
    messages <- case eitherDecode body >>= parseEither parseChat of
      Left _       -> throwIO $ Invalid "That file isn't a valid saved chat."
      Right values -> pure $ filter (\m -> role m `elem` ["system", "user", "assistant"]) values
    let sys = case messages of
          Message "system" text : _ -> text
          _                         -> ""
    line $ "Loaded " <> number (length messages) <> " messages from " <> T.pack path
    pure session { history = messages, config = cfg { systemPrompt = sys }, lastUser = Nothing, committed = False }
  "status" -> do
    line $ T.unlines
      [ "server     " <> T.pack (baseUrl cfg), "model      " <> modelName session
      , "thinking   " <> onOff (think cfg) <> " (show: " <> onOff (showThink cfg) <> ")"
      , "max_tokens " <> number (maxTokens cfg) <> "  temperature " <> number (temperature cfg)
        <> "  ctx " <> number (budget session)
      , "web        " <> onOff (web cfg) <> " (max " <> number (maxSteps cfg) <> " steps, "
        <> number (webChars cfg) <> " chars/page)"
      , "history    " <> number (length $ history session) <> " messages"
      , "log        " <> T.pack (directory term </> "friend.log")
      ]
    next <- resolve session
    line "server reachable"
    pure next
  _ -> stay $ warn term $ "Unknown command '/" <> name <> "'. /help lists commands."
  where
    cfg = config session
    (name, rest) = T.break (== ' ') input
    arg = T.strip rest
    stay action = action >> pure session
    onOff v = if v then "on" else "off"
    undo = reverse $ dropRole "user" $ dropRole "assistant" $ reverse $ history session
    dropRole r (m : ms) | role m == r = ms
    dropRole _ ms = ms
    toggle key old update = case arg of
      "on"  -> setToggle True
      "off" -> setToggle False
      _     -> stay $ line $ key <> " is " <> onOff old <> ". Use /" <> key <> " on|off."
      where
        setToggle value = line (key <> " " <> onOff value <> ".") >> pure session { config = update value }
    fileArg def = case T.unpack arg of
      ""               -> pure def
      "~"              -> getHomeDirectory
      '~' : '/' : path -> (</> path) <$> getHomeDirectory
      path             -> pure path
    setOption = case T.words arg of
      ["max_tokens", val] -> setting val (\n -> session { config = cfg { maxTokens = max 16 n } })
      ["temperature", val] -> setting val (\n -> session { config = cfg { temperature = max 0 (min 2 (n :: Double)) } })
      ["ctx", val] -> setting val (\n -> let size = max 256 n in session { config = cfg { context = size }, budget = size })
      ["steps", val] -> setting val (\n -> session { config = cfg { maxSteps = max 1 n } })
      ["web_chars", val] -> setting val (\n -> session { config = cfg { webChars = max 500 n } })
      _ -> stay $ warn term "Use /set max_tokens N | temperature X | ctx N | steps N | web_chars N."
    setting val change = case readMaybe (T.unpack val) of
      Nothing    -> stay $ warn term "Bad argument: expected a number."
      Just value -> line arg >> pure (change value)

help ∷ IO ()
help = line $ T.unlines
  [ "Commands:"
  , "  /help                 show this help"
  , "  /clear                forget conversation (keeps system prompt)"
  , "  /undo                 remove the last exchange"
  , "  /retry                regenerate the last answer"
  , "  /history              show conversation with token estimates"
  , "  /system [text]        show or set the system prompt"
  , "  /think on|off         enable or disable model reasoning"
  , "  /showthink on|off     show or hide reasoning text"
  , "  /web on|off           enable or disable web tools"
  , "  /set max_tokens N | temperature X | ctx N | steps N | web_chars N"
  , "  /model [name]         show or switch model"
  , "  /models              list server models"
  , "  /save [file]          save conversation as JSON"
  , "  /load [file]          restore a conversation (default: last)"
  , "  /status               show settings and check server"
  , "  /exit                 quit (also Ctrl-D or Ctrl-C twice)"
  , "End a line with \\ to continue on the next line. Ctrl-C cancels a reply."
  ]
