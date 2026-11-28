module Friend.Render
  ( Result (..)
  , feed
  , finish
  , reasoning
  , render
  , toolReady
  ) where

import           Control.Monad (unless, when)
import           Data.Char     (isControl)
import           Data.IORef
import           Data.List     (find, minimumBy)
import           Data.Ord      (comparing)
import           Data.Text     (Text)
import qualified Data.Text     as T
import qualified Data.Text.IO  as T
import           System.IO     (hFlush, hIsTerminalDevice, stdout)

data Result
  = Result
      { answer        :: Text
      , toolCall      :: Maybe Text
      , finishReason  :: Maybe Text
      , notes         :: [Text]
      , interrupted   :: Bool
      , responseUnits :: Int
      }

data Region = Answer | Reasoning | Tool | Done
  deriving (Eq)

data Render
  = Render
      { region            :: Region
      , pending           :: Text
      , pieces            :: [Text]
      , toolPieces        :: [Text]
      , whitespace        :: Text
      , opened            :: Bool
      , renderedReasoning :: Bool
      , interactive       :: Bool
      , colored           :: Bool
      }

render ∷ Text → IO (IORef Render)
render label = do
  tty <- hIsTerminalDevice stdout
  let color = "\ESC[" `T.isPrefixOf` label
  when tty $ do
    T.putStr $ dim color "... waiting for the model (first token can be slow on the NPU)"
    hFlush stdout
  newIORef $ Render Answer "" [] [] "" False False tty color

dim ∷ Bool → Text → Text
dim enabled text = if enabled then "\ESC[2m" <> text <> "\ESC[0m" else text

clear ∷ Render → IO ()
clear state = when (interactive state) $ T.putStr "\r\ESC[K" >> hFlush stdout

open ∷ Text → Render → IO ()
open label state = unless (opened state) $ clear state >> T.putStr label

visibleText ∷ Text → Text
visibleText = T.filter (\c -> not (isControl c) || c == '\n' || c == '\t')

toolReady ∷ IORef Render → IO Bool
toolReady ref = (== Done) . region <$> readIORef ref

emit ∷ Text → Bool → Region → Text → Render → IO Render
emit label showThink mode chunk state
  | T.null chunk = pure state
  | mode == Tool = pure state { toolPieces = chunk : toolPieces state }
  | mode == Reasoning && showThink = do
      open label state
      T.putStr $ dim (colored state) $ visibleText chunk
      hFlush stdout
      pure state { opened = True, renderedReasoning = True }
  | mode == Reasoning && not (opened state) && interactive state = do
      clear state
      T.putStr $ dim (colored state) "... thinking"
      hFlush stdout
      pure state
  | mode == Answer = do
      let raw = whitespace state <> chunk
          body = if null (pieces state) then T.stripStart raw else raw
          visible = T.stripEnd body
          rest = T.drop (T.length visible) body
      if T.null visible then pure state { whitespace = rest } else do
        open label state
        when (renderedReasoning state && null (pieces state)) $ putStrLn ""
        T.putStr $ visibleText visible
        hFlush stdout
        pure state { pieces = visible : pieces state, whitespace = rest, opened = True }
  | otherwise = pure state

reasoning ∷ IORef Render → Text → Bool → Text → IO ()
reasoning ref label showThink text = do
  state <- readIORef ref
  emit label showThink Reasoning text state >>= writeIORef ref

feed ∷ IORef Render → Text → Bool → Bool → Text → IO ()
feed ref label showThink web chunk = do
  state <- readIORef ref
  scan (region state) (pending state <> chunk) state
  where
    scan Done _ state = writeIORef ref state { region = Done, pending = "" }
    scan mode buffer state =
      case hits of
        [] -> do
          let prefixes = [T.drop n buffer | n <- [max 0 (T.length buffer - 11) .. T.length buffer]]
              partial p = any (\(tag, _) -> p /= tag && p `T.isPrefixOf` tag) tags
              rest = maybe "" id (find partial prefixes)
          next <- emit label showThink mode (T.dropEnd (T.length rest) buffer) state
          writeIORef ref next { region = mode, pending = rest }
        _ -> do
          let (before, after, nextMode) = minimumBy (comparing (\(a, _, _) -> T.length a)) hits
          emit label showThink mode before state >>= scan nextMode after
      where
        tags = case mode of
          Answer    -> [("<think>", Reasoning)] <> [("<tool_call>", Tool) | web]
          Reasoning -> [("</think>", Answer)]
          Tool      -> [("</tool_call>", Done)]
        hits = [(before, T.drop (T.length tag) rest, next) | (tag, next) <- tags,
                let (before, rest) = T.breakOn tag buffer, not (T.null rest)]

finish ∷ IORef Render → Text → Bool → Maybe Text → [Text] → Bool → Int → IO Result
finish ref label showThink reason problems cancelled units = do
  state <- readIORef ref
  final <- if cancelled || not (null problems) then pure state
           else emit label showThink (region state) (pending state) state
  if opened final then putStrLn "" else clear final
  let tool = T.strip $ T.concat $ reverse $ toolPieces final
      completeCall = region final == Done
      -- Some models stop after the JSON and omit the closing tag.
      bufferedCall = region final == Tool && not cancelled && null problems
      call = if (completeCall || bufferedCall) && not (T.null tool) then Just tool else Nothing
  pure $ Result (T.concat $ reverse $ pieces final) call reason problems cancelled units
