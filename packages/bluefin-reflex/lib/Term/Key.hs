module Term.Key (Key (..), withRawInput, readKey) where

import Control.Exception (bracket)
import Relude
import System.Console.ANSI (hideCursor, showCursor)
import System.IO (getChar, hGetEcho, hSetEcho, hWaitForInput)

-- | A key press read from a terminal in non-canonical mode.
data Key
  = KeyChar Char
  | KeyPageUp
  | KeyPageDown
  | -- | Ctrl-D.
    KeyEof
  | -- | Any other escape sequence or lone Escape.
    KeyOther
  deriving stock (Eq, Show)

-- | Switch stdin to unbuffered, non-echoing input and hide the cursor for the
-- action; restores buffering, echo and cursor afterwards, also on exceptions.
withRawInput ∷ IO a → IO a
withRawInput = \act →
  bracket
    ( do
        buffering ← hGetBuffering stdin
        echo ← hGetEcho stdin
        hSetBuffering stdin NoBuffering
        hSetEcho stdin False
        hideCursor
        pure (buffering, echo)
    )
    ( \(buffering, echo) → do
        hSetBuffering stdin buffering
        hSetEcho stdin echo
        showCursor
        hFlush stdout
    )
    (const act)

-- | Read one key; expects 'withRawInput'.
readKey ∷ IO Key
readKey = do
  c ← getChar
  case c of
    '\EOT' → pure KeyEof
    '\ESC' → do
      more ← hWaitForInput stdin 50
      if more then readCsi else pure KeyOther
    _ → pure (KeyChar c)

readCsi ∷ IO Key
readCsi = do
  c ← getChar
  if c /= '['
    then pure KeyOther
    else do
      body ← collect
      pure case body of
        "5~" → KeyPageUp
        "6~" → KeyPageDown
        _ → KeyOther
 where
  collect = do
    ch ← getChar
    if ch >= '@' && ch <= '~' then pure [ch] else (ch :) <$> collect
