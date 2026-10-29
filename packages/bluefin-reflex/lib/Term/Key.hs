module Term.Key (Key (..), withRawInput, readKey) where

import Control.Exception (bracket, uninterruptibleMask)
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

-- | Read one key; expects 'withRawInput'. An escape sequence is read to its end
-- even when the thread is cancelled meanwhile, so no part of it is left for the
-- next reader.
readKey ∷ IO Key
readKey = uninterruptibleMask \restore → do
  c ← restore getChar
  case c of
    '\EOT' → pure KeyEof
    '\ESC' → escape
    _ → pure (KeyChar c)

escape ∷ IO Key
escape =
  ifM
    pending
    ( getChar >>= \case
        '[' → csi []
        'O' → ifM pending (KeyOther <$ getChar) (pure KeyOther)
        _ → pure KeyOther
    )
    (pure KeyOther)

csi ∷ String → IO Key
csi acc =
  ifM
    pending
    ( getChar >>= \ch →
        if ch >= '@' && ch <= '~'
          then pure case reverse (ch : acc) of
            "5~" → KeyPageUp
            "6~" → KeyPageDown
            _ → KeyOther
          else csi (ch : acc)
    )
    (pure KeyOther)

pending ∷ IO Bool
pending = hWaitForInput stdin 50
