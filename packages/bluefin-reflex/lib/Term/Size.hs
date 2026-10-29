{-# LANGUAGE CApiFFI #-}

module Term.Size (TermSize (..), getTermSize, withResizeCounter) where

import Control.Exception (bracket)
import Foreign (Ptr, allocaBytes, peekByteOff)
import Foreign.C.Types (CInt (..), CULong (..))
import Relude
import System.Posix.Signals (Handler (Catch), installHandler)
import System.Posix.Signals.Exts (windowChange)

-- | The terminal's size in character cells and in pixels.
data TermSize = MkTermSize
  { rows ∷ Int
  , cols ∷ Int
  , pixelWidth ∷ Int
  , pixelHeight ∷ Int
  }
  deriving stock (Eq, Show)

foreign import capi "sys/ioctl.h value TIOCGWINSZ" tiocgwinsz ∷ CULong

foreign import capi unsafe "sys/ioctl.h ioctl" c_ioctl ∷ CInt → CULong → Ptr () → IO CInt

-- | Size of the terminal on stdout. Falls back to 80x24 cells when stdout is
-- no terminal, and to 10x20-pixel cells when the terminal reports no pixel size.
getTermSize ∷ IO TermSize
getTermSize = allocaBytes 8 \p → do
  result ← c_ioctl 1 tiocgwinsz p
  let field ∷ Int → IO Int
      field off = fromIntegral <$> (peekByteOff p off ∷ IO Word16)
  (r, c, xp, yp) ←
    if result /= 0
      then pure (0, 0, 0, 0)
      else (,,,) <$> field 0 <*> field 2 <*> field 4 <*> field 6
  let (rows, cols) = if r == 0 || c == 0 then (24, 80) else (r, c)
  pure
    MkTermSize
      { rows
      , cols
      , pixelWidth = if xp == 0 then cols * 10 else xp
      , pixelHeight = if yp == 0 then rows * 20 else yp
      }

-- | Run the action with a counter that a SIGWINCH handler increments; the
-- previous handler is restored afterwards, also on exceptions.
withResizeCounter ∷ (TVar Int → IO a) → IO a
withResizeCounter = \f → do
  counter ← newTVarIO 0
  bracket
    (installHandler windowChange (Catch (atomically (modifyTVar' counter (+ 1)))) Nothing)
    (\old → installHandler windowChange old Nothing)
    (const (f counter))
