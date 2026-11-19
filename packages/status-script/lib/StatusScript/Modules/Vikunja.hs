module StatusScript.Modules.Vikunja (tasks) where

import Data.String.Interpolate (i)
import Optics hiding (Empty)
import Reflex
import Reflex.Host.Headless (MonadHeadlessApp)
import Relude
import StatusScript.Env
import StatusScript.Matrix
  ( MatrixConfig
  , MatrixItem (..)
  , MatrixOptions (..)
  , fetchMatrix
  , fetchVisible
  , habiticaQueue
  , nowAndNext
  , readMatrixConfig
  , taskChar
  )
import StatusScript.Mode
import StatusScript.Modules.GitHub (getToken)
import StatusScript.Modules.Habitica (habiticaOptions, habiticaUserId)
import StatusScript.ReflexUtil
import StatusScript.Warnings
import Vikunja

-- | The matrix's warnings, and whether a due Habitica daily names the Reviews queue.
matrixWarnings ∷ MatrixConfig → MatrixOptions → Modes → IO ([Warning], Bool)
matrixWarnings config options (mode, workMode) = do
  visible ← fetchVisible config workMode
  (items, problems) ← fetchMatrix config options
  let
    matrix = case nowAndNext config visible items of
      [] → []
      shown : following → nowWarning shown : if mode == Normal then nextWarning <$> following else []
    problemWarnings =
      [ MkWarning
          { description = problems
          , heading = "Probleme"
          , barDisplay = None
          , group = missingChar
          , subgroup = Nothing
          }
      | not (null problems)
      ]
  pure (matrix <> problemWarnings, "Reviews" `elem` Relude.mapMaybe habiticaQueue items)

nowWarning ∷ MatrixItem → Warning
nowWarning item =
  MkWarning
    { description = item.title : ffor item.subtasks (\s → [i|#{taskChar}  #{s}|])
    , heading = "Jetzt"
    , barDisplay = Text case item.subtasks of
        [] → item.title
        s : _ → s
    , group = activeChar
    , subgroup = Nothing
    }

nextWarning ∷ MatrixItem → Warning
nextWarning item =
  MkWarning
    { description = [item.title]
    , heading = "Danach"
    , barDisplay = None
    , group = item.icon
    , subgroup = Nothing
    }

missingChar, activeChar ∷ Char
missingChar = toEnum 0xf12ed -- nf-md-checkbox_blank_off_outline
activeChar = toEnum 0xf070e -- nf-md-run

nothingThere ∷ Warning
nothingThere =
  MkWarning
    { description = []
    , heading = "Jetzt"
    , barDisplay = Text "Kein Task aktiv"
    , group = missingChar
    , subgroup = Nothing
    }

-- | At most one warning keeps a text in the bar, the first; "Kein Task aktiv" only if none has one.
topbar ∷ [Warning] → [Warning]
topbar warnings
  | any (has (#barDisplay % #_Text)) warnings = flip evalState False $ forM warnings \warning → do
      found ← get
      put (found || has (#barDisplay % #_Text) warning)
      pure if found then warning & #barDisplay .~ None else warning
  | otherwise = nothingThere : warnings

-- | The task warnings, and whether a due Habitica daily names the Reviews queue.
tasks ∷ MonadHeadlessApp t m ⇒ Env → Dynamic t Modes → m (Dynamic t [Warning], Dynamic t Bool)
tasks env mode = do
  config ← liftIO readMatrixConfig
  vikunja ← liftIO defaultOptions
  habitica ← liftIO (habiticaOptions =<< habiticaUserId)
  github ← liftIO getToken
  tick ← taggedAndUpdated mode <$> tickEvent 60
  matrix ← performEventThreaded env tick (matrixWarnings config MkMatrixOptions{vikunja, habitica, github})
  matrixDyn ← holdDyn ([], False) matrix
  pure ((\(m, _) → topbar m) <$> matrixDyn, snd <$> matrixDyn)
