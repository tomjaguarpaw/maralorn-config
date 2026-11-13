module StatusScript.Modules.Vikunja (tasks) where

import Data.Sequence qualified as Seq
import Data.String.Interpolate (i)
import Network.Wreq (Options, param)
import Optics hiding (Empty)
import Reflex
import Reflex.Host.Headless (MonadHeadlessApp)
import Relude
import StatusScript.CommandUtil
import StatusScript.Env
import StatusScript.Matrix
  ( MatrixConfig
  , MatrixItem (..)
  , MatrixOptions (..)
  , fetchMatrix
  , fetchVisible
  , nowAndNext
  , parseChecklist
  , readMatrixConfig
  , taskChar
  , truncateSubTask
  )
import StatusScript.Mode
import StatusScript.Modules.GitHub (getToken)
import StatusScript.Modules.Habitica (habiticaOptions, habiticaUserId)
import StatusScript.ReflexUtil
import StatusScript.Warnings
import Vikunja

checklistBucket ∷ Bucket
checklistBucket = 57

checklistProject, checklistView ∷ Int
checklistProject = 40
checklistView = 132

bucketOpts ∷ Bucket → Options → Options
bucketOpts bucket = (set (lensVL (param "filter")) ["bucket_id=" <> show bucket])

data Level = Active | Upcoming | Listing

getTasks ∷ MatrixConfig → Modes → IO (Seq Warning)
getTasks config (mode, _) = do
  opts ← defaultOptions
  habitica ← habiticaOptions =<< habiticaUserId
  github ← getToken
  visible ← fetchVisible config
  (items, problems) ← fetchMatrix config MkMatrixOptions{vikunja = opts, habitica, github}
  let
    sortmode =
      on_mode (\case Sort → True; _ → False) $
        (taskWarnings "Inbox" inboxChar Listing <$> fetchAll (MkQuery opts [i|#{url}/projects/-2/tasks|] False))
          <> ( taskWarnings "Unsortiert" unsortedChar Listing
                 <$> fetchAll (MkQuery opts [i|#{url}/projects/-3/tasks|] False)
             )
    checklist =
      on_mode (/= DND) $
        taskWarnings "Checklisten" checklistChar Active
          <$> fetchAll
            ( MkQuery
                ((over (lensVL (param "filter")) (fmap ("start_date<=now-2h && " <>))) $ bucketOpts checklistBucket opts)
                [i|#{url}/projects/#{checklistProject}/views/#{checklistView}/tasks|]
                False
            )
    matrix = case nowAndNext config visible items of
      [] → [nothingThere]
      now : next → nowWarning now : if mode == Normal then nextWarning <$> next else []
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
  fold <$> sequence [sortmode, checklist, pure (Seq.fromList (matrix <> problemWarnings))]
 where
  on_mode f x = if f mode then x else pure mempty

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

checklistChar, unsortedChar, inboxChar, missingChar, activeChar ∷ Char
checklistChar = toEnum 0xf10d5 -- nf-md-clipboard_list_outline
inboxChar = toEnum 0xf1272 -- nf-md-inbox_full
unsortedChar = toEnum 0xebba -- nf-cod-type_hierarchy_sub
missingChar = toEnum 0xf12ed -- nf-md-checkbox_blank_off_outline
activeChar = toEnum 0xf070e -- nf-md-run

taskWarnings ∷ Text → Char → Level → Seq (a, Task) → Seq Warning
taskWarnings t c d = fmap (taskWarning t c d . snd) . Seq.sortOn (view (_2 % #position))

taskWarning ∷ Text → Char → Level → Task → Warning
taskWarning heading group' level t =
  MkWarning
    { description = t.title : ffor subtasks (\s → [i|#{taskChar}  #{s}|])
    , heading
    , barDisplay = case level of
        Listing → Count
        Active → Text case subtasks of
          [] → t.title
          s : _ → s
        Upcoming → None
    , group = group'
    , subgroup = Nothing
    }
 where
  subtasks = truncateSubTask <$> parseChecklist t.description

nothingThere ∷ Warning
nothingThere =
  MkWarning
    { description = []
    , heading = "Jetzt"
    , barDisplay = Text "Kein Task aktiv"
    , group = missingChar
    , subgroup = Nothing
    }

tasks ∷ MonadHeadlessApp t m ⇒ Env → Dynamic t Modes → m (Dynamic t [Warning])
tasks env mode = do
  config ← liftIO readMatrixConfig
  tick ← taggedAndUpdated mode <$> tickEvent 60
  ev ← performEventThreaded env tick (retryIndefinite 60 . getTasks config)
  holdDyn mempty (toList <$> ev)
