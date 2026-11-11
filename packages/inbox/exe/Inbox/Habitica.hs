-- | Habitica todos that no day plan schedules yet, as items of the inbox queue.
module Inbox.Habitica (habiticaTodoItems) where

import Data.Set qualified as Set
import Data.Time (getZonedTime, zonedTimeToLocalTime)
import Inbox (Action (..), Item (..), attempt, plainTypst, typstText)
import Inbox.DayPlan (planAction)
import Network.Wreq qualified as Wreq
import Relude
import StatusScript.DayPlan (Single (..))
import StatusScript.DayPlan.Files (Config (..), scheduled)
import StatusScript.Modules.Habitica (Todo (..), completeTodo, fetchTodos, habiticaOptions)

-- | The open todos that are not referenced by a block of a day plan that is not yet over.
--   A failure to fetch them becomes a single item showing the error, so it does not hide the
--   rest of the queue.
habiticaTodoItems ∷ Config → IO (Seq Item)
habiticaTodoItems cfg = either (pure . errorItem) id <$> attempt (fetchItems cfg)

errorItem ∷ Text → Item
errorItem err = MkItem{key = "habitica:error", version = "", open = pure (plainTypst ("Habitica: " <> err), mempty)}

fetchItems ∷ Config → IO (Seq Item)
fetchItems cfg = do
  options ← habiticaOptions cfg.habiticaUserId
  todos ← fetchTodos options
  now ← zonedTimeToLocalTime <$> getZonedTime
  planned ← scheduled cfg now
  pure . fromList $
    [ todoItem options cfg todo
    | todo ← todos
    , not (Set.member (HabiticaTodo todo.id) planned)
    ]

todoItem ∷ Wreq.Options → Config → Todo → Item
todoItem options cfg todo =
  MkItem
    { key = "habitica:" <> todo.id
    , version = todo.text
    , open =
        pure
          ( typstText todo.text
          , fromList
              [ ("In Tagesplan", planAction cfg Act (HabiticaTodo todo.id) todo.text)
              , ("Erledigt", Act (completeTodo options todo.id))
              ]
          )
    }
