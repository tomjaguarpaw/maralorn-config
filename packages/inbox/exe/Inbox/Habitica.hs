-- | Habitica todos as items of the inbox queue.
module Inbox.Habitica (habiticaTodoItems) where

import Inbox (Action (..), Item (..), attempt, plainTypst, typstText)
import Network.Wreq qualified as Wreq
import Relude
import StatusScript.Modules.Habitica (Todo (..), completeTodo, fetchTodos, habiticaOptions, habiticaUserId)

-- | The open todos. A failure to fetch them becomes a single item showing the error, so it does
--   not hide the rest of the queue.
habiticaTodoItems ∷ IO (Seq Item)
habiticaTodoItems = either (pure . errorItem) id <$> attempt fetchItems

errorItem ∷ Text → Item
errorItem err = MkItem{key = "habitica:error", version = "", open = pure (plainTypst ("Habitica: " <> err), mempty)}

fetchItems ∷ IO (Seq Item)
fetchItems = do
  options ← habiticaOptions =<< habiticaUserId
  todos ← fetchTodos options
  pure (fromList (todoItem options <$> todos))

todoItem ∷ Wreq.Options → Todo → Item
todoItem options todo =
  MkItem
    { key = "habitica:" <> todo.id
    , version = todo.text
    , open = pure (typstText todo.text, one ("Erledigt", Act (completeTodo options todo.id)))
    }
