{-# LANGUAGE Arrows #-}

-- | @inbox@ — decide on one item at a time, taken from a list of queues.
--
-- Items that were handled or skipped are remembered by key for the session,
-- because sources such as vikunja-watch lag behind and would otherwise list
-- them again.
module Inbox (Queue (..), Item (..), Action (..), inboxApp, typstText) where

import Bluefin.Dialog (App, Dialog, Prompt (..), effectIO, select, text)
import Bluefin.IO (IOE)
import Control.Arrow (returnA)
import Data.Sequence (Seq (..))
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.String.Interpolate (i)
import Data.Text qualified as Text
import Reflex qualified
import Relude

-- | A source of items to decide on one at a time, e.g. the Vikunja inbox or a mail folder.
data Queue = MkQueue
  { name ∷ Text
  -- ^ Shown above every item of this queue.
  , fetch ∷ IO (Seq Item)
  -- ^ The items currently pending, in processing order. Called again before every item.
  }

-- | One pending thing and what can be done with it.
data Item = MkItem
  { key ∷ Text
  -- ^ Identifies the item across fetches, unique over all queues. Items handled in this
  --   session are not offered again even if their source still lists them.
  , describe ∷ IO Text
  -- ^ Typst source shown for the item. Only run for the item on screen.
  , actions ∷ Seq (Text, Action)
  -- ^ Labelled choices, in display order.
  }

-- | What choosing an action does. Every follow-up question can be left with “Zurück”.
data Action
  = -- | Do it right away.
    Act (IO ())
  | -- | Ask a follow-up question (typst) and continue with the picked option.
    Choose Text (Seq (Text, Action))
  | -- | Ask for a line of text (typst question); 'Left' is an error shown while asking again.
    Ask Text (Text → Either Text (IO ()))

-- | Work through the queues in order, one item at a time, for as long as the page is open.
inboxApp ∷ Reflex.Reflex t ⇒ IOE e → [Queue] → App e t
inboxApp io queues = proc () → processQueues io queues ⤙ mempty

processQueues ∷ Reflex.Reflex t ⇒ IOE e → [Queue] → Dialog e t (Set Text) ()
processQueues io queues = proc handled → do
  next ← effectIO io (nextItem queues) ⤙ handled
  case next of
    Nothing → do
      _ ← select ⤙ MkPrompt "Alles erledigt." (one ("Neu laden", ()))
      processQueues io queues ⤙ handled
    Just (msg, item) → do
      choice ← select ⤙ MkPrompt msg (fmap (fmap Just) item.actions <> one ("Überspringen", Nothing))
      done ← case choice of
        Nothing → returnA ⤙ True
        Just action → runAction io ⤙ action
      processQueues io queues ⤙ if done then Set.insert item.key handled else handled

-- | 'False' when the user went back.
runAction ∷ Reflex.Reflex t ⇒ IOE e → Dialog e t Action Bool
runAction io = proc action → case action of
  Act act → effectIO io (True <$) ⤙ act
  Choose question opts → do
    picked ← select ⤙ MkPrompt question (fmap (fmap Just) opts <> one ("Zurück", Nothing))
    case picked of
      Nothing → returnA ⤙ False
      Just next → runAction io ⤙ next
  Ask question parse → askAgain io ⤙ (question, parse, Nothing)

askAgain ∷ Reflex.Reflex t ⇒ IOE e → Dialog e t (Text, Text → Either Text (IO ()), Maybe Text) Bool
askAgain io = proc (question, parse, err) → do
  answer ← text ⤙ MkPrompt (askPrompt question err) ("", mempty)
  case parse . Text.strip <$> answer of
    Nothing → returnA ⤙ False
    Just (Left problem) → askAgain io ⤙ (question, parse, Just problem)
    Just (Right act) → effectIO io (True <$) ⤙ act
 where
  askPrompt question = \case
    Nothing → question
    Just problem → [i|#{question}\n\n#{typstText problem}|]

nextItem ∷ [Queue] → Set Text → IO (Maybe (Text, Item))
nextItem queues handled = case queues of
  [] → pure Nothing
  queue : rest → do
    pending ← Seq.filter ((`Set.notMember` handled) . (.key)) <$> queue.fetch
    case pending of
      item :<| _ → do
        body ← item.describe
        let name = queue.name
            count = length pending
        pure $ Just ([i|#{typstText name} — #{count} offen\n\n#{body}|], item)
      Empty → nextItem rest handled

-- | Typst markup that displays the given text literally.
typstText ∷ Text → Text
typstText t = "#\"" <> Text.concatMap escape t <> "\""
 where
  escape = \case
    '\\' → "\\\\"
    '"' → "\\\""
    '\n' → "\\n"
    '\r' → "\\r"
    c → one c
