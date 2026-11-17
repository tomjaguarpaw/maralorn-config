{-# LANGUAGE Arrows #-}

-- | @inbox@ — decide on one item at a time, taken from a list of queues.
-- It starts in a main menu with a summary, from which the queues are worked through.
--
-- Items that were handled or skipped are remembered by key for the session,
-- because sources such as vikunja-watch lag behind and would otherwise list
-- them again. Skipped items stay hidden until “Übersprungene zurücksetzen” in the menu or until they change.
module Inbox
  ( Queue (..)
  , Item (..)
  , Action (..)
  , Menu (..)
  , MenuEntry (..)
  , Focus (..)
  , Loaded
  , attempt
  , headerTypst
  , inboxApp
  , parseDay
  , plainTypst
  , shortDate
  , typstLiteral
  , typstText
  , urlAt
  , withNote
  )
where

import Bluefin.Dialog
  ( App
  , Dialog
  , Loader (..)
  , Prompt (..)
  , editor
  , effectIO
  , effectIOLoader
  , sampleDyn
  , search
  , select
  , selectDyn
  , typstString
  , untilLeft
  , untilLeftState
  , validatedText
  )
import Bluefin.IO (IOE)
import Control.Arrow (returnA)
import Control.Concurrent.Async (mapConcurrently)
import Control.Exception (Handler (..), IOException, catches)
import Data.Char (isSpace)
import Data.List (lookup)
import Data.Map.Strict qualified as Map
import Data.Sequence (Seq (..))
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.String.Interpolate (i)
import Data.Text qualified as Text
import Data.Time
  ( Day
  , DayOfWeek (..)
  , LocalTime (..)
  , ZonedTime
  , dayOfWeek
  , defaultTimeLocale
  , diffDays
  , diffUTCTime
  , formatTime
  , toGregorian
  , zonedTimeToLocalTime
  , zonedTimeToUTC
  )
import Data.Time.Format.ISO8601 (iso8601ParseM)
import GitHub qualified
import Inbox.Worker (Worker, run, start)
import Network.HTTP.Client (HttpException (..), HttpExceptionContent (..), host, responseStatus)
import Network.HTTP.Types (statusCode, statusMessage)
import Network.Wreq (JSONError)
import Reflex qualified
import Relude
import System.Exit (ExitCode (..))
import System.IO (hPutStrLn)
import System.Process.Typed (ExitCodeException (..))
import Vikunja (NewTask (..))

-- | Data as last loaded in the background: 'Nothing' until the first load finished, 'Left' when
--   no load has succeeded yet.
type Loaded a = Maybe (Either Text a)

-- | A source of items to decide on one at a time, e.g. a group of mail folders or the Vikunja inbox.
data Queue = MkQueue
  { name ∷ Text
  -- ^ Shown above every item of this queue.
  , unread ∷ Bool
  -- ^ Whether its items count as unread in the item header.
  , fetch ∷ IO (Seq Item)
  -- ^ The items currently pending, in processing order. Called again before every item.
  }

-- | One pending thing and what can be done with it.
data Item = MkItem
  { key ∷ Text
  -- ^ Identifies the item across fetches, unique over all queues. Items handled in this
  --   session are not offered again even if their source still lists them.
  , version ∷ Text
  -- ^ Differs once the item's content changed, so a skipped item is offered again. Constant for
  --   items whose key already changes with their content.
  , open ∷ IO (Text, Seq (Text, Action))
  -- ^ Typst source shown for the item and its labelled choices in display order.
  --   Only run for the item on screen.
  }

-- | What choosing an action does. Every follow-up question can be left with “Zurück”.
data Action
  = -- | Do it right away.
    Act (IO ())
  | -- | Show the given item in place of this one until its source lists it changed; the effect,
    --   which makes the change, runs in the background.
    Edit Item (IO ())
  | -- | Do it, then show the item again with its choices; for local effects such as opening a link.
    Run (IO ())
  | -- | Ask a follow-up question (typst) and continue with the picked option.
    Choose Text (Seq (Text, Action))
  | -- | Load options when the question (typst) is shown and let the user find one by typing
    --   part of its label.
    Search Text (IO (Seq (Text, Action)))
  | -- | Ask for a line of text (typst question, then the suggested answer) and continue with
    --   the resulting action; 'Left' is an error shown while asking again.
    Ask Text Text (Text → Either Text Action)
  | -- | Show plain text in full, outside the typst prompt, then return to the item's choices.
    Display Text
  | -- | Run the IO once chosen and continue with the action it returns, e.g. to fetch what
    --   a series of follow-up questions is built from.
    Load (IO Action)

-- | The start screen, shown again whenever a run through the queues or a menu action ends.
data Menu = MkMenu
  { summary ∷ [(Text, Text)] → Text
  -- ^ Typst, given the queue name and 'Item.key' of every pending item (handled ones not counted).
  , entries ∷ Seq (Text, MenuEntry)
  -- ^ In display order; “Aktualisieren” is appended after these.
  , listed ∷ Set Text
  -- ^ Titles of the items the menu could offer as „Jetzt“, so finished ones can be forgotten
  --   once a load no longer lists them.
  }

-- | What choosing a menu entry does.
data MenuEntry
  = -- | Work through all queues until “Hauptmenü” or until no item is left.
    WorkThrough
  | -- | Follow the action, then show the menu again.
    Perform Action
  | -- | Work through only the queues the focus names; once that finishes its item, go on with the
    --   focus the menu offers next.
    WorkOn Focus
  | -- | Remember the key as hidden for the session, then show the menu again.
    Hide Text
  | -- | Run the effect; once it succeeded the item of this title is left out of the menu until
    --   a load no longer lists it.
    Finish Text (IO ())

-- | A Habitica checklist entry bound to a queue by name.
data Focus = MkFocus
  { queue ∷ Text
  -- ^ Queues with exactly this name are worked through; both mail passes share their name.
  , title ∷ Text
  -- ^ The menu's title for the entry, left out of the menu like one finished with 'Finish' once
  --   'finish' succeeded.
  , finish ∷ IO ()
  -- ^ Run once those queues have no item left apart from ones handled this session.
  }

-- | Show the menu for as long as the page is open. On each visit it shows the matrix and the
--   queues it last loaded while both load again in the background.
--   Working through the queues loads them all again while an item is shown, and takes the next
--   item from that load; a run starts from the queues on screen.
--   The given menu is shown until the loaded one arrives, and in its place if loading fails.
--   The loaded menu leaves out the titles hidden with 'Hide' or finished with 'Finish' or by a focus run; a failed
--   load keeps the menu that loaded before it and notes the failure.
inboxApp ∷ Reflex.Reflex t ⇒ IOE e → Worker → IO [Queue] → Menu → IO (Set Text → Menu) → App e t
inboxApp io worker queues placeholder menu = proc () → do
  menuLoader ←
    effectIOLoader
      io
      keepMenu
      (const (either (MkLoadedMenu Nothing . Just) (\m → MkLoadedMenu (Just m) Nothing) <$> attempt menu))
      ⤙
        ()
  queueLoader ← effectIOLoader io const (loadQueues worker queues) ⤙ ()
  untilLeftState (menuStep io worker placeholder)
    ⤙
      (MkSources{menu = menuLoader, queues = queueLoader}, MkHandled mempty mempty mempty mempty)
 where
  keepMenu new old = MkLoadedMenu{menu = new.menu <|> old.menu, failure = new.failure}

-- | One visit of the menu; the remembered keys afterwards.
menuStep
  ∷ Reflex.Reflex t ⇒ IOE e → Worker → Menu → Dialog e t (Sources t, Handled) (Either () Handled)
menuStep io worker placeholder = proc (sources, remembered) → do
  effectIO io (\(s, h) → s.menu.reload () *> void (s.queues.reload (Nothing, h))) ⤙ (sources, remembered)
  (choice, shown) ← selectDyn ⤙ menuPrompt placeholder remembered <$> sources.menu.latest <*> sources.queues.latest
  current ← sampleDyn ⤙ sources.menu.latest
  let prune render = remembered{finished = Set.intersection remembered.finished (render remembered.hidden).listed}
      handled = maybe remembered prune (current >>= (.menu))
  case choice of
    Refresh → returnA ⤙ Right handled
    Entry (Hide key) → returnA ⤙ Right handled{hidden = Set.insert key handled.hidden}
    Entry WorkThrough → do
      handled' ← workThrough ⤙ (sources.queues, Nothing, handled, pure <$> shown)
      returnA ⤙ Right handled'
    Entry (WorkOn focus) → do
      handled' ← untilLeftState focusRun ⤙ (sources, (focus, handled, pure <$> shown))
      returnA ⤙ Right handled'
    ResetSkipped → do
      handled' ←
        workThrough ⤙ (sources.queues, Nothing, handled{skipped = mempty, hidden = mempty, finished = mempty}, pure <$> shown)
      returnA ⤙ Right handled'
    Entry (Finish title act) → do
      result ← effectIO io (run worker . attempt) ⤙ act
      case result of
        Left err → do
          _ ← editor ⤙ MkPrompt "" err
          returnA ⤙ Right handled
        Right () → returnA ⤙ Right handled{finished = Set.insert title handled.finished}
    Entry (Perform action) → do
      outcome ← runAction io ⤙ action
      case outcome of
        StillOpen → returnA ⤙ Right handled
        Changed → returnA ⤙ Right handled
        Finishing act → do
          result ← effectIO io (run worker . attempt) ⤙ act
          case result of
            Left err → do
              _ ← editor ⤙ MkPrompt "" err
              returnA ⤙ Right handled
            Right () → returnA ⤙ Right handled
 where
  -- \| A run through the queues, then the failures of its effects; the remembered keys afterwards.
  workThrough = proc (loader, focus, handled, upcoming) → do
    left ← untilLeftState (offerNext io worker) ⤙ (loader, MkProgress{focus, handled, upcoming, running = mempty})
    broken ← effectIO io (atomically . awaitFailures) ⤙ left.running
    reportFailures ⤙ (broken, left.handled)

  -- \| A run through the focus's queues; once it finished its item, the run for the focus the
  --   last loaded menu offers next without it, if any.
  focusRun = proc (sources, (focus, handled, upcoming)) → do
    handled' ← workThrough ⤙ (sources.queues, Just focus, handled, upcoming)
    loaded ← sampleDyn ⤙ sources.menu.latest
    let next = do
          guard (Set.member focus.title handled'.finished)
          render ← loaded >>= (.menu)
          viaNonEmpty head [f | (_, WorkOn f) ← toList (render (handled'.hidden <> handled'.finished)).entries]
    returnA ⤙ maybe (Left handled') (\f → Right (f, handled', Nothing)) next

-- | What was picked in the menu.
data MenuChoice
  = -- | One of the menu's own entries.
    Entry MenuEntry
  | -- | Forget the skipped, the hidden and the finished items and work through all queues.
    ResetSkipped
  | -- | Show the menu again; it loads afresh while the last loaded one is shown.
    Refresh

-- | Every queue with its items, fetched together, and the item a run would take next, opened.
data Queues = MkQueues
  { fetched ∷ Either Text [(Queue, Either Text (Seq Item))]
  -- ^ As from 'fetchQueues'.
  , upcoming ∷ Maybe Offer
  -- ^ The item 'pending' finds for the focus and remembered keys of the load, opened; 'Nothing'
  --   when it finds none or a queue it needs could not be fetched.
  }

-- | The menu as last loaded; a failed load keeps the menu that loaded before it.
data LoadedMenu = MkLoadedMenu
  { menu ∷ Maybe (Set Text → Menu)
  -- ^ The newest menu that loaded, for the titles left out; 'Nothing' until one has.
  , failure ∷ Maybe Text
  -- ^ Why the newest load failed, as from 'attempt'; 'Nothing' when it succeeded.
  }

-- | What the start screen shows, loaded in the background on every visit and shown with its
--   last loaded value until the new one arrives.
data Sources t = MkSources
  { menu ∷ Loader t () LoadedMenu
  -- ^ The menu for the titles hidden with 'Hide' or finished with 'Finish' or by a focus run.
  , queues ∷ Loader t (Maybe Focus, Handled) Queues
  -- ^ The queues, for the counts and the next item of a run, loaded for a run's focus and the
  --   remembered keys.
  }

-- | Fetch every queue, then open the item a run with the focus and remembered keys would take
--   next, as one job on the worker, so no effect renames mail files while they are listed or opened.
loadQueues ∷ Worker → IO [Queue] → (Maybe Focus, Handled) → IO Queues
loadQueues worker queues (focus, h) = run worker do
  fetched ← fetchQueues queues
  upcoming ← case pending focus h fetched of
    Right (Ready (_, open)) → Just <$> open
    _ → pure Nothing
  pure MkQueues{fetched, upcoming}

-- | The menu with what has loaded so far; every option carries the queues its counts were taken from.
menuPrompt
  ∷ Menu → Handled → Maybe LoadedMenu → Maybe Queues → Prompt (Seq (Text, (MenuChoice, Maybe Queues)))
menuPrompt placeholder handled loaded queues =
  let fetched = maybe (Right []) (.fetched) queues
      skipped = skippedCount handled fetched
      skippedNote = if skipped == 0 then "" else [i| (#{skipped} übersprungen)|] ∷ Text
      waiting =
        [ (queue.name, item.key)
        | Right queues' ← [fetched]
        , (queue, Right items) ← queues'
        , item ← toList items
        , not (isHandled handled item)
        ]
      (summary, entries) = case loaded of
        Nothing → (placeholder.summary waiting, placeholder.entries)
        Just MkLoadedMenu{menu = Nothing, failure} → (foldMap plainTypst failure, placeholder.entries)
        Just MkLoadedMenu{menu = Just render, failure} →
          let m = render (handled.hidden <> handled.finished)
           in ( m.summary waiting <> foldMap (\err → "\n\n" <> plainTypst (fromMaybe err (viaNonEmpty head (lines err)))) failure
              , m.entries
              )
   in MkPrompt
        (summary <> foldMap (\q → "\n\n" <> queueCounts handled q.fetched <> skippedNote) queues)
        ( fmap (fmap ((,queues) . Entry)) entries
            <> fromList
              [ ("Übersprungene zurücksetzen", (ResetSkipped, queues))
              | skipped > 0 || not (Set.null handled.hidden) || not (Set.null handled.finished)
              ]
            <> one ("Aktualisieren", (Refresh, queues))
        )

-- | What the session remembers: item keys, so lagging sources do not offer them again, and titles the menu leaves out.
data Handled = MkHandled
  { done ∷ Set Text
  -- ^ Items an action finished.
  , skipped ∷ Map Text Text
  -- ^ Items passed over with “Überspringen”, by key, with their version at the time. Offered
  --   again after “Übersprungene zurücksetzen” in the menu or once their version differs. A run
  --   without a focus that finds no item left forgets the ones no queue lists in that version any
  --   more.
  , hidden ∷ Set Text
  -- ^ Keys hidden with 'Hide', given to the menu each time it is loaded. Cleared by
  --   “Übersprungene zurücksetzen” along with the finished titles, never pruned.
  , finished ∷ Set Text
  -- ^ Titles finished with 'Finish' or by a focus run, left out of the menu until a load no longer lists them or
  --   “Übersprungene zurücksetzen” is chosen.
  }

-- | Whether the item is not to be offered: an action finished it, or it was skipped and has not changed since.
isHandled ∷ Handled → Item → Bool
isHandled h item = Set.member item.key h.done || Map.lookup item.key h.skipped == Just item.version

-- | How following an action ended.
data Outcome
  = -- | The item is still open and unchanged: “Zurück”, or a problem that was shown.
    StillOpen
  | -- | The item is still open, and an 'Edit' or 'Run' changed it.
    Changed
  | -- | The item is finished once this effect has run; it has not run yet.
    Finishing (IO ())

-- | The effect of an item's chosen action, running on the worker.
data Running = MkRunning
  { key ∷ Text
  -- ^ The item, offered again if the effect fails.
  , result ∷ STM (Either Text ())
  -- ^ Waits for the effect; 'Left' as from 'attempt'.
  }

-- | What the user picked for the item on screen.
data Choice = Do Action | Skip | BackToMenu

-- | How the user moved on from the item on screen.
data Leaving
  = -- | “Überspringen”.
    Skipped
  | -- | “Hauptmenü”.
    ToMenu
  | -- | An 'Edit' or 'Run' changed the item.
    Edited
  | -- | An action finished the item once this effect has run; it has not run yet.
    Finished (IO ())

-- | An item ready to be shown.
data Offer = MkOffer
  { item ∷ Item
  -- ^ The item, for its key and version.
  , prompt ∷ Text
  -- ^ Typst: the queue header and the item text.
  , actions ∷ Seq (Text, Action)
  -- ^ The item's choices in display order.
  }

-- | What a load of the queues found.
data Next a
  = -- | The item to show.
    Ready a
  | -- | The focus's queues hold only items an action finished this session.
    FocusDone Focus
  | -- | No item is left to offer; the remembered keys, without a focus pruned to the skipped
    --   items the queues still list in the same version.
    NoneLeft Handled
  deriving stock (Functor, Foldable, Traversable)

-- | Where a run through the queues stands before its next item.
data Progress = MkProgress
  { focus ∷ Maybe Focus
  -- ^ When set, only the queues it names are offered.
  , handled ∷ Handled
  -- ^ The keys remembered so far.
  , upcoming ∷ Maybe (STM Queues)
  -- ^ The queue load the next item is taken from: the one on screen in the menu, or the one
  --   started when the previous item was shown, with that item counted as done. 'Nothing' to
  --   load afresh.
  , running ∷ Seq Running
  -- ^ Effects of finished items, oldest first, whose result has not been looked at.
  }

-- | The failed effects among the finished ones, as (key, message), and those still running.
settle ∷ Seq Running → STM (Seq (Text, Text), Seq Running)
settle = foldlM step (mempty, mempty)
 where
  step (failures, still) r =
    optional r.result <&> \case
      Nothing → (failures, still :|> r)
      Just (Left err) → (failures :|> (r.key, err), still)
      Just (Right ()) → (failures, still)

-- | Wait for all effects; the failed ones as (key, message).
awaitFailures ∷ Seq Running → STM (Seq (Text, Text))
awaitFailures rs = do
  results ← traverse (\r → (r.key,) <$> r.result) rs
  pure (Seq.fromList [(key, err) | (key, Left err) ← toList results])

-- | Show the failures, if any, and offer their items again.
reportFailures ∷ Reflex.Reflex t ⇒ Dialog e t (Seq (Text, Text), Handled) Handled
reportFailures = proc (broken, handled) →
  if null broken
    then returnA ⤙ handled
    else do
      _ ←
        editor
          ⤙
            MkPrompt
              ""
              (Text.intercalate "\n\n" ("Im Hintergrund fehlgeschlagen; das Element wird wieder angeboten." : (snd <$> toList broken)))
      returnA ⤙ handled{done = foldr (Set.delete . fst) handled.done broken}

-- | The next item of a run, with its opening for showing it again: the one 'pending' finds in the
--   given queue load, otherwise in a fresh one, which also decides whether the focus is finished
--   or, without a focus, prunes the skipped items.
loadNext ∷ Worker → Loader t (Maybe Focus, Handled) Queues → Progress → IO (Either Text (Next (IO Offer, Offer)))
loadNext worker loader progress = do
  given ← traverse atomically progress.upcoming
  case given of
    Just q | Right (Ready found) ← pending progress.focus progress.handled q.fetched → Right . Ready <$> opened q found
    _ → do
      fresh ← atomically =<< loader.reload (progress.focus, progress.handled)
      traverse (traverse (opened fresh)) (pending progress.focus progress.handled fresh.fetched)
 where
  opened q found = (snd found,) <$> openFrom worker q found

-- | Open the item, unless the load opened it already.
openFrom ∷ Worker → Queues → (Item, IO Offer) → IO Offer
openFrom worker q (item, open) = case q.upcoming of
  Just offer | offer.item.key == item.key → pure offer
  _ → run worker open

-- | Offer the next item; the progress afterwards.
--   'Left' when the user went back to the menu, no item is left, or the focus was finished. With a focus only the
--   queues it names are offered; once none has an item left apart from handled ones, its action runs and its title counts as finished.
--   While an item is shown, every queue loads again through the start screen's loader with that
--   item counted as done, and the next item comes from that load. Effects of finished items run
--   on the worker meanwhile; the ones that fail are shown before the next item, and their items
--   are offered again. An item an action leaves open and unchanged is opened again and asked anew.
offerNext
  ∷ Reflex.Reflex t
  ⇒ IOE e → Worker → Dialog e t (Loader t (Maybe Focus, Handled) Queues, Progress) (Either Progress Progress)
offerNext io worker = proc (loader, progress) → do
  let handled = progress.handled
  (next, (failures, still)) ←
    effectIO io (\(l, p) → (,) <$> loadNext worker l p <*> atomically (settle p.running)) ⤙ (loader, progress)
  let continue h = Right MkProgress{focus = progress.focus, handled = h, upcoming = Nothing, running = still}
      leave h = Left MkProgress{focus = progress.focus, handled = h, upcoming = Nothing, running = still}
  if not (null failures)
    then do
      handled' ← reportFailures ⤙ (failures, handled)
      returnA ⤙ continue handled'
    else case next of
      Left err → do
        _ ← runAction io ⤙ Display err
        select ⤙ MkPrompt "Laden fehlgeschlagen." (fromList [("Neu laden", continue handled), ("Hauptmenü", leave handled)])
      Right (FocusDone focus') → do
        finished ← effectIO io attempt ⤙ focus'.finish
        case finished of
          Left err → do
            _ ← runAction io ⤙ Display err
            returnA ⤙ leave handled
          Right () → returnA ⤙ leave handled{finished = Set.insert focus'.title handled.finished}
      Right (NoneLeft pruned) → returnA ⤙ leave pruned
      Right (Ready (reopen, offer)) → do
        let item = offer.item
        upcoming ←
          effectIO io (\(l, f, h) → l.reload (f, h)) ⤙ (loader, progress.focus, handled{done = Set.insert item.key handled.done})
        let advance h running = Right MkProgress{focus = progress.focus, handled = h, upcoming = Just upcoming, running}
        leaving ← untilLeft askItem ⤙ (reopen, offer)
        case leaving of
          ToMenu → returnA ⤙ leave handled
          Skipped → returnA ⤙ advance handled{skipped = Map.insert item.key item.version handled.skipped} still
          Edited → returnA ⤙ continue handled
          Finished act → do
            result ← effectIO io (start worker . attempt) ⤙ act
            returnA ⤙ advance handled{done = Set.insert item.key handled.done} (still :|> MkRunning{key = item.key, result})
 where
  askItem = proc (reopen, offer) → do
    choice ←
      select
        ⤙
          MkPrompt
            offer.prompt
            (fmap (fmap Do) offer.actions <> fromList [("Überspringen", Skip), ("Hauptmenü", BackToMenu)])
    case choice of
      Skip → returnA ⤙ Left Skipped
      BackToMenu → returnA ⤙ Left ToMenu
      Do action → do
        outcome ← runAction io ⤙ action
        case outcome of
          StillOpen → do
            reopened ← effectIO io id ⤙ reopen
            returnA ⤙ Right (reopen, reopened)
          Changed → returnA ⤙ Left Edited
          Finishing act → returnA ⤙ Left (Finished act)

-- | The queues an item is offered from: only those the focus names, if there is one.
offered ∷ Maybe Focus → [(Queue, a)] → [(Queue, a)]
offered focus = maybe id (\f → filter ((== f.queue) . (.name) . fst)) focus

-- | What a queue load offers a run next: the first item of the focus's queues the remembered keys
--   do not hide, with its opening; otherwise whether the focus is finished, and without a focus
--   the remembered keys pruned to the skipped items the queues still list in the same version.
pending ∷ Maybe Focus → Handled → Either Text [(Queue, Either Text (Seq Item))] → Either Text (Next (Item, IO Offer))
pending focus h fetched = do
  qs ← offered focus <$> fetched
  firstPending h qs <&> \case
    Just found → Ready found
    Nothing →
      let listed = [item | (_, Right items) ← qs, item ← toList items]
       in case focus of
            Just f | all ((`Set.member` h.done) . (.key)) listed → FocusDone f
            Just _ → NoneLeft h
            Nothing →
              let current = Map.fromList [(item.key, item.version) | item ← listed]
               in NoneLeft h{skipped = Map.filterWithKey (\key version → Map.lookup key current == Just version) h.skipped}

-- | Follow the action through its questions; the item's effect, not yet run, when it is finished.
runAction ∷ Reflex.Reflex t ⇒ IOE e → Dialog e t Action Outcome
runAction io = untilLeft step
 where
  step = proc action → case action of
    Act act → returnA ⤙ Left (Finishing act)
    Edit _ act → effectIO io (fmap (either (Right . Display) (const (Left Changed))) . attempt) ⤙ act
    Run act → effectIO io (fmap (either (Right . Display) (const (Left Changed))) . attempt) ⤙ act
    Choose question opts → select ⤙ MkPrompt question (fmap (fmap Right) opts <> one ("Zurück", Left StillOpen))
    Search question load → do
      loaded ← effectIO io attempt ⤙ load
      case loaded of
        Left err → returnA ⤙ Right (Display err)
        Right opts → search ⤙ MkPrompt question (one ("Zurück", Left StillOpen) <> fmap (fmap Right) opts)
    Ask question prefill parse → do
      answer ← validatedText ⤙ (question, parse . Text.strip, prefill)
      returnA ⤙ maybe (Left StillOpen) Right answer
    Display full → do
      _ ← editor ⤙ MkPrompt "" full
      returnA ⤙ Left StillOpen
    Load load → do
      next ← effectIO io (fmap (either Display id) . attempt) ⤙ load
      returnA ⤙ Right next

-- | The item ready to show under its queue's header, which counts the pending items of every
--   queue sharing that name, as (unread, count).
openOffer ∷ Text → Item → [(Bool, Int)] → IO Offer
openOffer name item counts = do
  (body, actions) ← either (\err → (plainTypst err, mempty)) id <$> attempt item.open
  let total = sum (snd <$> counts)
      unread = sum [n | (True, n) ← counts]
      unreadNote = if unread == 0 then "" else [i| (#{unread} ungelesen)|] ∷ Text
  pure MkOffer{item, prompt = [i|#{typstText name} — #{total} offen#{unreadNote}\n\n#{body}|], actions}

-- | The first fetched item the remembered keys do not hide, with its opening; 'Nothing' when there
--   is none, 'Left' when a queue before it or sharing its name could not be fetched.
firstPending ∷ Handled → [(Queue, Either Text (Seq Item))] → Either Text (Maybe (Item, IO Offer))
firstPending handled = \case
  [] → Right Nothing
  (queue, fetched) : rest → do
    items ← fetched
    case Seq.filter (not . isHandled handled) items of
      Empty → firstPending handled rest
      unhandled@(item :<| _) → do
        others ←
          traverse
            (\(q, f) → (q.unread,) . length . Seq.filter (not . isHandled handled) <$> f)
            (filter ((== queue.name) . (.name) . fst) rest)
        pure (Just (item, openOffer queue.name item ((queue.unread, length unhandled) : others)))

-- | Every queue with its items, fetched concurrently; 'Left' when the queue list could not be built.
fetchQueues ∷ IO [Queue] → IO (Either Text [(Queue, Either Text (Seq Item))])
fetchQueues queues = attempt queues >>= traverse (mapConcurrently \queue → (queue,) <$> attempt queue.fetch)

-- | Pending items per queue name in queue order, “Name n”, joined by “ · ”, or “Alles erledigt”
--   when there are none: items handled this session are not counted, queues sharing a name are
--   summed and names without items left out. A name with a queue that could not be fetched shows
--   “Name: Fehler”.
queueCounts ∷ Handled → Either Text [(Queue, Either Text (Seq Item))] → Text
queueCounts handled = \case
  Left _ → "Warteschlangen: Fehler"
  Right fetched →
    let counts = [(queue.name, length . Seq.filter (not . isHandled handled) <$> items) | (queue, items) ← fetched]
        shown name = case sum <$> traverse snd (filter ((== name) . fst) counts) of
          Left _ → Just [i|#{typstText name}: Fehler|]
          Right 0 → Nothing
          Right n → Just [i|#{typstText name} #{n}|]
     in case mapMaybe shown (ordNub (fst <$> counts)) of
          [] → "Alles erledigt"
          parts → Text.intercalate " · " parts

-- | How many skipped items the queues still list in the version they were skipped in.
skippedCount ∷ Handled → Either Text [(Queue, Either Text (Seq Item))] → Int
skippedCount handled =
  either (const 0) \fetched →
    length [() | (_, Right items) ← fetched, item ← toList items, Map.lookup item.key handled.skipped == Just item.version]

-- | Run the IO, giving the message of a failed HTTP request, external command, file access,
--   GitHub request or JSON response instead of throwing it. The full exception also goes to stderr.
attempt ∷ IO a → IO (Either Text a)
attempt act =
  (Right <$> act)
    `catches` [ Handler (failed httpSummary)
              , Handler (failed processSummary)
              , Handler \(e ∷ IOException) → failed (const "Ein-/Ausgabefehler") e
              , Handler \(e ∷ GitHub.Error) → failed (const "GitHub-Fehler") e
              , Handler \(e ∷ JSONError) → failed (const "Ungültige JSON-Antwort") e
              ]

-- | Log the exception and describe it: “Fehlgeschlagen:” with the summary, then the full text.
failed ∷ Exception x ⇒ (x → Text) → x → IO (Either Text a)
failed summary e = do
  hPutStrLn stderr (displayException e)
  pure $ Left [i|Fehlgeschlagen: #{summary e}\n\n#{displayException e}|]

-- | Status, reason and host of a failed HTTP request, otherwise what went wrong.
httpSummary ∷ HttpException → Text
httpSummary = \case
  HttpExceptionRequest request (StatusCodeException response _) →
    let status = responseStatus response
     in [i|HTTP #{statusCode status} #{decodeUtf8 @Text (statusMessage status)} von #{decodeUtf8 @Text (host request)}|]
  HttpExceptionRequest _ content → show content
  InvalidUrlException url reason → [i|#{url}: #{reason}|]

-- | The command and the exit code it failed with.
processSummary ∷ ExitCodeException → Text
processSummary e = [i|#{Text.strip (show (eceProcessConfig e))} endete mit #{exitCode}|]
 where
  exitCode ∷ Text
  exitCode = case eceExitCode e of
    ExitFailure n → show n
    ExitSuccess → "0"

-- | When a message was sent, short and relative to now: “heute 14:07, vor 3 Stunden”,
--   “gestern 14:07”, otherwise “Mo 26.10. 14:07, vor 5 Tagen”, with the year when it is not the
--   current one. Days are counted between local dates.
shortDate ∷ ZonedTime → ZonedTime → Text
shortDate now sent = case diffDays (localDay nowLocal) day of
  0 → "heute " <> clock <> ", vor " <> ago
  1 → "gestern " <> clock
  days → weekday <> " " <> date <> " " <> clock <> ", vor " <> show days <> " Tagen"
 where
  nowLocal = zonedTimeToLocalTime now
  sentLocal = zonedTimeToLocalTime sent
  day = localDay sentLocal
  format f = toText (formatTime defaultTimeLocale f sentLocal)
  clock = format "%H:%M"
  date = format (if year day == year (localDay nowLocal) then "%d.%m." else "%d.%m.%Y")
  year d = let (y, _, _) = toGregorian d in y
  weekday = case dayOfWeek day of
    Monday → "Mo"
    Tuesday → "Di"
    Wednesday → "Mi"
    Thursday → "Do"
    Friday → "Fr"
    Saturday → "Sa"
    Sunday → "So"
  seconds = floor (diffUTCTime (zonedTimeToUTC now) (zonedTimeToUTC sent)) ∷ Integer
  ago
    | seconds >= 3600 = unit (seconds `div` 3600) "Stunde" "Stunden"
    | seconds >= 60 = unit (seconds `div` 60) "Minute" "Minuten"
    | otherwise = unit seconds "Sekunde" "Sekunden"
  unit n singular plural = show n <> " " <> if n == 1 then singular else plural

-- | A date as @JJJJ-MM-TT@.
parseDay ∷ Text → Either Text Day
parseDay = maybeToRight "Kein Datum im Format JJJJ-MM-TT." . iso8601ParseM . toString

-- | Typst that shows the text literally, with its http(s) URLs as links.
plainTypst ∷ Text → Text
plainTypst t = case Text.breakOn "http" t of
  (before, "") → literal before
  (before, rest)
    | Just url ← urlAt rest →
        literal before <> "#link(\"" <> typstString url <> "\")" <> plainTypst (Text.drop (Text.length url) rest)
    | otherwise → literal (before <> "http") <> plainTypst (Text.drop 4 rest)
 where
  literal s = if Text.null s then "" else typstText s

-- | The http(s) URL the text starts with, without trailing punctuation or unmatched closing brackets.
urlAt ∷ Text → Maybe Text
urlAt t = do
  scheme ← find (`Text.isPrefixOf` t) ["http://", "https://"]
  let url = trimEnd (Text.takeWhile (\c → not (isSpace c) && c `notElem` ("<>\"" ∷ String)) t)
  guard (Text.length url > Text.length scheme)
  pure url
 where
  trimEnd url = case Text.unsnoc url of
    Just (rest, c) | c `elem` (".,;:!?'\"" ∷ String) || unmatched c url → trimEnd rest
    _ → url
  unmatched c url = case lookup c [(')', '('), (']', '[')] of
    Just open → Text.count (Text.singleton c) url > Text.count (Text.singleton open) url
    Nothing → False

-- | The subject in bold above a table of the other header fields followed by the given rows
--   (label, typst code), then a rule.
headerTypst ∷ [(Text, Text)] → [(Text, Text)] → Text
headerTypst headers rows =
  foldMap (\subject → "#strong(" <> typstLiteral subject <> ")\n") (lookup "Subject" headers)
    <> "#table(columns: 2, stroke: none, inset: (x: 0.5em, y: 0.2em)"
    <> foldMap
      (\(name, value) → ", strong(" <> typstLiteral name <> "), " <> value)
      ([(label name, typstLiteral value) | (name, value) ← headers, name /= "Subject"] <> rows)
    <> ")\n#line(length: 100%)"
 where
  label name = fromMaybe name (lookup name [("From", "Von"), ("To", "An"), ("Date", "Datum")])

-- | Make a non-empty note the task's title and put the item's title on top of the description.
withNote ∷ Text → NewTask → NewTask
withNote note NewTask{title, description}
  | Text.null note = NewTask{title, description}
  | otherwise = NewTask{title = note, description = title <> "\n<br>\n" <> description}

-- | Typst markup that displays the given text literally.
typstText ∷ Text → Text
typstText t = "#\"" <> typstString t <> "\""

-- | A typst string literal, for use in code.
typstLiteral ∷ Text → Text
typstLiteral t = "\"" <> typstString t <> "\""
