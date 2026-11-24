{-# LANGUAGE Arrows #-}

-- | @inbox@ — decide on one item at a time, taken from a list of queues.
-- It starts in a main menu with a summary, from which the queues are worked through.
--
-- Every source loads in the background; all screens are derived from what has loaded and from the
-- session's own state, and the items a walk offers next are opened ahead.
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
  , Scope (..)
  , Loaded
  , Store (..)
  , attempt
  , headerTypst
  , inboxApp
  , parseDay
  , plainTypst
  , shortDate
  , signal
  , typstLiteral
  , typstText
  , urlAt
  , withNote
  )
where

import Bluefin.Dialog
  ( App
  , Dialog
  , Prompt (..)
  , effect
  , effectIO
  , effectIOAsync
  , sampleDyn
  , search
  , select
  , selectDyn
  , typstString
  , untilLeft
  , untilLeftState
  , validatedText
  )
import Bluefin.IO (IOE, effIO, effReader)
import Bluefin.Reflex (ReflexAction (MkReflexAction), performEffEvent, reflex, withReflex)
import Control.Arrow (returnA)
import Control.Concurrent (forkIO)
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
import Inbox.Worker (Worker)
import Inbox.Worker qualified as Worker
import Network.HTTP.Client (HttpException (..), HttpExceptionContent (..), host, responseStatus)
import Network.HTTP.Types (statusCode, statusMessage)
import Network.Wreq (JSONError)
import Reflex
  ( Dynamic
  , Event
  , attachWith
  , constDyn
  , current
  , ffilter
  , ffor
  , fmapMaybe
  , foldDyn
  , headE
  , holdDyn
  , holdUniqDynBy
  , leftmost
  , newTriggerEvent
  , sample
  , updated
  )
import Reflex qualified
import Relude hiding (State)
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
  , items ∷ Loaded (Seq Item)
  -- ^ The items pending, in processing order.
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
  --   Run in the background for the items a walk will offer next, and for the item on screen.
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
  | -- | Let the user find one of the options by typing part of its label; the question is typst.
    Search Text (Seq (Text, Action))
  | -- | Ask for a line of text (typst question, then the suggested answer) and continue with
    --   the resulting action; 'Left' is an error shown while asking again.
    Ask Text Text (Text → Either Text Action)
  | -- | Show a message (typst) with a single “OK”, then return to the item's choices.
    Display Text
  | -- | Ask a follow-up question (typst) whose options load when it is shown; it shows at once
    --   and fills in when they arrive.
    Load Text (IO (Seq (Text, Action)))

-- | The start screen, shown again whenever a run through the queues or a menu action ends.
data Menu = MkMenu
  { summary ∷ [(Text, Text)] → Text
  -- ^ Typst, given the queue name and 'Item.key' of every pending item (handled ones not counted).
  , entries ∷ Seq (Text, MenuEntry)
  -- ^ In display order; “Aktualisieren” is appended after these.
  , listed ∷ Set Text
  -- ^ Titles of the items the menu could offer as „Jetzt“, so finished ones can be forgotten
  --   once a load no longer lists them.
  , foci ∷ [Focus]
  -- ^ The focus of every Habitica daily the menu lists that names a queue listed now, in the
  --   menu's order; finished without a walk once that queue is empty.
  }

-- | How much of the queues a walk works through.
data Scope
  = -- | Only the urgent or active parts: unread mail, and the read mail, Vikunja queues and reviews a Habitica
    --   daily names, as the work mode shows them.
    Urgent
  | -- | Every queue completely; the work queues as in 'Urgent' while the work mode is Holiday.
    Full
  deriving stock Eq

-- | What choosing a menu entry does.
data MenuEntry
  = -- | Work through the scope's queues until “Hauptmenü” or until no item is left.
    WorkThrough Scope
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
  -- ^ Run once every queue with this name holds, in any work mode, only items handled this session.
  }

-- | Show the menu for as long as the page is open. Every source loads in the background and
--   again at intervals, so nothing on the way from one item to the next waits for the network:
--   queues, counts and the menu show what has loaded so far, and the items a walk would offer
--   next are opened ahead.
--   The given menu is shown until the loaded one arrives, and in its place if loading fails.
--   The loaded menu leaves out the titles hidden with 'Hide' or finished with 'Finish' or by a focus run.
inboxApp ∷ Reflex.Reflex t ⇒ IOE e → Worker → Dialog e t (Event t ()) (Store t) → Menu → App e t
inboxApp io worker sources placeholder = proc () → do
  (reloads, reload) ← signal ⤙ ()
  store ← sources ⤙ reloads
  l ← live io worker ⤙ store
  untilLeftState (step io placeholder)
    ⤙
      ((l, reload), MkState{handled = emptyHandled, running = mempty, pinned = Nothing, mode = InMenu})

-- | A handled set that remembers nothing.
emptyHandled ∷ Handled
emptyHandled = MkHandled mempty mempty mempty mempty mempty

-- | One screen of the session, menu or walk; the session afterwards. The screen shows at once
--   from what has loaded and changes as sources deliver, also from an item to the menu or to the
--   next focus's items. Failures of earlier effects are shown first. The action given beside the
--   live data loads every source again.
step ∷ Reflex.Reflex t ⇒ IOE e → Menu → Dialog e t ((Live t, IO ()), State) (Either () State)
step io placeholder = proc ((l, reload), previous) → do
  turn ← turnStart ⤙ (l, previous)
  session ← tidy io ⤙ (l, turn)
  effectIO io (\(l', s) → l'.ahead (scopeOf s.mode) (focusOf s.mode) s.handled) ⤙ (l, session)
  let handled = (`visible` session) <$> l.results
  view ←
    latchMenu
      ⤙
        ( \loaded qs cs h →
            if isJust session.pinned
              then (session.mode, [])
              else walkEnd loaded qs (emptied cs h.done) h session.mode
        )
          <$> l.store.menu
          <*> l.store.queues
          <*> l.store.contents
          <*> handled
  let ready =
        ( \(mode, foci) qs h → case mode of
            Walking scope focus → readyOf focus (finishedBy foci h) (qs scope)
            InMenu → Nothing
        )
          <$> view
          <*> l.store.queues
          <*> handled
      wanted = maybe ready (constDyn . Just) session.pinned
  found ← case session.mode of
    Walking _ _ → pin io ⤙ (l, wanted)
    InMenu → returnA ⤙ constDyn Nothing
  let prompt = screen placeholder <$> l.store.menu <*> l.store.queues <*> l.opened <*> handled <*> view <*> found
  answer ← selectDyn <<< distinct ⤙ prompt
  (mode, _) ← sampleDyn ⤙ view
  let settled = session{mode}
      h = settled.handled
      clear = settled{pinned = Nothing}
  case answer of
    Passed f → returnA ⤙ Right clear{handled = h{skipped = Map.insert f.item.key f.item.version h.skipped}}
    BackToMenu → returnA ⤙ Right clear{mode = InMenu}
    Acted f action → do
      outcome ← runAction io ⤙ action
      case outcome of
        StillOpen → returnA ⤙ Right settled{pinned = case settled.mode of Walking _ _ → Just f; InMenu → Nothing}
        Finishing act → do
          n ← effectIO io (\(l', a) → l'.start a) ⤙ (l, act)
          returnA
            ⤙
              Right
                clear
                  { handled = h{done = Set.insert f.item.key h.done}
                  , running = Map.insert n (\x → x{done = Set.delete f.item.key x.done}) settled.running
                  }
        Editing new act → do
          effectIO io (\(l', item) → l'.open item) ⤙ (l, new)
          n ← effectIO io (\(l', a) → l'.start a) ⤙ (l, act)
          returnA
            ⤙
              Right
                clear
                  { handled = h{edited = Map.insert f.item.key (n, f.item.version, new) h.edited}
                  , running =
                      Map.insert
                        n
                        (\x → x{edited = Map.update (\entry@(m, _, _) → if m == n then Nothing else Just entry) f.item.key x.edited})
                        settled.running
                  }
    Picked Refresh → do
      effectIO io id ⤙ reload
      returnA ⤙ Right settled
    Picked (Entry (Hide key)) → returnA ⤙ Right settled{handled = h{hidden = Set.insert key h.hidden}}
    Picked (Entry (WorkThrough scope)) → returnA ⤙ Right clear{mode = Walking scope Nothing}
    Picked (Entry (WorkOn focus)) → returnA ⤙ Right clear{mode = Walking Urgent (Just focus)}
    Picked ResetSkipped →
      returnA
        ⤙
          Right
            clear
              { handled = settled.handled{skipped = mempty, hidden = mempty, finished = mempty}
              , mode = InMenu
              }
    Picked (Entry (Finish title act)) → do
      n ← effectIO io (\(l', a) → l'.start a) ⤙ (l, act)
      returnA
        ⤙
          Right
            settled
              { handled = h{finished = Set.insert title h.finished}
              , running = Map.insert n (\x → x{finished = Set.delete title x.finished}) settled.running
              }
    Picked (Entry (Perform action)) → do
      outcome ← runAction io ⤙ action
      case outcome of
        StillOpen → returnA ⤙ Right settled
        Finishing act → background ⤙ (l, reload, settled, act)
        Editing _ act → background ⤙ (l, reload, settled, act)
 where
  background = proc (l, reload, session, act) → do
    n ← effectIO io (\(l', r, a) → l'.start (a *> r)) ⤙ (l, reload, act)
    returnA ⤙ Right session{running = Map.insert n id session.running}

-- | The queues' focus of a mode: the one a walk is restricted to.
focusOf ∷ Mode → Maybe Focus
focusOf = \case
  Walking _ focus → focus
  InMenu → Nothing

-- | The scope a mode works through; the menu's is 'Urgent'.
scopeOf ∷ Mode → Scope
scopeOf = \case
  Walking scope _ → scope
  InMenu → Urgent

-- | The session brought up to date with what has loaded: finished titles the menu no longer lists
--   are forgotten, and a walk that has run out of items ends; every focus whose queues are cleared
--   is finished, the only place one is (unless an item is pinned).
tidy ∷ Reflex.Reflex t ⇒ IOE e → Dialog e t (Live t, State) State
tidy io = proc (l, previous) → do
  loaded ← sampleDyn ⤙ l.store.menu
  queues ← sampleDyn ⤙ l.store.queues
  contents ← sampleDyn ⤙ l.store.contents
  let names = ordNub ((.name) <$> queues Urgent)
      prune render h = h{finished = Set.intersection h.finished (render h.hidden names).listed}
      pruned = previous{handled = maybe previous.handled (`prune` previous.handled) (loaded >>= rightToMaybe)}
      (mode, done) = case previous.pinned of
        Nothing → walkEnd loaded queues (emptied contents pruned.handled.done) pruned.handled pruned.mode
        Just _ → (pruned.mode, [])
  finishing io ⤙ (l, pruned{mode}, done)

-- | Run the finish effect of every focus and count their titles as finished.
finishing ∷ Reflex.Reflex t ⇒ IOE e → Dialog e t (Live t, State, [Focus]) State
finishing io = proc (l, session, foci) → do
  started ← effectIO io (\(l', fs) → traverse (\f → (f,) <$> l'.start f.finish) fs) ⤙ (l, due session foci)
  returnA ⤙ foldl' finish session started
 where
  due session = reverse . snd . foldl' pick (session.handled.finished, [])
  pick (seen, acc) f = if Set.member f.title seen then (seen, acc) else (Set.insert f.title seen, f : acc)
  finish s (f, n) =
    s
      { handled = s.handled{finished = Set.insert f.title s.handled.finished}
      , running = Map.insert n (\x → x{finished = Set.delete f.title x.finished}) s.running
      }

-- | What was picked in the menu.
data MenuChoice
  = -- | One of the menu's own entries.
    Entry MenuEntry
  | -- | Forget the skipped, the hidden and the finished items and show the menu again.
    ResetSkipped
  | -- | Load every source again now.
    Refresh

-- | The item sources as the app sees them.
data Store t = MkStore
  { queues ∷ Dynamic t (Scope → [Queue])
  -- ^ Every queue of the scope in processing order, from the sources as last loaded.
  , contents ∷ Dynamic t [Queue]
  -- ^ Every queue with all it holds in any work mode, whether a Habitica daily names it or not, as
  --   its source's most recent load gave it: loading or failed rather than older data.
  , menu ∷ Dynamic t (Loaded (Set Text → [Text] → Menu))
  -- ^ The start screen, given the titles to leave out and the names of the queues listed now.
  }

-- | The item a walk takes next.
data Found = MkFound
  { name ∷ Text
  -- ^ Its queue's name, for the header.
  , item ∷ Item
  }

-- | An item's opening, for the version it was opened in.
data Opened = MkOpened
  { version ∷ Text
  , body ∷ Text
  -- ^ Typst.
  , actions ∷ Seq (Text, Action)
  }

-- | Data from outside the dialog, filled in the background.
data Live t = MkLive
  { store ∷ Store t
  , results ∷ Dynamic t (Map Int (Either Text ()))
  -- ^ Results of the effects started with 'start', by number; 'Left' as from 'attempt'.
  , opened ∷ Dynamic t (Map Text Opened)
  -- ^ Openings by key, kept while the key is listed in a queue of either scope.
  , start ∷ IO () → IO Int
  -- ^ Run the effect on the worker; its number in 'results'.
  , open ∷ Item → IO ()
  -- ^ Open the item now; its key's opening is replaced once done.
  , ahead ∷ Scope → Maybe Focus → Handled → IO ()
  -- ^ Where a walk stands: the first two items it would offer are opened in the background.
  }

-- | What the session remembers between screens.
data State = MkState
  { handled ∷ Handled
  , running ∷ Map Int (Handled → Handled)
  -- ^ Effects whose result has not been looked at, by number, with how to take back their
  --   change if they fail.
  , pinned ∷ Maybe Found
  -- ^ The item to show again because an action left it open; only while walking.
  , mode ∷ Mode
  }

-- | Which screen the session is on, apart from an item pinned on screen.
data Mode
  = -- | The menu.
    InMenu
  | -- | Working through the scope's queues, only those the focus names if there is one.
    Walking Scope (Maybe Focus)

-- | What was picked on the screen.
data Answer
  = -- | A menu entry.
    Picked MenuChoice
  | -- | An action of the item on screen.
    Acted Found Action
  | -- | „Überspringen“.
    Passed Found
  | -- | „Hauptmenü“ during a walk.
    BackToMenu

-- | A change of the openings by key.
data OpenedChange
  = -- | An opening arrived for the key.
    Insert Text Opened
  | -- | The keys the queues list now; 'Nothing' while a queue still loads.
    Prune (Maybe (Set Text))

-- | An event and the action firing it, for effects outside the network to make requests of it.
signal ∷ Dialog e t () (Event t (), IO ())
signal = effect \() → MkReflexAction $ effReader \r → withReflex r do
  (ev, fire) ← reflex r newTriggerEvent
  pure (ev, fire ())

-- | Build the network of outside data once: effect results, openings and the open-ahead.
live ∷ Reflex.Reflex t ⇒ IOE e → Worker → Dialog e t (Store t) (Live t)
live io worker = effect \store → MkReflexAction $ effReader \r → withReflex r do
  (settled, settleResult) ← reflex r newTriggerEvent
  results ← reflex r (foldDyn (uncurry Map.insert) mempty settled)
  (counter, inFlight) ← effIO io ((,) <$> newIORef (0 ∷ Int) <*> newIORef (Set.empty ∷ Set (Text, Text)))
  (openedEv, deliver) ← reflex r newTriggerEvent
  let listedKeys = ffor store.queues \byScope →
        let qs = byScope Urgent <> byScope Full
         in if any (isNothing . (.items)) qs
              then Nothing
              else Just (Set.fromList [item.key | q ← qs, Just (Right items) ← [q.items], item ← toList items])
      changes = leftmost [uncurry Insert <$> openedEv, Prune <$> updated listedKeys]
      change = \case
        Insert key o → Map.insert key o
        Prune keys → maybe id (flip Map.restrictKeys) keys
  opened ← reflex r (foldDyn change mempty changes)
  let startEffect act = do
        n ← atomicModifyIORef' counter (\k → (k + 1, k))
        result ← Worker.start worker (attempt act)
        void (forkIO (atomically result >>= settleResult . (n,)))
        pure n
      open item = do
        let k = (item.key, item.version)
        fresh ← atomicModifyIORef' inFlight (\s → (Set.insert k s, Set.notMember k s))
        when fresh do
          result ← Worker.start worker (opening item)
          void $ forkIO do
            o ← atomically result
            deliver (item.key, o)
            atomicModifyIORef' inFlight (\s → (Set.delete k s, ()))
      keyed = fmap \item → (item.key, item.version)
      needed ops = filter \item → maybe True ((/= item.version) . (.version)) (Map.lookup item.key ops)
  (aheadEv, setAhead) ← reflex r newTriggerEvent
  want ← reflex r (holdDyn ((Urgent, Nothing), emptyHandled) aheadEv)
  nextItems ←
    reflex
      r
      ( holdUniqDynBy
          (\a b → keyed a == keyed b)
          (ffor ((,) <$> want <*> store.queues) \(((scope, focus), h), qs) → take 2 (pendingItems focus h (qs scope)))
      )
  initialOps ← reflex r (sample (current opened))
  initialNext ← reflex r (sample (current nextItems))
  effIO io (traverse_ open (needed initialOps initialNext))
  _ ←
    performEffEvent r $
      ffor (attachWith needed (current opened) (updated nextItems)) \items → effIO io (traverse_ open items)
  pure
    MkLive
      { store
      , results
      , opened
      , start = startEffect
      , open
      , ahead = \scope focus h → setAhead ((scope, focus), h)
      }

-- | What the session remembers: item keys, so lagging sources do not offer them again, and titles the menu leaves out.
data Handled = MkHandled
  { done ∷ Set Text
  -- ^ Items an action finished.
  , skipped ∷ Map Text Text
  -- ^ Items passed over with “Überspringen”, by key, with their version at the time. Offered
  --   again after “Übersprungene zurücksetzen” in the menu or once their version differs.
  , hidden ∷ Set Text
  -- ^ Keys hidden with 'Hide', given to the menu each time it is loaded. Cleared by
  --   “Übersprungene zurücksetzen” along with the finished titles, never pruned.
  , finished ∷ Set Text
  -- ^ Titles finished with 'Finish' or by a focus run, left out of the menu until a load no longer lists them or
  --   “Übersprungene zurücksetzen” is chosen.
  , edited ∷ Map Text (Int, Text, Item)
  -- ^ Items an 'Edit' replaced, by key: the number of the effect making the edit, the version it
  --   was edited in and the replacement. Applies while the queues list the item in that version.
  }

-- | Whether the item is not to be offered: an action finished it, or it was skipped and has not changed since.
isHandled ∷ Handled → Item → Bool
isHandled h item = Set.member item.key h.done || Map.lookup item.key h.skipped == Just item.version

-- | The item as the session sees it: replaced by its edit while the queues list it in the version
--   that was edited.
edit ∷ Handled → Item → Item
edit h item = case Map.lookup item.key h.edited of
  Just (_, version, new) | version == item.version → new
  _ → item

-- | How following an action ended.
data Outcome
  = -- | The item is still open and unchanged: “Zurück”, a local effect, or a problem that was shown.
    StillOpen
  | -- | The item is replaced by the given one once this effect has run; it has not run yet.
    Editing Item (IO ())
  | -- | The item is finished once this effect has run; it has not run yet.
    Finishing (IO ())

-- | What looking at the queues finds for a walk.
data Next a
  = -- | The item to show.
    Ready a
  | -- | No item is left to offer.
    NoneLeft
  deriving stock (Functor, Foldable, Traversable)

-- | The handled set with the take-back of every running effect that has failed.
visible ∷ Map Int (Either Text ()) → State → Handled
visible results session =
  Map.foldlWithKey'
    (\h n takeBack → case Map.lookup n results of Just (Left _) → takeBack h; _ → h)
    session.handled
    session.running

-- | The session without the effects that have a result; the failed ones are taken back for good,
--   and their messages returned.
settle ∷ Map Int (Either Text ()) → State → (State, [Text])
settle results session =
  ( session{handled = visible results session, running = Map.withoutKeys session.running (Map.keysSet results)}
  , [err | (n, _) ← Map.toList session.running, Just (Left err) ← [Map.lookup n results]]
  )

-- | The start of every turn: take stock of the effects that finished and show the failed ones.
turnStart ∷ Reflex.Reflex t ⇒ Dialog e t (Live t, State) State
turnStart = proc (l, session) → do
  results ← sampleDyn ⤙ l.results
  let (settled, failures) = settle results session
  if null failures
    then returnA ⤙ ()
    else
      select
        ⤙
          MkPrompt
            (plainTypst (Text.intercalate "\n\n" ("Im Hintergrund fehlgeschlagen; das Element wird wieder angeboten." : failures)))
            (one ("OK", ()))
  returnA ⤙ settled

-- | The item a walk with the focus takes next, if the queues decide it.
readyOf ∷ Maybe Focus → Handled → [Queue] → Maybe Found
readyOf focus h queues = case pending focus h queues of
  Just (Right (Ready found)) → Just found
  _ → Nothing

-- | Hold the first 'Just' of the dynamic, so the item on screen does not change under the user, and
--   open it if it has no opening yet.
pin
  ∷ Reflex.Reflex t
  ⇒ IOE e → Dialog e t (Live t, Dynamic t (Maybe Found)) (Dynamic t (Maybe Found))
pin io = effect \(l, d) → MkReflexAction $ effReader \r → withReflex r do
  initial ← reflex r (sample (current d))
  known ← reflex r (sample (current l.opened))
  case initial of
    Just found → do
      effIO io (unless (Map.member found.item.key known) (l.open found.item))
      pure (constDyn initial)
    Nothing → do
      arrived ← reflex r (headE (fmapMaybe id (updated d)))
      _ ←
        performEffEvent r $
          ffor (attachWith (,) (current l.opened) arrived) \(ops, found) →
            effIO io (unless (Map.member found.item.key ops) (l.open found.item))
      reflex r (holdDyn Nothing (Just <$> arrived))

-- | The walk's position as it changes. A walk that reaches the menu keeps that menu: a menu
--   reached because nothing was left stays on screen when a later load brings a new item.
latchMenu ∷ Reflex.Reflex t ⇒ Dialog e t (Dynamic t (Mode, [Focus])) (Dynamic t (Mode, [Focus]))
latchMenu = effect \d → MkReflexAction $ effReader \r → withReflex r do
  initial ← reflex r (sample (current d))
  case fst initial of
    InMenu → pure d
    Walking _ _ → do
      firstMenu ← reflex r (headE (ffilter (isMenu . fst) (updated d)))
      reflex r (join <$> holdDyn d (constDyn <$> firstMenu))
 where
  isMenu = \case
    InMenu → True
    Walking _ _ → False

-- | The prompt without the updates that change neither its text nor its options' labels, which the
--   terminal would redraw as an image each time.
distinct
  ∷ Reflex.Reflex t
  ⇒ Dialog e t (Dynamic t (Prompt (Seq (Text, a)))) (Dynamic t (Prompt (Seq (Text, a))))
distinct = effect \d → MkReflexAction $ effReader \r → withReflex r do
  reflex r (holdUniqDynBy (\a b → a.msg == b.msg && fmap fst a.opts == fmap fst b.opts) d)

-- | The menu with what has loaded so far.
menuPrompt ∷ Menu → Handled → Loaded (Set Text → [Text] → Menu) → (Scope → [Queue]) → Prompt (Seq (Text, MenuChoice))
menuPrompt placeholder handled loaded byScope =
  let queues = byScope Urgent
      skipped = skippedCount handled (byScope Urgent <> byScope Full)
      skippedNote = if skipped == 0 then "" else [i| (#{skipped} übersprungen)|] ∷ Text
      countsLine = case queueCounts handled queues of
        Nothing | skipped == 0 → Nothing
        counts → Just (fromMaybe "Alles erledigt" counts <> skippedNote)
      walkOffered = \case
        (_, WorkThrough scope) →
          isJust (queueCounts handled (byScope scope)) || skippedCount handled (byScope scope) > 0
        _ → True
      names = ordNub ((.name) <$> queues)
      waiting = [(queue.name, item.key) | queue ← queues, item ← toList (pendingIn handled queue)]
      (summary, entries) = case loaded of
        Nothing → (placeholder.summary waiting, placeholder.entries)
        Just (Left err) → (plainTypst (fromMaybe err (viaNonEmpty head (lines err))), placeholder.entries)
        Just (Right render) →
          let m = render (handled.hidden <> handled.finished) names
           in (m.summary waiting, m.entries)
   in MkPrompt
        (summary <> foldMap ("\n\n" <>) countsLine)
        ( fmap (fmap Entry) (Seq.filter walkOffered entries)
            <> fromList
              [ ("Übersprungene zurücksetzen", ResetSkipped)
              | skipped > 0 || not (Set.null handled.hidden) || not (Set.null handled.finished)
              ]
            <> one ("Aktualisieren", Refresh)
        )

-- | Where a walk stands once the queues are looked at again: 'Walking' moves to the menu when no
--   item is left in its scope, and when the focus's queues are cleared, as the given test says of its queue's
--   name, it counts the focus as finished and moves on to the focus the loaded menu offers next,
--   or to the menu if it offers none. In the menu, every focus it lists whose queue is cleared
--   counts as finished too. The finished focuses, in order. A focus whose title already counts as
--   finished is passed without being listed again.
walkEnd ∷ Loaded (Set Text → [Text] → Menu) → (Scope → [Queue]) → (Text → Bool) → Handled → Mode → (Mode, [Focus])
walkEnd loaded byScope cleared = go []
 where
  names = ordNub ((.name) <$> byScope Urgent)
  rendered h = (\render → render (h.hidden <> h.finished) names) <$> (loaded >>= rightToMaybe)
  go acc h = \case
    InMenu → (InMenu, reverse acc <> filter (cleared . (.queue)) (maybe [] (.foci) (rendered h)))
    mode@(Walking scope focus) → case pending focus h (byScope scope) of
      Just (Right NoneLeft) → case focus of
        Just f
          | cleared f.queue →
              let h' = h{finished = Set.insert f.title h.finished}
                  listed = [f | f.title `Set.notMember` h.finished]
                  next = rendered h' >>= \m → viaNonEmpty head [f' | (_, WorkOn f') ← toList m.entries]
               in go (listed <> acc) h' (maybe InMenu (Walking scope . Just) next)
        _ → go acc h InMenu
      _ → (mode, reverse acc)

-- | The screen: the pinned item with its opening, otherwise the menu or the walk's wait or error
--   screen, as the loaded data decides.
screen
  ∷ Menu
  → Loaded (Set Text → [Text] → Menu)
  → (Scope → [Queue])
  → Map Text Opened
  → Handled
  → (Mode, [Focus])
  -- ^ Where the walk stands and the focuses it finished on the way, as 'walkEnd' gives them.
  → Maybe Found
  → Prompt (Seq (Text, Answer))
screen placeholder loaded byScope opened handled (mode, foci) = \case
  Just found →
    let sharing = filter ((== found.name) . (.name)) (byScope (scopeOf mode))
        counts = [(queue.unread, length (pendingIn handled queue)) | queue ← sharing]
        total = sum (snd <$> counts)
        unread = sum [n | (True, n) ← counts]
        unreadNote = if unread == 0 then "" else [i| (#{unread} ungelesen)|] ∷ Text
        header = typstText found.name <> " — " <> show total <> " offen" <> unreadNote
        nav = fromList [("Überspringen", Passed found), ("Hauptmenü", BackToMenu)]
     in case Map.lookup found.item.key opened of
          Nothing → MkPrompt (header <> "\n\nwird geöffnet …") nav
          Just o → MkPrompt (header <> "\n\n" <> o.body) (fmap (fmap (Acted found)) o.actions <> nav)
  Nothing →
    let handled' = finishedBy foci handled
     in case mode of
          InMenu →
            let menu = menuPrompt placeholder handled' loaded byScope
             in menu{opts = fmap (fmap Picked) menu.opts}
          Walking scope focus → case pending focus handled' (byScope scope) of
            Just (Left err) → MkPrompt ("Laden fehlgeschlagen.\n\n" <> plainTypst err) (one ("Hauptmenü", BackToMenu))
            _ → MkPrompt "Lädt …" (one ("Hauptmenü", BackToMenu))

-- | The handled keys with the focuses' titles counted as finished.
finishedBy ∷ [Focus] → Handled → Handled
finishedBy foci h = h{finished = foldr (Set.insert . (.title)) h.finished foci}

-- | An item's opening for showing it; a failed one shows its error.
opening ∷ Item → IO Opened
opening item = do
  (body, actions) ← either (\err → (plainTypst err, mempty)) id <$> attempt item.open
  pure MkOpened{version = item.version, body, actions}

-- | The queues an item is offered from: only those the focus names, if there is one.
offered ∷ Maybe Focus → [Queue] → [Queue]
offered focus = maybe id (\f → filter ((== f.queue) . (.name))) focus

-- | The items of a loaded queue that are not handled, as the session sees them; none while it loads.
pendingIn ∷ Handled → Queue → Seq Item
pendingIn handled queue = case queue.items of
  Just (Right items) → Seq.filter (not . isHandled handled) (edit handled <$> items)
  _ → mempty

-- | What the queues offer a walk next: the first item of the focus's queues the remembered keys do
--   not hide, otherwise that none is left. 'Nothing' while a queue the decision needs is loading:
--   those up to the first with a pending item and those sharing its name, or every offered queue
--   when none has one. 'Left' when one of them could not be loaded.
pending ∷ Maybe Focus → Handled → [Queue] → Maybe (Either Text (Next Found))
pending focus h queues = go (offered focus queues)
 where
  go = \case
    [] → Just (Right NoneLeft)
    queue : rest → case queue.items of
      Nothing → Nothing
      Just (Left err) → Just (Left err)
      Just (Right _) → case pendingIn h queue of
        Empty → go rest
        item :<| _ →
          traverse (fmap void . (.items)) (filter ((== queue.name) . (.name)) rest)
            <&> \sharing → Ready MkFound{name = queue.name, item} <$ sequence_ sharing

-- | Whether the queues of the given name hold only items with the given keys: not while one of
--   them is loading or failed, nor when there is none.
emptied ∷ [Queue] → Set Text → Text → Bool
emptied contents gone name = not (null named) && all cleared named
 where
  named = filter ((== name) . (.name)) contents
  cleared queue = case queue.items of
    Just (Right items) → all ((`Set.member` gone) . (.key)) items
    _ → False

-- | All pending items of a walk with the focus, in the order it offers them.
pendingItems ∷ Maybe Focus → Handled → [Queue] → [Item]
pendingItems focus h queues = [item | queue ← offered focus queues, item ← toList (pendingIn h queue)]

-- | Follow the action through its questions; the item's effect, not yet run, when it is finished.
runAction ∷ Reflex.Reflex t ⇒ IOE e → Dialog e t Action Outcome
runAction io = untilLeft follow
 where
  follow = proc action → case action of
    Act act → returnA ⤙ Left (Finishing act)
    Edit item act → returnA ⤙ Left (Editing item act)
    Run act → effectIO io (fmap (either (Right . Display . plainTypst) (const (Left StillOpen))) . attempt) ⤙ act
    Choose question opts → select ⤙ MkPrompt question (fmap (fmap Right) opts <> one ("Zurück", Left StillOpen))
    Search question opts → search ⤙ MkPrompt question (one ("Zurück", Left StillOpen) <> fmap (fmap Right) opts)
    Ask question prefill parse → do
      answer ← validatedText ⤙ (question, parse . Text.strip, prefill)
      returnA ⤙ maybe (Left StillOpen) Right answer
    Display message → select ⤙ MkPrompt message (one ("OK", Left StillOpen))
    Load question load → do
      opts ← effectIOAsync io attempt ⤙ load
      selectDyn ⤙ loadPrompt question <$> opts

-- | The follow-up question while its options load, once they are loaded or when loading failed.
loadPrompt ∷ Text → Maybe (Either Text (Seq (Text, Action))) → Prompt (Seq (Text, Either Outcome Action))
loadPrompt question loaded = MkPrompt text (options <> one ("Zurück", Left StillOpen))
 where
  (text, options) = case loaded of
    Nothing → (question <> "\n\nLädt …", mempty)
    Just (Left err) → (question <> "\n\n" <> plainTypst err, mempty)
    Just (Right opts) → (question, fmap (fmap Right) opts)

-- | Pending items per queue name in queue order, “Name n”, joined by “ · ”, or 'Nothing'
--   when there are none: items handled this session are not counted, queues sharing a name are
--   summed and names without items left out. A name with a queue that could not be loaded shows
--   “Name: Fehler”, one still loading “Name …”.
queueCounts ∷ Handled → [Queue] → Maybe Text
queueCounts handled queues =
  let counts = [(queue.name, (length (pendingIn handled queue) <$) <$> queue.items) | queue ← queues]
      shown name =
        let mine = snd <$> filter ((== name) . fst) counts
         in if any (maybe False isLeft) mine
              then Just [i|#{typstText name}: Fehler|]
              else
                if any isNothing mine
                  then Just [i|#{typstText name} …|]
                  else case sum (rights (catMaybes mine)) of
                    0 → Nothing
                    n → Just [i|#{typstText name} #{n}|]
   in case mapMaybe shown (ordNub (fst <$> counts)) of
        [] → Nothing
        parts → Just (Text.intercalate " · " parts)

-- | How many distinct skipped items the queues still list in the version they were skipped in.
skippedCount ∷ Handled → [Queue] → Int
skippedCount handled queues =
  Set.size $
    Set.fromList
      [ item.key
      | queue ← queues
      , Just (Right items) ← [queue.items]
      , item ← toList items
      , Map.lookup item.key handled.skipped == Just item.version
      ]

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
