module StatusScript.Modules.Habitica
  ( habiticaState
  , cronWarning
  , Daily (..)
  , ChecklistItem (..)
  , Tag (..)
  , Todo (..)
  , habiticaOptions
  , habiticaUserId
  , fetchDailies
  , fetchTodos
  , fetchDayStart
  , fetchTags
  , completeTodo
  , completeDaily
  , tickChecklistItem
  )
where

import Control.Exception.Safe (handleAny)
import Data.Aeson qualified as Aeson
import Data.Map.Strict qualified as Map
import Data.String.Interpolate (i)
import Data.Text qualified as Text
import Data.Time qualified as Time
import GHC.Generics (Generically (..))
import Network.Wreq qualified as Wreq
import Optics
import Reflex hiding (Group)
import Reflex.Host.Headless (MonadHeadlessApp)
import Relude
import Say (sayErr)
import StatusScript.CommandUtil (retryIndefinite)
import StatusScript.Env (Env)
import StatusScript.Mode (Mode (..))
import StatusScript.ReflexUtil (flexiblePoll)
import StatusScript.Warnings (BarDisplay (..), Warning (..))
import System.Directory qualified as Directory
import System.Environment qualified as Environment
import System.Timeout (timeout)

-- | Base URL of the self-hosted Habitica instance's REST API, without a trailing slash.
-- Duplicated from @packages/habitica@ on purpose: that package's client is Bluefin-shaped and
-- models none of the state this module needs.
apiUrl ∷ Text
apiUrl = "https://habitica.maralorn.de/api/v3"

tokenPath ∷ FilePath
tokenPath = "/run/agenix/habitica/api_token"

-- | Nothing here is urgent, and every poll is a full user-document read on a Celeron.
pollInterval ∷ Int
pollInterval = 60_000_000

-- | Cron flips at most once a day, so this only bounds how late the warning appears after day start.
cronPollInterval ∷ Int
cronPollInterval = 900_000_000

-- | Wall-clock bound on resolving one quest key against @\/content@. That happens on a cache
-- miss only — about once per quest, since a party changes quest every few days — so this is not a
-- per-poll cost. Nothing sets a response timeout on top of it: the phase is a single request, so
-- http-client's own 30 s default could only ever fire later than this bound does.
contentBudget ∷ Int
contentBudget = 30_000_000

-- | One line on the @habitica@ socket. Published as a list of at most one element:
-- eww cannot index into a JSON @null@, so every optional value on this socket — including
-- the document itself — is a list, and every reader is a @for@. The list is empty until the
-- first successful poll.
data HabiticaState = MkHabiticaState
  { solo ∷ [Character]
  -- ^ The user's own character, drawn on its own. At most one element, and non-empty exactly when
  --   'party' is empty: with a party the user is the first row of the roster instead. A party fetch that
  --   *fails* publishes nothing at all, so it can never move the panel into this state.
  , party ∷ [PartyState]
  -- ^ At most one element; empty when the user is in no party.
  }
  deriving stock (Eq, Show, Generic)
  deriving Aeson.ToJSON via (Generically HabiticaState)

-- | Mana, for a user the class system is switched on for.
data ManaState = MkManaState
  { mp ∷ Double
  -- ^ Current mana, 0 to 'maxMp'.
  , maxMp ∷ Double
  -- ^ Maximum mana; computed from intelligence and gear, and at least 30.
  }
  deriving stock (Eq, Show, Generic)
  deriving Aeson.ToJSON via (Generically ManaState)

-- | The user's party, as far as the overlay shows it.
data PartyState = MkPartyState
  { name ∷ Text
  -- ^ The party's display name.
  , quest ∷ [QuestState]
  -- ^ At most one element; empty when no quest is running.
  , members ∷ [Character]
  -- ^ Never empty: the user's own character first, everyone else after it sorted by name so the
  --   list does not reshuffle between polls.
  }
  deriving stock (Eq, Show, Generic)
  deriving Aeson.ToJSON via (Generically PartyState)

-- | The running quest. A quest is either a boss fight or a collection, never both.
data QuestState = MkQuestState
  { name ∷ Text
  -- ^ Display name of the quest. Falls back to the content key, e.g. @"basilist"@, when
  --   @\/content@ could not be read.
  , boss ∷ [BossState]
  -- ^ At most one element. Empty for a collection quest.
  , collected ∷ [QuestItem]
  -- ^ Empty for a boss quest.
  , damageDealt ∷ Double
  -- ^ Damage the user will deal to the boss at the next cron.
  , damageTaken ∷ Double
  -- ^ Damage the user will take at the next cron, accumulated from missed dailies.
  }
  deriving stock (Eq, Show, Generic)
  deriving Aeson.ToJSON via (Generically QuestState)

-- | The boss of a running boss quest.
data BossState = MkBossState
  { name ∷ Text
  -- ^ Display name of the boss. Falls back to the quest's own name when the quest key did not
  --   resolve against @\/content@, which is also the only case in which this whole record is built
  --   from the group document's shape alone.
  , hp ∷ Double
  -- ^ Health the boss has left.
  , maxHp ∷ [Double]
  -- ^ At most one element: the boss's health at full, which is the denominator of the bar. Empty
  --   when the quest key did not resolve, which is the only case in which no bar is drawn.
  }
  deriving stock (Eq, Show, Generic)
  deriving Aeson.ToJSON via (Generically BossState)

-- | One kind of quest item and how many of it the party has gathered.
data QuestItem = MkQuestItem
  { name ∷ Text
  -- ^ Display name of the item. Falls back to its content key, e.g. @"fireCoral"@, when
  --   @\/content@ could not be read.
  , count ∷ Int
  -- ^ How many the party has gathered so far.
  , required ∷ [Int]
  -- ^ At most one element: how many the quest needs in total. Empty when @\/content@ did not name the item.
  }
  deriving stock (Eq, Show, Generic)
  deriving Aeson.ToJSON via (Generically QuestItem)

-- | One Habitica character as the panel draws it: the user, or one party member. The user's own
-- character is described by both endpoints; it is always built from @\/user@, whose fields are not
-- subject to the party query's @.lean()@ projection.
data Character = MkCharacter
  { name ∷ Text
  -- ^ Profile name.
  , level ∷ Int
  , hp ∷ Double
  , maxHp ∷ Double
  , exp ∷ Double
  -- ^ Experience within the current level.
  , toNextLevel ∷ Double
  -- ^ Experience the current level costs in total, so the bar is @exp \/ toNextLevel@. Never 0.
  , mana ∷ [ManaState]
  -- ^ At most one element; empty when the class system does not apply to this character, which is
  --   the only case in which mana does not exist.
  , sleeping ∷ Bool
  -- ^ Resting in the inn, so this character takes no damage at cron.
  }
  deriving stock (Eq, Show, Generic)
  deriving Aeson.ToJSON via (Generically Character)

-- | The @{success, data, …}@ wrapper every endpoint answers with.
newtype Envelope a = MkEnvelope
  { payload ∷ a
  -- ^ The response's @data@ field, which cannot be a record field name here.
  }

instance Aeson.FromJSON a ⇒ Aeson.FromJSON (Envelope a) where
  parseJSON = Aeson.withObject "Envelope" \object' → MkEnvelope <$> object' Aeson..: "data"

-- | The user document, cut to the fields the overlay reads.
data User = MkUser
  { profile ∷ Profile
  , stats ∷ UserStats
  , party ∷ Maybe UserParty
  , preferences ∷ Preferences
  , flags ∷ UserFlags
  }
  deriving stock (Eq, Show, Generic)
  deriving Aeson.FromJSON via (Generically User)

newtype UserFlags = MkUserFlags
  { classSelected ∷ Maybe Bool
  -- ^ The user has picked a class, which happens at level 10 at the earliest.
  }
  deriving stock (Eq, Show, Generic)
  deriving Aeson.FromJSON via (Generically UserFlags)

-- | The user's @party@ block. Absence of 'partyId' is how a partyless account looks, and it
-- is what gates the two extra requests.
data UserParty = MkUserParty
  { partyId ∷ Maybe Text
  -- ^ The party's uuid, from the @_id@ key, which cannot be a record field name here.
  , quest ∷ Maybe UserQuest
  }
  deriving stock (Eq, Show)

instance Aeson.FromJSON UserParty where
  parseJSON = Aeson.withObject "UserParty" \object' →
    MkUserParty <$> object' Aeson..:? "_id" <*> object' Aeson..:? "quest"

-- | The user's own pending contribution to the party quest.
newtype UserQuest = MkUserQuest
  { progress ∷ Maybe UserQuestProgress
  }
  deriving stock (Eq, Show, Generic)
  deriving Aeson.FromJSON via (Generically UserQuest)

data UserQuestProgress = MkUserQuestProgress
  { up ∷ Maybe Double
  -- ^ Damage queued against the boss.
  , down ∷ Maybe Double
  -- ^ Damage queued against the user.
  }
  deriving stock (Eq, Show, Generic)
  deriving Aeson.FromJSON via (Generically UserQuestProgress)

-- | The @stats@ block of a user or of a party member. 'maxHealth', 'maxMP' and 'toNextLevel' are
-- the fields the server only computes when the request carried no @userFields@ parameter — for a
-- party member, when it carried @includeAllPublicFields=true@ instead.
data UserStats = MkUserStats
  { hp ∷ Double
  , maxHealth ∷ Double
  , lvl ∷ Int
  , mp ∷ Double
  , maxMP ∷ Double
  , exp ∷ Double
  -- ^ Experience within the current level; the server subtracts 'toNextLevel' on every level-up.
  , toNextLevel ∷ Double
  -- ^ Experience the current level costs in total.
  }
  deriving stock (Eq, Show, Generic)
  deriving Aeson.FromJSON via (Generically UserStats)

-- | A daily as @GET \/tasks\/user?type=dailys@ returns it. 'isDue' is a stored column that
-- the server only recomputes when the request carries a @dueDate@ parameter, so this type is
-- only meaningful for a response to such a request.
data Daily = MkDaily
  { id ∷ Text
  -- ^ Decoded from @_id@, which is what a lean task document carries.
  , text ∷ Text
  -- ^ Title of the daily.
  , isDue ∷ Bool
  , completed ∷ Bool
  -- ^ Already ticked off for the current day; reset by cron at the day rollover.
  , checklist ∷ Maybe [ChecklistItem]
  -- ^ Absent for a daily last written before the field existed: the query is @.lean()@, so no
  --   schema default is applied on read. Absence and an empty array mean the same thing here.
  , tags ∷ Maybe [Text]
  -- ^ Ids of the tags the daily carries; absent on a document last written before the field existed.
  }
  deriving stock (Eq, Show, Generic)

instance Aeson.FromJSON Daily where
  parseJSON = Aeson.genericParseJSON taskOptions

-- | An open todo as @GET \/tasks\/user?type=todos@ returns it.
data Todo = MkTodo
  { id ∷ Text
  -- ^ Decoded from @_id@.
  , text ∷ Text
  -- ^ Title of the todo.
  , date ∷ Maybe Time.UTCTime
  -- ^ The due date; absent or null when it has none.
  }
  deriving stock (Eq, Show, Generic)

instance Aeson.FromJSON Todo where
  parseJSON = Aeson.genericParseJSON taskOptions

-- | A tag as @GET \/tags@ returns it; tasks refer to it by 'id'.
data Tag = MkTag
  { id ∷ Text
  , name ∷ Text
  }
  deriving stock (Eq, Show, Generic)
  deriving Aeson.FromJSON via (Generically Tag)

-- | Lean task documents name their id @_id@.
taskOptions ∷ Aeson.Options
taskOptions = Aeson.defaultOptions{Aeson.fieldLabelModifier = \case "id" → "_id"; other → other}

-- | One entry of a daily's checklist. All fields are required for the reason 'Daily'\'s
-- 'checklist' is not: an entry can only exist because the array was written, and a write applies the
-- schema defaults. Any further field an entry carries, such as the @linkId@ of an entry inherited
-- from a challenge, is ignored.
data ChecklistItem = MkChecklistItem
  { id ∷ Text
  -- ^ Identifies the entry within its daily.
  , text ∷ Text
  -- ^ Title of the entry; the empty string when the user left it blank.
  , completed ∷ Bool
  -- ^ Ticked off for the current day. Scoring the daily does not touch this, and ticking every
  --   entry does not complete the daily; cron clears it together with its daily.
  }
  deriving stock (Eq, Show, Generic)
  deriving Aeson.FromJSON via (Generically ChecklistItem)

-- | The party group document from @GET \/groups\/party@.
data Group = MkGroup
  { name ∷ Text
  , quest ∷ Maybe GroupQuest
  }
  deriving stock (Eq, Show, Generic)
  deriving Aeson.FromJSON via (Generically Group)

-- | The shared quest. The block stays populated after a quest ends, so 'active' is what
-- decides whether there is anything to show.
data GroupQuest = MkGroupQuest
  { key ∷ Maybe Text
  , active ∷ Bool
  , progress ∷ Maybe GroupQuestProgress
  }
  deriving stock (Eq, Show, Generic)
  deriving Aeson.FromJSON via (Generically GroupQuest)

data GroupQuestProgress = MkGroupQuestProgress
  { hp ∷ Maybe Double
  -- ^ Boss health remaining. Ending a quest resets it to @0@ instead of dropping it, and
  --   starting a collection quest does not touch it, so only an empty 'collect' makes it mean
  --   anything.
  , collect ∷ Maybe (Map Text Int)
  -- ^ Collected counts per item key; absent or empty on a boss quest.
  }
  deriving stock (Eq, Show, Generic)
  deriving Aeson.FromJSON via (Generically GroupQuestProgress)

-- | The part of @GET \/content@ the panel reads. The document describes the whole game in
-- 2.8 MB; everything outside 'quests' is dropped here rather than by a @?filter=@ parameter,
-- which is an exclusion list and would have to name the 55 other top-level keys.
newtype Content = MkContent
  { quests ∷ Map Text QuestContent
  -- ^ Keyed by the same quest keys the group document names.
  }
  deriving stock (Eq, Show, Generic)
  deriving Aeson.FromJSON via (Generically Content)

-- | One quest's content entry. Every string is already resolved to the language of the
-- account the token belongs to — the server localizes before serializing, so no request
-- parameter is involved and no i18n object ever reaches the decoder.
data QuestContent = MkQuestContent
  { text ∷ Text
  -- ^ Display name of the quest, e.g. @"Lunar Battle, Part 2: Stop the Overshadowing Stress"@.
  , boss ∷ Maybe QuestBossContent
  -- ^ A quest is either a boss fight or a collection, so exactly one of this and 'collect' is present.
  , collect ∷ Maybe (Map Text QuestCollectContent)
  -- ^ Keyed by the same item keys the group document counts.
  }
  deriving stock (Eq, Show, Generic)
  deriving Aeson.FromJSON via (Generically QuestContent)

-- | A quest boss. A rage boss also carries a @rage@ block here describing a second meter;
-- the panel does not draw it, so such a boss looks like any other.
data QuestBossContent = MkQuestBossContent
  { name ∷ Text
  -- ^ Display name of the boss, e.g. @"Overshadowing Stress"@.
  , hp ∷ Double
  -- ^ The boss's health at full, which is what the group document's remaining health counts down from.
  }
  deriving stock (Eq, Show, Generic)
  deriving Aeson.FromJSON via (Generically QuestBossContent)

-- | One kind of item a collection quest asks for.
data QuestCollectContent = MkQuestCollectContent
  { text ∷ Text
  -- ^ Display name of the item, e.g. @"Fire Coral"@.
  , count ∷ Int
  -- ^ How many of it the quest needs in total.
  }
  deriving stock (Eq, Show, Generic)
  deriving Aeson.FromJSON via (Generically QuestCollectContent)

-- | Quest content resolved so far, for the lifetime of the process. A key mapped to
-- 'Nothing' is one the content document was read for and did not describe; caching that is
-- what stops a key the server does not know from refetching 2.8 MB on every poll. A key with
-- no entry has not been resolved yet, which is also how a failed read leaves it. Polls never
-- overlap — 'StatusScript.ReflexUtil.performEventThreaded' runs them on one thread — so this
-- needs no locking.
type QuestContentCache = IORef (Map Text (Maybe QuestContent))

-- | A party member from @GET \/groups\/party\/members?includeAllPublicFields=true@. Without that
-- query the projection is names only; with it the server computes @maxHealth@, @maxMP@ and
-- @toNextLevel@ into 'stats' and returns 'preferences' and 'flags'. The query is @.lean()@, so
-- anything mongo does not store is simply absent; the fields that are not optional here are the ones
-- the server computes or writes at signup.
data Member = MkMember
  { id ∷ Text
  -- ^ Copied from @_id@ by the server on every response, so it is present even under @.lean()@.
  , profile ∷ Profile
  , stats ∷ UserStats
  , preferences ∷ Preferences
  , flags ∷ Maybe UserFlags
  -- ^ The projection selects two flags only, so an account that has set neither has no @flags@
  --   object at all. Absence reads as "no class picked", which is what hides the mana bar.
  }
  deriving stock (Eq, Show, Generic)
  deriving Aeson.FromJSON via (Generically Member)

newtype Profile = MkProfile
  { name ∷ Text
  }
  deriving stock (Eq, Show, Generic)
  deriving Aeson.FromJSON via (Generically Profile)

-- | The user preferences the overlay reads. Shared by the user and by party members.
data Preferences = MkPreferences
  { sleep ∷ Maybe Bool
  -- ^ Resting in the inn.
  , disableClasses ∷ Maybe Bool
  -- ^ The user opted out of the class system, so mana does not apply.
  }
  deriving stock (Eq, Show, Generic)
  deriving Aeson.FromJSON via (Generically Preferences)

-- | The user document as @GET \/user?userFields=preferences.dayStart@ returns it.
newtype DayStartUser = MkDayStartUser
  { preferences ∷ DayStartPreferences
  }
  deriving stock (Eq, Show, Generic)
  deriving Aeson.FromJSON via (Generically DayStartUser)

newtype DayStartPreferences = MkDayStartPreferences
  { dayStart ∷ Int
  -- ^ Hour of the custom day start, 0 to 23, in the user's timezone.
  }
  deriving stock (Eq, Show, Generic)
  deriving Aeson.FromJSON via (Generically DayStartPreferences)

-- | The user document as a plain @GET \/user@, without @userFields@, returns it, cut to the cron flag.
newtype CronUser = MkCronUser
  { needsCron ∷ Bool
  -- ^ The user's day has rolled over since the last cron. Computed by the server from the day start
  --   and timezone, and only present when the request carried no @userFields@.
  }
  deriving stock (Eq, Show, Generic)
  deriving Aeson.FromJSON via (Generically CronUser)

-- | The Habitica user id from @HABITICA_USER_ID@.
habiticaUserId ∷ IO Text
habiticaUserId = toText <$> Environment.getEnv "HABITICA_USER_ID"

wreqOptions ∷ IO Wreq.Options
wreqOptions = habiticaOptions =<< habiticaUserId

-- | Request options authenticating as the given Habitica user with the token from 'tokenPath'.
habiticaOptions ∷ Text → IO Wreq.Options
habiticaOptions user = do
  token ← Text.strip . decodeUtf8 <$> readFileBS tokenPath
  pure $
    Wreq.defaults
      & lensVL (Wreq.header "x-api-user") .~ [encodeUtf8 user]
      & lensVL (Wreq.header "x-api-key") .~ [encodeUtf8 token]
      & lensVL (Wreq.header "x-client") .~ [[i|#{user}-status-script|]]

-- | GET a path below 'apiUrl', query string included, and decode the response's @data@ field.
fetch ∷ ∀ a. Aeson.FromJSON a ⇒ Wreq.Options → Text → IO a
fetch options path = do
  response ← Wreq.getWith options [i|#{apiUrl}#{path}|]
  case Aeson.eitherDecode @(Envelope a) (response ^. lensVL Wreq.responseBody) of
    Left err → fail [i|Failed to parse #{path}: #{err}|]
    Right envelope → pure envelope.payload

-- | The dailies of the user, with 'Daily.isDue' computed for the Habitica day, which starts at the
-- user's custom day start, that the given instant falls in.
fetchDailies ∷ Wreq.Options → Time.UTCTime → IO [Daily]
fetchDailies options instant = fetch options [i|/tasks/user?type=dailys&dueDate=#{Time.formatTime Time.defaultTimeLocale "%FT%TZ" instant}|]

-- | The user's open todos.
fetchTodos ∷ Wreq.Options → IO [Todo]
fetchTodos options = fetch options "/tasks/user?type=todos"

-- | All tags of the user.
fetchTags ∷ Wreq.Options → IO [Tag]
fetchTags options = fetch options "/tags"

-- | The hour, in the user's timezone, at which the user's Habitica day starts.
fetchDayStart ∷ Wreq.Options → IO Int
fetchDayStart options = (.preferences.dayStart) <$> fetch @DayStartUser options "/user?userFields=preferences.dayStart"

-- | POST to a path below 'apiUrl' with an empty JSON object as body. A non-2xx status throws.
post ∷ Wreq.Options → Text → IO ()
post options path = void (Wreq.postWith options [i|#{apiUrl}#{path}|] (Aeson.object []))

-- | Check off a todo, or a daily.
completeTodo ∷ Wreq.Options → Text → IO ()
completeTodo options todoId = post options [i|/tasks/#{todoId}/score/up|]

-- | Check off a daily, unless it already is, so a second tick from a stale listing does nothing.
completeDaily ∷ Wreq.Options → Text → IO ()
completeDaily options dailyId = do
  daily ← fetch @Daily options [i|/tasks/#{dailyId}|]
  unless daily.completed (post options [i|/tasks/#{dailyId}/score/up|])

-- | Tick one checklist entry of a daily; the entry is left alone when it is already ticked, because
-- the call toggles. When that leaves every entry ticked, the daily itself is checked off, unless it
-- already is.
tickChecklistItem ∷ Wreq.Options → Text → Text → IO ()
tickChecklistItem options dailyId itemId = do
  daily ← fetch @Daily options [i|/tasks/#{dailyId}|]
  let open = [item | item ← fromMaybe [] daily.checklist, not item.completed]
  when (any ((== itemId) . (.id)) open) do
    post options [i|/tasks/#{dailyId}/checklist/#{itemId}/score|]
    when (all ((== itemId) . (.id)) open && not daily.completed) do
      post options [i|/tasks/#{dailyId}/score/up|]

-- | The content entry for one quest key, resolved at most once per process. Nothing retries inside
-- the bound: the retry is simply the next poll. A read that fails or runs out of budget yields
-- 'Nothing' and is not cached, so the panel falls back to the raw keys for this poll and tries again
-- on the next one — hp, level and party publish either way.
questContent ∷ Wreq.Options → QuestContentCache → Text → IO (Maybe QuestContent)
questContent options cache key = do
  cached ← Map.lookup key <$> readIORef cache
  case cached of
    Just resolved → pure resolved
    Nothing → do
      fetched ← timeout contentBudget (handleAny report (Just . (.quests) <$> fetch @Content options "/content"))
      case join fetched of
        Nothing → pure Nothing
        Just quests → do
          let resolved = Map.lookup key quests
          modifyIORef' cache (Map.insert key resolved)
          pure resolved
 where
  report err = Nothing <$ sayErr [i|Reading the quest content failed, falling back to content keys. Error: #{displayException err}|]

-- | The user's character and, when there is one, the whole party's. Yields the empty list until
-- the first poll succeeds; a failing request is retried rather than published, so the panel keeps its
-- last value.
habiticaState ∷ MonadHeadlessApp t m ⇒ Env → m (Dynamic t [HabiticaState])
habiticaState env = whenTokenPresent do
  contentCache ← liftIO (newIORef mempty)
  holdDyn [] =<< flexiblePoll env (retryIndefinite 60 (fetchState contentCache) <&> (,pollInterval))

-- | Runs the producer only when the API token exists; otherwise logs and yields the empty list.
whenTokenPresent ∷ (Reflex t, MonadIO m) ⇒ m (Dynamic t [a]) → m (Dynamic t [a])
whenTokenPresent producer =
  liftIO (Directory.doesFileExist tokenPath) >>= \case
    False → do
      sayErr [i|No Habitica token at #{tokenPath}, disabling Habitica support.|]
      pure (constDyn [])
    True → producer

-- | A warning while the user's Habitica day has rolled over without a cron, hidden in 'DND'.
-- Polls every minute while it shows, so it clears soon after cron runs.
cronWarning ∷ MonadHeadlessApp t m ⇒ Env → Dynamic t Mode → m (Dynamic t [Warning])
cronWarning env mode = do
  warning_dyn ← whenTokenPresent $ holdDyn [] =<< flexiblePoll env (retryIndefinite 60 fetchCronWarning <&> mkPoll)
  pure $ zipDynWith (\case DND → const []; _ → id) mode warning_dyn
 where
  mkPoll warnings = (warnings, if null warnings then cronPollInterval else pollInterval)

-- | Must request the whole user document: the server omits @needsCron@ when @userFields@ is set.
fetchCronWarning ∷ IO [Warning]
fetchCronWarning = do
  options ← wreqOptions
  user ← fetch @CronUser options "/user"
  pure [cronPending | user.needsCron]

cronPending ∷ Warning
cronPending =
  MkWarning
    { description = ["Cron ist heute noch nicht gelaufen"]
    , heading = "Habitica"
    , barDisplay = Text "Cron"
    , group = toEnum 0xf04e5 -- nf-md-sword
    , subgroup = Nothing
    }

fetchState ∷ QuestContentCache → IO [HabiticaState]
fetchState contentCache = do
  options ← wreqOptions
  ownId ← habiticaUserId
  user ← fetch @User options "/user"
  roster ← case user.party >>= (.partyId) of
    Nothing → pure Nothing
    Just _ → do
      partyGroup ← fetch @Group options "/groups/party"
      -- includeAllPublicFields is what puts stats (with the computed maxHealth), preferences and
      -- flags in the payload; the default projection is names only. 60 is the largest limit the
      -- endpoint accepts, so this is the fewest possible pages.
      members ← fetch @[Member] options "/groups/party/members?includeAllPublicFields=true&limit=60"
      pure (Just (partyGroup, sortOn (.profile.name) (filter ((/= ownId) . (.id)) members)))
  let others = foldMap snd roster
      own = mkCharacter user.profile.name user.stats (Just user.flags) user.preferences
  party ← forM (maybeToList roster) \(partyGroup, _) →
    mkPartyState options contentCache own (user.party >>= (.quest)) partyGroup others
  pure
    [ MkHabiticaState
        { solo = [own | null party]
        , party
        }
    ]

mkCharacter ∷ Text → UserStats → Maybe UserFlags → Preferences → Character
mkCharacter name stats flags preferences =
  MkCharacter
    { name
    , level = stats.lvl
    , hp = stats.hp
    , maxHp = stats.maxHealth
    , exp = stats.exp
    , toNextLevel = stats.toNextLevel
    , mana = mkManaState stats flags preferences
    , sleeping = preferences.sleep == Just True
    }

-- | 'mkCharacter' for a row that comes from the party roster rather than from @\/user@.
mkMemberCharacter ∷ Member → Character
mkMemberCharacter member =
  mkCharacter member.profile.name member.stats member.flags member.preferences

-- | Takes the roster without the user's own row, in the order the 'PartyState' members field documents.
mkPartyState
  ∷ Wreq.Options → QuestContentCache → Character → Maybe UserQuest → Group → [Member] → IO PartyState
mkPartyState options cache own userQuest partyGroup others = do
  quest ← traverse (mkQuestState options cache userQuest) (find (.active) partyGroup.quest)
  pure
    MkPartyState
      { name = partyGroup.name
      , quest = maybeToList (join quest)
      , members = own : (mkMemberCharacter <$> others)
      }

mkQuestState ∷ Wreq.Options → QuestContentCache → Maybe UserQuest → GroupQuest → IO (Maybe QuestState)
mkQuestState options cache userQuest groupQuest = case groupQuest.key of
  Nothing → pure Nothing
  Just key → do
    content ← questContent options cache key
    let userProgress = userQuest >>= (.progress)
        collect = maybe [] Map.toList (groupQuest.progress >>= (.collect))
        name = maybe key (.text) content
        bossContent = content >>= (.boss)
        {- Whether the quest has a boss at all. An unresolved key leaves the group document's own
        shape as the only evidence, and there 'GroupQuestProgress.hp' is meaningless unless
        'GroupQuestProgress.collect' is empty. -}
        hasBoss = maybe (null collect) (isJust . (.boss)) content
        itemContent itemKey = do
          items ← content >>= (.collect)
          Map.lookup itemKey items
    pure $
      Just
        MkQuestState
          { name
          , boss =
              [ MkBossState
                  { name = maybe name (.name) bossContent
                  , hp
                  , maxHp = maybeToList ((.hp) <$> bossContent)
                  }
              | hasBoss
              , hp ← maybeToList (groupQuest.progress >>= (.hp))
              ]
          , collected =
              [ MkQuestItem
                  { name = maybe itemKey (.text) item
                  , count = gathered
                  , required = maybeToList ((.count) <$> item)
                  }
              | (itemKey, gathered) ← collect
              , let item = itemContent itemKey
              ]
          , damageDealt = fromMaybe 0 (userProgress >>= (.up))
          , damageTaken = fromMaybe 0 (userProgress >>= (.down))
          }

-- | Mana exists only where Habitica's own client draws a mana bar. Transcribed from
-- @website\/common\/script\/libs\/hasClass.js@, because the API cannot answer the question: it
-- computes a maximum of at least 30 for every account, including one that has no class.
mkManaState ∷ UserStats → Maybe UserFlags → Preferences → [ManaState]
mkManaState stats flags preferences
  | stats.lvl >= 10
  , (flags >>= (.classSelected)) == Just True
  , preferences.disableClasses /= Just True =
      [MkManaState{mp = stats.mp, maxMp = stats.maxMP}]
  | otherwise = []
