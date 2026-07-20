module StatusScript.Modules.Mail (mail, unreadChar, delayWarnings, MailKind (..)) where

import Data.Aeson (FromJSON, eitherDecode')
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, addUTCTime, getCurrentTime)
import Data.Time.Clock (UTCTime (..))
import GHC.Generics (Generically (..))
import Optics hiding ((|>))
import Reflex
import Reflex.Host.Headless (MonadHeadlessApp)
import Relude hiding (catMaybes)
import Shh ((|>))
import Shh qualified
import StatusScript.CommandUtil
import StatusScript.CommandUtil qualified as CommandUtil
import StatusScript.Env (Env (..))
import StatusScript.FileWatch qualified as FileWatch
import StatusScript.Mode (Mode (..), Modes, WorkMode (..))
import StatusScript.ReflexUtil
import StatusScript.Warnings
import System.FilePath ((</>))
import Witherable (catMaybes)

Shh.load Shh.Absolute ["notmuch"]

missingExecutables ∷ IO [FilePath]

data NotmuchInfo = MkNotmuchInfo
  { matched ∷ Int
  , total ∷ Int
  , authors ∷ Text
  , subject ∷ Text
  , date_relative ∷ Text
  , query ∷ (Text, Maybe Text)
  , tags ∷ Seq Text
  }
  deriving stock (Eq, Generic)
  deriving FromJSON via (Generically NotmuchInfo)

data MailKind
  = HSPing
  | HSChat
  | HSGitHub
  | GitHub
  | FlatAlert
  | EMail
  deriving stock (Eq, Show, Generic, Enum, Bounded)

mailKindHeading ∷ MailKind → Text
mailKindHeading = \case
  HSPing → "HS Ping"
  HSChat → "HS Chat"
  HSGitHub → "HS GitHub"
  GitHub → "GitHub"
  FlatAlert → "Wohnungsangebot"
  EMail → "E-Mail"

mailKindIcon ∷ MailKind → Char
mailKindIcon = \case
  HSPing → toEnum 0xf0b79 -- nf-md-chat
  HSChat → toEnum 0xf1309 -- nf-md-account_tie_voice_outline
  HSGitHub → toEnum 0xf10ca -- nf-md-account_tie_outline
  GitHub → toEnum 0xea84 -- nf-cod-github
  EMail → toEnum 0xeb1c -- nf-cod-mail
  FlatAlert → toEnum 0xf02dc -- nf-md-home

classifyMail ∷ NotmuchInfo → MailKind
classifyMail info
  | anyIn ["sent you a Ping", "@mentioned you in"] info.subject = HSPing
  | anyIn ["Basecamp"] info.authors || anyIn ["basecamp.com"] (fst info.query) = HSChat
  | anyIn ["heilmannsoftware"] (fst info.query) = HSGitHub
  | anyIn ["github.com"] (fst info.query) = GitHub
  | anyIn ["ImmoScout24"] info.authors
      || anyIn ["Ein neues Immobilien-Angebot", "Neue Immobilien in", "Treffer zu deiner Suche"] info.subject =
      FlatAlert
  | otherwise = EMail
 where
  anyIn = \needles haystack → any (`Text.isInfixOf` haystack) needles

mailKindTimeout ∷ MailKind → NominalDiffTime
mailKindTimeout = \case
  HSPing → 30 * minute
  HSChat → 120 * minute
  HSGitHub → 180 * minute
  GitHub → 180 * minute
  EMail → 180 * minute
  FlatAlert → 0

parseMailKind ∷ Text → Maybe MailKind
parseMailKind = \case
  "HS Ping" → Just HSPing
  "HS Chat" → Just HSChat
  "HS GitHub" → Just HSGitHub
  "GitHub" → Just GitHub
  "E-Mail" → Just EMail
  "Wohnungsangebot" → Just FlatAlert
  _ → Nothing

mkWarning ∷ Modes → NotmuchInfo → Maybe Warning
mkWarning modes info
  | mailKind `elem` showKinds, (not onlyUnread || isUnread) = Just w
  | otherwise = Nothing
 where
  (showKinds, onlyUnread) = case modes of
    (DND, _) → ([], True)
    (Sort, Working) → ([minBound .. maxBound], False)
    (Sort, _) → ([GitHub, EMail, FlatAlert], False)
    (Normal, Holiday) → ([GitHub, EMail, HSPing, FlatAlert], True)
    (Normal, Available) → ([GitHub, EMail, HSPing, HSChat, FlatAlert], True)
    (Normal, Working) → ([minBound .. maxBound], True)

  w =
    MkWarning
      { description = [fst (Text.breakOn "|" info.authors) <> ": " <> info.subject]
      , heading = mailKindHeading mailKind
      , barDisplay = Count
      , group = mailKindIcon mailKind
      , subgroup = if isUnread then Just unreadChar else Nothing
      }
  isUnread = "unread" `elem` info.tags
  mailKind = classifyMail info

unreadChar ∷ Char
unreadChar = toEnum 0xf0394 -- nf-md-new_box

mail ∷ MonadHeadlessApp t m ⇒ Env → Dynamic t Modes → m (Dynamic t [Warning])
mail env mode = do
  CommandUtil.reportMissing missingExecutables
  notmuch_update ← FileWatch.watchFile env (env.homeDir </> "Maildir/.notmuch/xapian") "flintlock"
  events ← performEventThreaded env (taggedAndUpdated mode notmuch_update) \case
    (DND, _) → pure mempty
    mode' →
      retryIndefinite 5 (notmuch "search" "--format=json" "folder:/\\/Inbox|\\/HS|\\/Code/" |> Shh.captureTrim)
        <&> (eitherDecode' >>> either (error . toText) id >>> fmapMaybe (mkWarning mode') >>> sortOn (.heading))
  holdDyn [] events

delayWarnings ∷ MonadHeadlessApp t m ⇒ Dynamic t Mode → Dynamic t [Warning] → m (Dynamic t [Warning])
delayWarnings mode warnings_dyn = do
  timeout_update_ev ← performEvent $ updated $ zipDynWith calcTimeout mode warnings_dyn
  current_timeout_dyn ← foldDyn ($) (Just $ UTCTime (toEnum 0) 0) timeout_update_ev
  let warning_throttle =
        zipDynWith
          ( \cases
              (Just timeout) warnings → do
                now' ← liftIO getCurrentTime
                pure $ if now' >= timeout then Just warnings else Nothing
              Nothing _ → pure Nothing
          )
          current_timeout_dyn
          warnings_dyn
  tick_minutes ← tickEvent 60
  holdDyn [] . catMaybes
    =<< performEvent (leftmost [updated warning_throttle, tag (current warning_throttle) tick_minutes])

-- Warnings will be shown if the current time is after the timeout.
-- A timeout of Nothing means we are waiting for a timeout to start.
calcTimeout ∷ MonadIO m ⇒ Mode → [Warning] → m (Maybe UTCTime → Maybe UTCTime)
calcTimeout m ws = do
  now' ← liftIO getCurrentTime
  pure case m of
    DND → id
    _ | null ws → (const Nothing) -- No warnings, reset timeout.
    Sort → minMaybe (Just now') -- Show now.
    Normal → minMaybe $ flip addUTCTime now' <$> warningsOffset ws -- Calculate minimum of current and previous timeout.
 where
  -- Calculate minimum on both Justs otherwise use the given value if any.
  minMaybe ∷ Maybe UTCTime → Maybe UTCTime → Maybe UTCTime
  minMaybe mnew mold = (min <$> mnew <*> mold) <|> mnew <|> mold

-- Calculate earliest timeout of all warnings.
warningsOffset ∷ [Warning] → Maybe NominalDiffTime
warningsOffset = fmap warningOffset >>> minimumOf folded

warningOffset ∷ Warning → NominalDiffTime
warningOffset w = case parseMailKind w.heading of
  Just mailKind → mailKindTimeout mailKind
  Nothing → headingTimeout w.heading

headingTimeout ∷ Text → NominalDiffTime
headingTimeout = \case
  "HS Review" → 60 * minute
  _ → 180 * minute

minute ∷ NominalDiffTime
minute = 60
