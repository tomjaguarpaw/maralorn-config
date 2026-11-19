module StatusScript.Modules.Mail (mail, unreadChar, delayWarnings, unreadQuery) where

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
import StatusScript.MailKind (MailKind (..), MailThread (..), classifyMail, mailFolders, shownIn)
import StatusScript.Mode (Mode (..), Modes, WorkMode)
import StatusScript.ReflexUtil
import StatusScript.Warnings
import System.FilePath ((</>))
import Witherable (catMaybes)

Shh.load Shh.Absolute ["notmuch"]

missingExecutables ∷ IO [FilePath]

data NotmuchInfo = MkNotmuchInfo
  { thread ∷ Text
  , matched ∷ Int
  , total ∷ Int
  , authors ∷ Text
  , subject ∷ Text
  , date_relative ∷ Text
  , query ∷ (Text, Maybe Text)
  , tags ∷ Seq Text
  }
  deriving stock (Eq, Generic)
  deriving FromJSON via (Generically NotmuchInfo)

mailKindHeading ∷ MailKind → Text
mailKindHeading = \case
  HSPing → "HS Ping"
  HSChat → "HS Chat"
  HSGitHub → "HS GitHub"
  GitHub → "GitHub"
  EMail → "E-Mail"

mailKindIcon ∷ MailKind → Char
mailKindIcon = \case
  HSPing → toEnum 0xf0b79 -- nf-md-chat
  HSChat → toEnum 0xf1309 -- nf-md-account_tie_voice_outline
  HSGitHub → toEnum 0xf10ca -- nf-md-account_tie_outline
  GitHub → toEnum 0xea84 -- nf-cod-github
  EMail → toEnum 0xeb1c -- nf-cod-mail

mailKindTimeout ∷ MailKind → NominalDiffTime
mailKindTimeout = \case
  HSPing → 30 * minute
  HSChat → 120 * minute
  HSGitHub → 180 * minute
  GitHub → 180 * minute
  EMail → 180 * minute

parseMailKind ∷ Text → Maybe MailKind
parseMailKind = \case
  "HS Ping" → Just HSPing
  "HS Chat" → Just HSChat
  "HS GitHub" → Just HSGitHub
  "GitHub" → Just GitHub
  "E-Mail" → Just EMail
  _ → Nothing

mkWarning ∷ NotmuchInfo → MailKind → Warning
mkWarning info mailKind =
  MkWarning
    { description = [fst (Text.breakOn "|" info.authors) <> ": " <> info.subject]
    , heading = mailKindHeading mailKind
    , barDisplay = Count
    , group = mailKindIcon mailKind
    , subgroup = if isUnread then Just unreadChar else Nothing
    }
 where
  isUnread = "unread" `elem` info.tags

-- | The unread threads of the 'mailFolders' that the work mode shows, each with its kind.
shownThreads ∷ WorkMode → IO [(NotmuchInfo, MailKind)]
shownThreads workMode =
  concat <$> forM mailFolders \(folder, _) → do
    found ← notmuch "search" "--format=json" ("tag:unread and folder:" <> folder) |> Shh.captureTrim
    pure
      [ (info, kind)
      | info ← either (error . toText) id (eitherDecode' found)
      , let kind = classifyMail MkMailThread{subject = info.subject, authors = info.authors, messageIds = fst info.query}
      , shownIn workMode folder kind
      ]

-- | The notmuch query for the unread threads the work mode shows, or an empty text if it shows none.
unreadQuery ∷ WorkMode → IO Text
unreadQuery workMode = do
  threads ← shownThreads workMode
  pure
    if null threads
      then ""
      else "tag:unread and (" <> Text.intercalate " or " ["thread:" <> info.thread | (info, _) ← threads] <> ")"

unreadChar ∷ Char
unreadChar = toEnum 0xf0394 -- nf-md-new_box

mail ∷ MonadHeadlessApp t m ⇒ Env → Dynamic t Modes → m (Dynamic t [Warning])
mail env mode = do
  CommandUtil.reportMissing missingExecutables
  notmuch_update ← FileWatch.watchFile env (env.homeDir </> "Maildir/.notmuch/xapian") "flintlock"
  events ← performEventThreaded env (taggedAndUpdated mode notmuch_update) \case
    (DND, _) → pure mempty
    (Normal, workMode) → retryIndefinite 5 (shownThreads workMode) <&> (fmap (uncurry mkWarning) >>> sortOn (.heading))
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
  Nothing → 180 * minute

minute ∷ NominalDiffTime
minute = 60
