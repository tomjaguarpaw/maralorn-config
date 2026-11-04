module StatusScript.DayPlan.Files
  ( Config (..)
  , readConfig
  , readTemplates
  , readDay
  , dayPath
  , plannedDays
  , writeDay
  , scheduled
  )
where

import Control.Exception.Safe (throwString)
import Data.Aeson qualified as Aeson
import Data.Set qualified as Set
import Data.String.Interpolate (i)
import Data.Text qualified as Text
import Data.Time (Day, LocalTime (..), defaultTimeLocale, formatTime, localDay, parseTimeM)
import GHC.Generics (Generically (..))
import Relude
import StatusScript.DayPlan
import StatusScript.DayPlan.Syntax (parseDocument, renderDocument)
import System.Directory qualified as Directory
import System.FilePath (takeFileName, (<.>), (</>))

-- | Contents of the day-plan config file written by Nix.
data Config = MkConfig
  { folder ∷ FilePath
  -- ^ Absolute path of the synced folder.
  , habiticaUserId ∷ Text
  }
  deriving stock Generic
  deriving Aeson.FromJSON via (Generically Config)

-- | Reads @day-plan.json@ from the XDG config directory; 'Nothing' if absent.
readConfig ∷ IO (Maybe Config)
readConfig = do
  path ← Directory.getXdgDirectory Directory.XdgConfig "day-plan.json"
  exists ← Directory.doesFileExist path
  if exists
    then
      Aeson.eitherDecodeFileStrict path >>= \case
        Left err → throwString [i|Cannot decode #{path}: #{err}|]
        Right config → pure (Just config)
    else pure Nothing

templatesPath ∷ Config → FilePath
templatesPath config = config.folder </> "Vorlagen.txt"

dayName ∷ Day → FilePath
dayName = formatTime defaultTimeLocale "%F"

dayPath ∷ Config → Day → FilePath
dayPath config day = config.folder </> dayName day <.> "txt"

readDocument ∷ FilePath → IO Document
readDocument path = do
  exists ← Directory.doesFileExist path
  if exists then parseDocument . decodeUtf8 <$> readFileBS path else pure (parseDocument "")

-- | Sync conflict copies of the file, reported but never read.
conflicts ∷ Config → String → IO [Problem]
conflicts config stem = do
  exists ← Directory.doesDirectoryExist config.folder
  names ← if exists then Directory.listDirectory config.folder else pure []
  pure
    [ MkProblem{file = config.folder </> name, line = Nothing, message = "Synchronisierungskonflikt, wird nicht gelesen"}
    | name ← sort names
    , (stem <> ".sync-conflict-") `isPrefixOf` name
    ]

-- | Absent file: no templates, no problem.
readTemplates ∷ Config → IO ([Template], [Problem])
readTemplates config = do
  document ← readDocument (templatesPath config)
  let (templates, problems) = templatesOf (templatesPath config) document
  conflictProblems ← conflicts config "Vorlagen"
  pure (templates, problems <> conflictProblems)

-- | Absent file: empty document.
readDay ∷ Config → Day → IO (Document, DayPlan, [Problem])
readDay config day = do
  document ← readDocument (dayPath config day)
  let (plan, problems) = dayPlanOf (dayPath config day) document
  conflictProblems ← conflicts config (dayName day)
  pure (document, plan, problems <> conflictProblems)

-- | Creates the folder if missing and replaces the file atomically.
writeDay ∷ Config → Day → Document → IO ()
writeDay config day document = do
  Directory.createDirectoryIfMissing True config.folder
  let path = dayPath config day
      temporary = config.folder </> ('.' : takeFileName path) <.> "tmp"
  writeFileText temporary (renderDocument document)
  Directory.renameFile temporary path

-- | The days that have a day file, earliest first.
plannedDays ∷ Config → IO [Day]
plannedDays config = do
  exists ← Directory.doesDirectoryExist config.folder
  names ← if exists then Directory.listDirectory config.folder else pure []
  pure $
    sort
      [ day
      | name ← names
      , Just stem ← [fmap toString (Text.stripSuffix ".txt" (toText name))]
      , Just day ← [parseTimeM False defaultTimeLocale "%F" stem]
      ]

-- | Tasks referenced by a block not yet over: today's from the given time on, every later day's in full.
scheduled ∷ Config → LocalTime → IO (Set Single)
scheduled config now = do
  let today = localDay now
  days ← filter (>= today) <$> plannedDays config
  Set.unions <$> forM days \day → do
    (_, plan, _) ← readDay config day
    pure (scheduledIn (if day == today then Just (localTimeOfDay now) else Nothing) plan)
