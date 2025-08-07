module StatusScript.Modules.Calendar (calendar) where

import Data.Aeson qualified as Aeson
import Data.List qualified as List
import Data.Text qualified as Text
import Data.Time (getCurrentTime)
import Data.Time qualified as Time
import GHC.Generics (Generically (..))
import Reflex
import Reflex.Host.Headless (MonadHeadlessApp)
import Relude hiding (mapMaybe)
import Shh ((|>))
import Shh qualified
import StatusScript.CommandUtil
import StatusScript.CommandUtil qualified as CommandUtil
import StatusScript.Env (Env (..))
import StatusScript.ReflexUtil qualified as ReflexUtil

Shh.load Shh.Absolute ["khal"]

missingExecutables :: IO [FilePath]

data Appointment = MkAppointment
  { start_date :: Text
  , start_time :: Text
  , end :: Text
  , title :: Text
  , description :: Text
  , location :: Text
  , calendar :: Text
  }
  deriving stock (Eq, Generic)
  deriving Aeson.ToJSON via (Generically Appointment)

calendars :: [String]
calendars =
  [ "Standard"
  , "Planung"
  , "HS"
  , "Ott"
  , "Mathechor"
  , "Konzertmeister"
  ]

params :: [String]
params =
  [ "list"
  , "-o"
  , "now"
  , "2h"
  , "-df"
  , ""
  , "-f"
  , "@=@{start-date}@@@{start-time}@@@{end}@@@{title}@@@{description}@@@{location}@@@{calendar}"
  ]
    <> ("-a" : List.intersperse "-a" calendars)

calendar :: MonadHeadlessApp t m => Env -> m (Event t [Appointment])
calendar = \env -> do
  CommandUtil.reportMissing missingExecutables
  tick <- ReflexUtil.tickEvent (5 * 60)
  pb_ev <- getPostBuild
  ReflexUtil.performEventThreaded env (pb_ev <> tick) $ const do
    tdy <- toText . Time.formatTime Time.defaultTimeLocale "%F " <$> getCurrentTime
    appointments <- decodeUtf8 <$> retryIndefinite 10 (khal params |> Shh.captureTrim)
    pure $
      Text.splitOn "@=@" appointments
        & mapMaybe
          ( Text.splitOn "@@@"
              >>> fmap cleanString
              >>> \case
                [start_date, start_time, end, title, description, location, calendar'] ->
                  Just $
                    MkAppointment
                      { start_time
                      , start_date = fromMaybe start_date $ Text.stripPrefix tdy start_date
                      , end = fromMaybe end $ Text.stripPrefix tdy end
                      , title
                      , description
                      , location
                      , calendar = calendar'
                      }
                _ -> Nothing
          )

cleanString :: Text -> Text
cleanString = Text.replace "\"" "" . Text.intercalate "\\n" . Text.lines . Text.strip
