module StatusScript.Modules.Player (playerModule) where

import Control.Exception qualified as Exception
import Data.Aeson qualified as Aeson
import Data.List qualified as List
import Data.String.Interpolate (i)
import Data.Text qualified as Text
import GHC.Generics (Generically (..))
import Reflex (throttle)
import Reflex qualified as R
import Reflex.Host.Headless qualified as R
import Relude hiding (catMaybes, filter, mapMaybe)
import Shh ((|>))
import Shh qualified
import StatusScript.CommandUtil
import StatusScript.CommandUtil qualified as CommandUtil
import StatusScript.Env (Env (..))
import StatusScript.ReflexUtil
import Witherable (Filterable (..))

Shh.load Shh.Absolute ["playerctl"]

missingExecutables :: IO [FilePath]
playerCTLFormat :: String
playerCTLFormat = [i|{{playerName}}@@@{{status}}@@@{{title}} | {{album}} | {{artist}}|]

playerModule :: R.MonadHeadlessApp t m => Env -> m (R.Event t [PlayerState])
playerModule = \env -> do
  let home = env.homeDir
  CommandUtil.reportMissing missingExecutables
  player_event <- throttle 0.2 =<< processLines env (playerctl "metadata" "-F" "-f" playerCTLFormat)
  fmap catMaybes . performEventThreaded env player_event $ \_ -> do
    mpd_host <-
      [i|#{home}/.config/mpDris2/mpDris2.conf|]
        & ( readFileBS
              >>> Exception.try @Exception.IOException
              >>> fmap (fromRight "")
              >>> fmap decodeUtf8
              >>> fmap lines
              >>> fmap (mapMaybe (Text.stripPrefix "host = "))
              >>> fmap (find (/= "::"))
              >>> fmap (fmap (" " <>))
              >>> fmap (fromMaybe "")
          )
    retryTimeout 5 15 (playerctl "metadata" "-a" "-f" playerCTLFormat |> Shh.captureTrim)
      <&> fmap \player_states ->
        player_states
          & ( decodeUtf8
                >>> Text.lines
                >>> fmap (Text.splitOn "@@@")
                >>> mapMaybe
                  ( \case
                      [name, status, title] ->
                        Just $
                          MkPlayerState
                            { name = if name == "mpd" then name <> mpd_host else name
                            , title = cleanTitle title
                            , status = status
                            , icon = case status of
                                "Playing" -> toEnum 0xf040a -- nf-md-player
                                "Paused" -> toEnum 0xf03e4 -- nf-md-pause
                                "Stopped" -> toEnum 0xf04db -- nf-md-stop
                                _ -> '?'
                            }
                      _ -> Nothing
                  )
            )

cleanList :: [Text]
cleanList =
  [ "\""
  , "("
  , ")"
  , "["
  , "]"
  , "Music From The Netflix Original Series"
  , "Soundtrack from the Netflix Original Series"
  , "Amazon Original Series Soundtrack"
  , "Original Motion Picture Soundtrack"
  , "Original Television Soundtrack"
  , "Original Series Soundtrack"
  , "The Original Game Soundtrack"
  , "Original Game Soundtrack"
  , "The Original Soundtrack"
  , "Original Soundtrack"
  , "Soundtrack"
  , "OST"
  ]

cleanTitle :: Text -> Text
cleanTitle =
  Text.intercalate " | "
    . List.nub
    . filter (not . Text.null)
    . fmap Text.strip
    . Text.splitOn "|"
    . Text.replace " - " "|"
    . Text.unwords
    . filter (not . Text.null)
    . Text.splitOn " "
    . Text.replace "Season " "S"
    . foldl' (.) id (map (`Text.replace` "") cleanList)

data PlayerState = MkPlayerState
  { name :: Text
  , status :: Text
  , title :: Text
  , icon :: Char
  }
  deriving stock Generic
  deriving Aeson.ToJSON via (Generically PlayerState)
  deriving Aeson.FromJSON via (Generically PlayerState)
