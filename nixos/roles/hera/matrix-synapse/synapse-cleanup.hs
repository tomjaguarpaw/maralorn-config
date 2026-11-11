{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE ExtendedDefaultRules #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PartialTypeSignatures #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# OPTIONS_GHC -Werror -Wall -Wno-missing-signatures -Wno-type-defaults -Wno-orphans #-}

import Control.Concurrent (threadDelay)
import Data.Aeson (FromJSON, decode)
import Data.String.Interpolate (i)
import Data.Time (UTCTime, addUTCTime, getCurrentTime, nominalDay)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Database.PostgreSQL.Simple as PSQL
  ( Connection
  , Only (Only, fromOnly)
  , connectPostgreSQL
  , query
  , query_
  )
import Network.HTTP
  ( Header (Header)
  , HeaderName (HdrAuthorization)
  , RequestMethod (DELETE)
  , Request_String
  , Response (rspBody)
  , getRequest
  , insertHeaders
  , postRequestWithBody
  , rqMethod
  , simpleHTTP
  )
import Relude
import Say (say, sayErr)

newtype PurgeResult = PurgeResult {purge_id :: Text}
  deriving stock Generic
  deriving anyclass FromJSON

newtype DeleteResult = DeleteResult {delete_id :: Text}
  deriving stock Generic
  deriving anyclass FromJSON

newtype Status = Status {status :: Text}
  deriving stock Generic
  deriving anyclass FromJSON

adminUrl = "http://localhost:8008/_synapse/admin" :: Text

apiUrl = [i|#{adminUrl}/v1|] :: Text

apiUrlV2 = [i|#{adminUrl}/v2|] :: Text

daysOld = 30

lastMessages = 500

minUsersToPurgeRoom = 5

contentType = "application/json"

giveToken :: Text -> Request_String -> Request_String
giveToken token = insertHeaders [Header HdrAuthorization [i|Bearer #{token}|]]

getToken :: PSQL.Connection -> IO Text
getToken conn = extractFromList <$> query_ conn queryString
 where
  extractFromList = fromMaybe (error "No admin token in database") . viaNonEmpty head . fmap fromOnly
  queryString = "SELECT token FROM access_tokens JOIN users ON user_id=name WHERE admin=1 ORDER BY id DESC LIMIT 1"

waitForTask :: Text -> String -> IO ()
waitForTask token statusUrl = do
  result <- go 1
  say [i|Task result: #{result}|]
 where
  handleResponse timeout =
    either
      (\e -> pure [i|task failed with error: #{e}|])
      ( \resp -> do
          let res = maybe [i|couldn‘t parse task response #{rspBody resp}|] status (decode . encodeUtf8 . rspBody $ resp)
          if res `elem` ["scheduled", "active"] then go (min (timeout * 2) 60) else pure res
      )
  go timeout = do
    say [i|task #{statusUrl} is going on waiting #{timeout} seconds|]
    threadDelay (timeout * 1000000)
    handleResponse timeout =<< (simpleHTTP . giveToken token . getRequest) statusUrl

queryLastKeptEvent :: PSQL.Connection -> Text -> IO (Maybe (Text, UTCTime))
queryLastKeptEvent conn roomId =
  let process = fmap (second (posixSecondsToUTCTime . (/ 1000) . realToFrac)) . viaNonEmpty head . mapMaybe sequence
      queryString =
        "SELECT event_id, received_ts from events WHERE type='m.room.message' AND room_id =? ORDER BY received_ts DESC LIMIT 1 offset ?"
   in process <$> query conn queryString (roomId, lastMessages - 1)

purgeUpToEvent :: Text -> Text -> UTCTime -> (Text, UTCTime) -> IO ()
purgeUpToEvent token roomId upToTime (eventName, eventTime) =
  handleResponse =<< simpleHTTP . giveToken token . postRequestWithBody url contentType =<< getBody
 where
  upToTimeStamp = floor . (* 1000) . utcTimeToPOSIXSeconds $ upToTime
  timeOutBody = [i|{"delete_local_events":"true", "purge_up_to_ts":#{upToTimeStamp}}|]
  url = [i|#{apiUrl}/purge_history/#{roomId}|]
  getBody =
    if eventTime < upToTime
      then do
        say [i|Deleting up to #{eventName} in #{roomId}.|]
        pure [i|{"delete_local_events":"true", "purge_up_to_event_id":"#{eventName}"}|]
      else do
        say [i|Deleting up to last #{daysOld} days in #{roomId}.|]
        pure timeOutBody
  handleResponse =
    either
      (\e -> sayErr [i|Could not get purge status in #{roomId}. Error: #{e}|])
      ( \resp ->
          maybe
            (sayErr [i|Could not parse purge result: #{rspBody resp}|])
            ( \(purge_id -> purgeResult) ->
                say [i|Purging with id #{purgeResult} for room #{roomId}.|]
                  >> waitForTask token [i|#{apiUrl}/purge_history_status/#{purgeResult}|]
            )
            (decode . encodeUtf8 . rspBody $ resp)
      )

purgeRoom :: Text -> Text -> IO ()
purgeRoom token roomID = do
  say [i|Deleting #{roomID}...|]
  handleResponse
    =<< (simpleHTTP . giveToken token . \x -> x{rqMethod = DELETE}) (postRequestWithBody url contentType "{}")
 where
  url = [i|#{apiUrlV2}/rooms/#{roomID}|]
  handleResponse =
    either
      (\e -> sayErr [i|Could not delete room #{roomID}. Error #{e}|])
      ( \resp ->
          maybe
            (sayErr [i|Could not parse delete response: #{rspBody resp}|])
            (\(delete_id -> deleteId) -> waitForTask token [i|#{apiUrlV2}/rooms/delete_status/#{deleteId}|])
            (decode . encodeUtf8 . rspBody $ resp)
      )

processRoom :: Text -> PSQL.Connection -> UTCTime -> Text -> IO ()
processRoom token conn upToTime roomId =
  whenJustM (queryLastKeptEvent conn roomId) (purgeUpToEvent token roomId upToTime)

locallyUnjoinedRoomsQuery =
  "SELECT r.room_id FROM rooms AS r LEFT JOIN (SELECT room_id FROM local_current_membership WHERE membership = 'join' GROUP BY room_id) AS l ON l.room_id = r.room_id WHERE l.room_id IS NULL"

largeRoomsQuery =
  "SELECT q.room_id FROM (select count(*) as numberofusers, room_id FROM current_state_events WHERE type ='m.room.member' AND membership = 'join' GROUP BY room_id) AS q LEFT JOIN room_aliases a ON q.room_id=a.room_id WHERE q.numberofusers > ? ORDER BY numberofusers desc"

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering

  upToTime <- addUTCTime ((-1) * realToFrac daysOld * nominalDay) <$> getCurrentTime

  conn <- connectPostgreSQL "dbname='matrix-synapse'"
  token <- getToken conn

  -- Get rooms without locally member and purge them
  say "Purging obsolete rooms ..."
  obsoleteRoomIds <- fromOnly @Text <<$>> query conn locallyUnjoinedRoomsQuery ()
  mapM_ (purgeRoom token) obsoleteRoomIds

  -- Only keep max(last 30 days, 500 events) of history in large rooms
  say "Purging history of large rooms ..."
  largeRoomIds <- fromOnly @Text <<$>> query conn largeRoomsQuery (Only minUsersToPurgeRoom)
  mapM_ (processRoom token conn upToTime) largeRoomIds
  say "Finished"
