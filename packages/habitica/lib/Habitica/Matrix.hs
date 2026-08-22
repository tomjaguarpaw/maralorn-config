module Habitica.Matrix
  ( Session
  , openSession
  , MessageText
  , MatrixFailure (..)
  , sendMessage
  , sendMessageLogging
  , escaped
  , literal
  , intercalateMsgPlain
  )
where

import Control.Exception (Handler (..), catches, throwIO)
import Data.String.Interpolate (i)
import Data.Text qualified as Text
import Network.HTTP.Client qualified as HTTP
import Network.Matrix.Client qualified as Matrix
import Relude
import System.Random qualified as Random

-- | An authenticated connection to a homeserver.
newtype Session = MkSession Matrix.ClientSession

-- | A message in both the plain text and the HTML representation Matrix wants.
type MessageText = (Text, Text)

-- | Raised when the homeserver rejects a request.
newtype MatrixFailure = MkMatrixFailure Text
  deriving stock Show
  deriving anyclass Exception

-- | Prepare to post as the owner of the access token, without contacting the server yet.
openSession ∷ Text → Text → IO Session
openSession server token = MkSession <$> Matrix.createSession server (Matrix.MatrixToken token)

{- | Post a notice to a room and echo it to the log. Throws 'MatrixFailure' or
@HttpException@, so a one-shot job fails visibly rather than going quiet.
-}
sendMessage ∷ Session → Text → MessageText → IO ()
sendMessage (MkSession session) room (text, html) = do
  putTextLn text
  txnId ← Matrix.TxnID . show <$> Random.randomRIO (1000000 ∷ Int, 9999999 ∷ Int)
  void $
    unwrapMatrixError $
      Matrix.sendMessage
        session
        (Matrix.RoomID room)
        ( Matrix.EventRoomMessage $
            Matrix.RoomMessageText $
              Matrix.MessageText text Matrix.NoticeType (Just "org.matrix.custom.html") (Just html)
        )
        txnId

-- | Like 'sendMessage', but only logs failures, for a service that has to stay up.
sendMessageLogging ∷ Session → Text → MessageText → IO ()
sendMessageLogging session room message =
  sendMessage session room message
    `catches` [ Handler \(MkMatrixFailure problem) → putTextLn [i|Matrix refused the message: #{problem}|]
              , Handler \(problem ∷ HTTP.HttpException) → putTextLn [i|Could not reach Matrix: #{problem}|]
              ]

unwrapMatrixError ∷ Matrix.MatrixIO a → IO a
unwrapMatrixError action = Matrix.retry action >>= either (throwIO . MkMatrixFailure . show) pure

-- | A message with the HTML special characters of an interpolated value escaped.
escaped ∷ Text → MessageText
escaped text = (text, escapeHtml text)

-- | A message taken verbatim into both representations.
literal ∷ Text → MessageText
literal text = (text, text)

-- | Join messages with one separator that needs no escaping.
intercalateMsgPlain ∷ Text → [MessageText] → MessageText
intercalateMsgPlain separator messages =
  (Text.intercalate separator (fst <$> messages), Text.intercalate separator (snd <$> messages))

escapeHtml ∷ Text → Text
escapeHtml = Text.replace ">" "&gt;" . Text.replace "<" "&lt;" . Text.replace "&" "&amp;"
