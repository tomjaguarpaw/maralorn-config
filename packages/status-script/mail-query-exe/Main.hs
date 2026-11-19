-- | Prints the notmuch query for the unread mail threads the current work mode shows, or an empty
--   line if there are none.
module Main (main) where

import Relude
import StatusScript.Mode (WorkMode (..), workModeNow)
import StatusScript.Modules.Mail (unreadQuery)

main ∷ IO ()
main = putTextLn =<< unreadQuery . fromMaybe Available =<< workModeNow
