{-# LANGUAGE UndecidableInstances #-}

module Niri
  ( -- * Types
    Workspace (..)
  , Window (..)
  , KeyboardLayouts (..)
  , Event (..)
  , NiriState (..)

    -- * Socket functions
  , niriEvents
  , initialNiriState
  , updateNiriState
  )
where

import Control.Monad.Extra (untilJustM)
import Data.Aeson (FromJSON (..), Options (..), defaultOptions, genericParseJSON, withObject, (.:))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types (GFromJSON, Zero, camelTo2)
import Data.ByteString qualified as ByteString
import GHC.Generics (Rep)
import Network.Socket qualified as Network
import Network.Socket.ByteString qualified as Network
import Optics
import Relude
import StatusScript.CommandUtil (loadSystemdEnv)
import System.Environment (getEnv)
import System.IO (hPutStrLn)

-- JSON parsing options: converts field names to snake_case
snakeCaseOptions :: Options
snakeCaseOptions =
  defaultOptions
    { fieldLabelModifier = camelTo2 '_'
    , omitNothingFields = True
    }

newtype SnakeCaseJSON a = SnakeCaseJSON a

instance (Generic a, GFromJSON Zero (Rep a)) => FromJSON (SnakeCaseJSON a) where
  parseJSON = fmap SnakeCaseJSON . genericParseJSON snakeCaseOptions

-- | Workspace
data Workspace = Workspace
  { id :: Word64
  -- ^ @id@
  , idx :: Word8
  -- ^ @idx@
  , name :: Maybe Text
  -- ^ @name@
  , output :: Maybe Text
  -- ^ @output@
  , isUrgent :: Bool
  -- ^ @is_urgent@
  , isActive :: Bool
  -- ^ @is_active@
  , isFocused :: Bool
  -- ^ @is_focused@
  , activeWindowId :: Maybe Word64
  -- ^ @active_window_id@
  }
  deriving stock (Eq, Show, Generic)
  deriving FromJSON via (SnakeCaseJSON Workspace)

-- | Window
data Window = Window
  { id :: Word64
  -- ^ @id@
  , title :: Maybe Text
  -- ^ @title@
  , appId :: Maybe Text
  -- ^ @app_id@
  , pid :: Maybe Int32
  -- ^ @pid@
  , workspaceId :: Maybe Word64
  -- ^ @workspace_id@
  , isFocused :: Bool
  -- ^ @is_focused@
  , isFloating :: Bool
  -- ^ @is_floating@
  , isUrgent :: Bool
  -- ^ @is_urgent@
  }
  deriving stock (Eq, Show, Generic)
  deriving FromJSON via (SnakeCaseJSON Window)

-- | KeyboardLayouts
data KeyboardLayouts = KeyboardLayouts
  { names :: [Text]
  -- ^ @names@
  , currentIdx :: Word8
  -- ^ @current_idx@
  }
  deriving stock (Eq, Show, Generic)
  deriving FromJSON via (SnakeCaseJSON KeyboardLayouts)

-- | Event (custom JSON handling)
data Event
  = -- | The workspace configuration has changed.
    --
    -- The new workspace configuration completely replaces the previous configuration.
    -- If any workspaces are missing from here, then they were deleted.
    WorkspacesChanged {workspaces :: [Workspace]}
  | -- | The workspace urgency changed.
    WorkspaceUrgencyChanged
      { id :: Word64
      -- ^ Id of the workspace
      , urgent :: Bool
      -- ^ Whether this workspace has an urgent window
      }
  | -- | A workspace was activated on an output.
    --
    -- This doesn't always mean the workspace became focused, just that it's now
    -- the active workspace on its output. All other workspaces on the same output become inactive.
    WorkspaceActivated
      { id :: Word64
      -- ^ Id of the newly active workspace
      , focused :: Bool
      -- ^ Whether this workspace also became focused.
      -- If true, this is now the single focused workspace.
      -- All other workspaces are no longer focused, but they may remain active on their respective outputs.
      }
  | -- | An active window changed on a workspace.
    WorkspaceActiveWindowChanged
      { workspaceId :: Word64
      -- ^ Id of the workspace on which the active window changed
      , activeWindowId :: Maybe Word64
      -- ^ Id of the new active window, if any
      }
  | -- | The window configuration has changed.
    --
    -- The new window configuration completely replaces the previous configuration.
    -- If any windows are missing from here, then they were closed.
    WindowsChanged {windows :: [Window]}
  | -- | A new toplevel window was opened, or an existing toplevel window changed.
    --
    -- If the window is focused, all other windows are no longer focused.
    WindowOpenedOrChanged {window :: Window}
  | -- | A toplevel window was closed.
    WindowClosed
      { id :: Word64
      -- ^ Id of the removed window
      }
  | -- | Window focus changed. All other windows are no longer focused.
    WindowFocusChanged
      { focusWindowId :: Maybe Word64
      -- ^ Id of the newly focused window, or None if no window is now focused
      }
  | -- | Window urgency changed.
    WindowUrgencyChanged
      { id :: Word64
      -- ^ Id of the window
      , urgent :: Bool
      -- ^ The new urgency state of the window
      }
  | -- | The configured keyboard layouts have changed.
    KeyboardLayoutsChanged {keyboardLayouts :: KeyboardLayouts}
  | -- | The keyboard layout switched.
    KeyboardLayoutSwitched
      { idx :: Word8
      -- ^ Index of the newly active layout
      }
  | -- | The overview was opened or closed.
    OverviewOpenedOrClosed
      { isOpen :: Bool
      -- ^ The new state of the overview
      }
  deriving (Eq, Show, Generic)

instance FromJSON Event where
  parseJSON = withObject "Event" $ \o ->
    let
      tryParse name parser = do
        v <- o .: name
        parser v
     in
      asum
        [ tryParse "WorkspacesChanged" $ \v -> WorkspacesChanged <$> v .: "workspaces"
        , tryParse "WorkspaceUrgencyChanged" $ \v -> WorkspaceUrgencyChanged <$> v .: "id" <*> v .: "urgent"
        , tryParse "WorkspaceActivated" $ \v -> WorkspaceActivated <$> v .: "id" <*> v .: "focused"
        , tryParse "WorkspaceActiveWindowChanged" $ \v -> WorkspaceActiveWindowChanged <$> v .: "workspace_id" <*> v .: "active_window_id"
        , tryParse "WindowsChanged" $ \v -> WindowsChanged <$> v .: "windows"
        , tryParse "WindowOpenedOrChanged" $ \v -> WindowOpenedOrChanged <$> v .: "window"
        , tryParse "WindowClosed" $ \v -> WindowClosed <$> v .: "id"
        , tryParse "WindowFocusChanged" $ \v -> WindowFocusChanged <$> v .: "id"
        , tryParse "WindowUrgencyChanged" $ \v -> WindowUrgencyChanged <$> v .: "id" <*> v .: "urgent"
        , tryParse "KeyboardLayoutsChanged" $ \v -> KeyboardLayoutsChanged <$> v .: "keyboard_layouts"
        , tryParse "KeyboardLayoutSwitched" $ \v -> KeyboardLayoutSwitched <$> v .: "idx"
        , tryParse "OverviewOpenedOrClosed" $ \v -> OverviewOpenedOrClosed <$> v .: "is_open"
        ]

-- TODO: Refactor this to use three streams. One for the buffer, one for the lines and one for the events
niriEvents :: MonadIO m => (Event -> m ()) -> m ()
niriEvents callback = do
  socket <- liftIO $ Network.socket Network.AF_UNIX Network.Stream Network.defaultProtocol
  liftIO $ loadSystemdEnv socketEnvVar
  socket_name <- liftIO $ getEnv (toString socketEnvVar)
  liftIO $ Network.connect socket (Network.SockAddrUnix socket_name)
  buffer <- liftIO $ newIORef ByteString.empty

  liftIO $ Network.sendAll socket "\"EventStream\"\n"
  untilJustM do
    chunk <- liftIO $ Network.recv socket 4096
    if ByteString.null chunk
      then pure $ Just () -- Connection closed
      else do
        -- Append new chunk to existing buffer
        currentBuffer <- liftIO $ readIORef buffer
        let newBuffer = currentBuffer <> chunk
        -- Split buffer into lines
        let (jsonLines, remainingBuffer) = splitLines newBuffer
        -- Update buffer with remaining data
        liftIO $ writeIORef buffer remainingBuffer
        -- Process each complete line
        forM_ (jsonLines <&> Aeson.eitherDecodeStrict) $ \case
          Right event -> callback event
          Left errorMsg -> liftIO $ hPutStrLn stderr $ "Error parsing Niri message: " <> errorMsg
        pure Nothing
 where
  socketEnvVar = "NIRI_SOCKET" :: Text

  -- Split ByteString into complete lines and remaining buffer
  splitLines :: ByteString -> ([ByteString], ByteString)
  splitLines bs =
    let (line, rest) = ByteString.break (== 10) bs -- 10 is ASCII for '\n'
     in if ByteString.null rest
          then ([], bs) -- No complete line found
          else
            let (nextLines, remaining) = splitLines (ByteString.drop 1 rest)
             in (line : nextLines, remaining)

data NiriState = NiriState
  { workspaces :: [Workspace]
  , windows :: [Window]
  , keyboardLayouts :: KeyboardLayouts
  , overviewOpen :: Bool
  }
  deriving stock (Eq, Show, Generic)

initialNiriState :: NiriState
initialNiriState =
  NiriState
    { workspaces = []
    , windows = []
    , keyboardLayouts =
        KeyboardLayouts
          { names = []
          , currentIdx = 0
          }
    , overviewOpen = False
    }

updateNiriState :: Event -> NiriState -> NiriState
updateNiriState = \case
  WorkspacesChanged newWorkspaces -> #workspaces .~ newWorkspaces
  WorkspaceUrgencyChanged workspaceId urgent -> #workspaces % traversed %~ update_workspace_urgency
   where
    update_workspace_urgency ws
      | ws.id == workspaceId = ws & #isUrgent .~ urgent
      | otherwise = ws
  WorkspaceActivated workspaceId focused -> \st ->
    let activatedOutput = headOf (#workspaces % traversed % filtered (\ws -> ws ^. #id == workspaceId) % #output % _Just) st
        update_workspace_focus ws
          | ws.id == workspaceId = ws & #isActive .~ True & #isFocused .~ focused
          | Just outputName <- ws.output
          , Just activatedOutputName <- activatedOutput
          , outputName == activatedOutputName =
              ws & #isActive .~ False & #isFocused .~ False
          | focused = ws & #isFocused .~ False
          | otherwise = ws
     in st & #workspaces % traversed %~ update_workspace_focus
  WorkspaceActiveWindowChanged workspaceId activeWindowId -> #workspaces % traversed %~ update_workspace_active_window
   where
    update_workspace_active_window ws
      | ws.id == workspaceId = ws & #activeWindowId .~ activeWindowId
      | otherwise = ws
  WindowsChanged newWindows -> #windows .~ newWindows
  WindowOpenedOrChanged window -> #windows %~ update_windows
   where
    update_windows ws =
      let windowExists = any (\w -> w.id == window.id) ws
       in if windowExists then map (\w -> if w.id == window.id then window else w) ws else window : ws
  WindowClosed windowId -> #windows %~ filter (\w -> w.id /= windowId)
  WindowFocusChanged focusWindowId -> #windows % traversed %~ update_window_focus
   where
    update_window_focus w = w & #isFocused .~ (Just w.id == focusWindowId)
  WindowUrgencyChanged windowId urgent -> #windows % traversed %~ update_window_urgency
   where
    update_window_urgency w
      | w.id == windowId = w & #isUrgent .~ urgent
      | otherwise = w
  KeyboardLayoutsChanged layouts -> #keyboardLayouts .~ layouts
  KeyboardLayoutSwitched idx -> #keyboardLayouts % #currentIdx .~ idx
  OverviewOpenedOrClosed isOpen -> #overviewOpen .~ isOpen
