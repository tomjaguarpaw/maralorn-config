{-# LANGUAGE UndecidableInstances #-}

module Niri
  ( -- * Types
    Workspace (..)
  , Window (..)
  , KeyboardLayouts (..)
  , WindowLayout (..)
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
import Data.Map.Strict qualified as Map
import GHC.Generics (Rep)
import Network.Socket qualified as Network
import Network.Socket.ByteString qualified as Network
import Optics
import Relude
import StatusScript.CommandUtil (loadSystemdEnv)
import System.Environment (getEnv)
import System.IO (hPutStrLn)

-- JSON parsing options: converts field names to snake_case
snakeCaseOptions ∷ Options
snakeCaseOptions =
  defaultOptions
    { fieldLabelModifier = camelTo2 '_'
    , omitNothingFields = True
    }

newtype SnakeCaseJSON a = SnakeCaseJSON a

instance (Generic a, GFromJSON Zero (Rep a)) ⇒ FromJSON (SnakeCaseJSON a) where
  parseJSON = fmap SnakeCaseJSON . genericParseJSON snakeCaseOptions

-- | Workspace
data Workspace = Workspace
  { id ∷ Word64
  -- ^ @id@
  , idx ∷ Word8
  -- ^ @idx@
  , name ∷ Maybe Text
  -- ^ @name@
  , output ∷ Maybe Text
  -- ^ @output@
  , isUrgent ∷ Bool
  -- ^ @is_urgent@
  , isActive ∷ Bool
  -- ^ @is_active@
  , isFocused ∷ Bool
  -- ^ @is_focused@
  , activeWindowId ∷ Maybe Word64
  -- ^ @active_window_id@
  }
  deriving stock (Eq, Show, Generic)
  deriving FromJSON via (SnakeCaseJSON Workspace)

-- | Window
data Window = Window
  { id ∷ Word64
  -- ^ @id@
  , title ∷ Maybe Text
  -- ^ @title@
  , appId ∷ Maybe Text
  -- ^ @app_id@
  , pid ∷ Maybe Int32
  -- ^ @pid@
  , workspaceId ∷ Maybe Word64
  -- ^ @workspace_id@
  , isFocused ∷ Bool
  -- ^ @is_focused@
  , isFloating ∷ Bool
  -- ^ @is_floating@
  , isUrgent ∷ Bool
  -- ^ @is_urgent@
  , layout ∷ WindowLayout
  -- ^ @layout@
  }
  deriving stock (Eq, Show, Generic)
  deriving FromJSON via (SnakeCaseJSON Window)

-- | KeyboardLayouts
data KeyboardLayouts = KeyboardLayouts
  { names ∷ [Text]
  -- ^ @names@
  , currentIdx ∷ Word8
  -- ^ @current_idx@
  }
  deriving stock (Eq, Show, Generic)
  deriving FromJSON via (SnakeCaseJSON KeyboardLayouts)

-- | Position- and size-related properties of a Window.
--
-- Optional properties will be unset for some windows, do not rely on them being present.
-- Whether some optional properties are present or absent for certain window types may
-- change across niri releases.
--
-- All sizes and positions are in logical pixels unless stated otherwise. Logical sizes
-- may be fractional. For example, at 1.25 monitor scale, a 2-physical-pixel-wide window
-- border is 1.6 logical pixels wide.
--
-- This struct contains positions and sizes both for full tiles ('tileSize', 'tilePosInWorkspaceView')
-- and the window geometry ('windowSize', 'windowOffsetInTile'). For visual displays, use the
-- tile properties, as they correspond to what the user visually considers "window". The window
-- properties on the other hand are mainly useful when you need to know the underlying Wayland
-- window sizes, e.g. for application debugging.
data WindowLayout = WindowLayout
  { posInScrollingLayout ∷ Maybe (Word, Word)
  -- ^ Location of a tiled window within a workspace: (column index, tile index in column).
  --
  --   The indices are 1-based, i.e. the leftmost column is at index 1 and the topmost tile
  --   in a column is at index 1. This is consistent with Action::FocusColumn and Action::FocusWindowInColumn.
  --
  --   @pos_in_scrolling_layout@
  , tileSize ∷ (Double, Double)
  -- ^ Size of the tile this window is in, including decorations like borders.
  --
  --   @tile_size@
  , windowSize ∷ (Int32, Int32)
  -- ^ Size of the window's visual geometry itself.
  --
  --   Does not include niri decorations like borders.
  --
  --   Currently, Wayland toplevel windows can only be integer-sized in logical pixels,
  --   even though it doesn't necessarily align to physical pixels.
  --
  --   @window_size@
  , tilePosInWorkspaceView ∷ Maybe (Double, Double)
  -- ^ Tile position within the current view of the workspace.
  --
  --   This is the same "workspace view" as in gradients' relative-to in the niri config.
  --
  --   @tile_pos_in_workspace_view@
  , windowOffsetInTile ∷ (Double, Double)
  -- ^ Location of the window's visual geometry within its tile.
  --
  --   This includes things like border sizes. For fullscreened fixed-size windows this
  --   includes the distance from the corner of the black backdrop to the corner of the
  --   (centered) window contents.
  --
  --   @window_offset_in_tile@
  }
  deriving stock (Eq, Show, Generic)
  deriving FromJSON via (SnakeCaseJSON WindowLayout)

-- | Event (custom JSON handling)
data Event
  = -- | The workspace configuration has changed.
    --
    --     The new workspace configuration completely replaces the previous configuration.
    --     If any workspaces are missing from here, then they were deleted.
    WorkspacesChanged {workspaces ∷ [Workspace]}
  | -- | The workspace urgency changed.
    WorkspaceUrgencyChanged
      { id ∷ Word64
      -- ^ Id of the workspace
      , urgent ∷ Bool
      -- ^ Whether this workspace has an urgent window
      }
  | -- | A workspace was activated on an output.
    --
    --     This doesn't always mean the workspace became focused, just that it's now
    --     the active workspace on its output. All other workspaces on the same output become inactive.
    WorkspaceActivated
      { id ∷ Word64
      -- ^ Id of the newly active workspace
      , focused ∷ Bool
      -- ^ Whether this workspace also became focused.
      --       If true, this is now the single focused workspace.
      --       All other workspaces are no longer focused, but they may remain active on their respective outputs.
      }
  | -- | An active window changed on a workspace.
    WorkspaceActiveWindowChanged
      { workspaceId ∷ Word64
      -- ^ Id of the workspace on which the active window changed
      , activeWindowId ∷ Maybe Word64
      -- ^ Id of the new active window, if any
      }
  | -- | The window configuration has changed.
    --
    --     The new window configuration completely replaces the previous configuration.
    --     If any windows are missing from here, then they were closed.
    WindowsChanged {windows ∷ [Window]}
  | -- | A new toplevel window was opened, or an existing toplevel window changed.
    --
    --     If the window is focused, all other windows are no longer focused.
    WindowOpenedOrChanged {window ∷ Window}
  | -- | A toplevel window was closed.
    WindowClosed
      { id ∷ Word64
      -- ^ Id of the removed window
      }
  | -- | Window focus changed. All other windows are no longer focused.
    WindowFocusChanged
      { focusWindowId ∷ Maybe Word64
      -- ^ Id of the newly focused window, or None if no window is now focused
      }
  | -- | Window urgency changed.
    WindowUrgencyChanged
      { id ∷ Word64
      -- ^ Id of the window
      , urgent ∷ Bool
      -- ^ The new urgency state of the window
      }
  | -- | The layout of one or more windows has changed.
    WindowLayoutsChanged
      { changes ∷ [(Word64, WindowLayout)]
      -- ^ Pairs consisting of a window id and new layout information for the window.
      }
  | -- | The configured keyboard layouts have changed.
    KeyboardLayoutsChanged {keyboardLayouts ∷ KeyboardLayouts}
  | -- | The keyboard layout switched.
    KeyboardLayoutSwitched
      { idx ∷ Word8
      -- ^ Index of the newly active layout
      }
  | -- | The overview was opened or closed.
    OverviewOpenedOrClosed
      { isOpen ∷ Bool
      -- ^ The new state of the overview
      }
  | -- | The configuration was reloaded.
    --
    --     You will always receive this event when connecting to the event stream,
    --     indicating the last config load attempt.
    ConfigLoaded
      { failed ∷ Bool
      -- ^ Whether the loading failed.
      --
      --       For example, the config file couldn't be parsed.
      }
  deriving (Eq, Show, Generic)

instance FromJSON Event where
  parseJSON = withObject "Event" $ \o →
    let
      tryParse name parser = do
        v ← o .: name
        parser v
     in
      asum
        [ tryParse "WorkspacesChanged" $ \v → WorkspacesChanged <$> v .: "workspaces"
        , tryParse "WorkspaceUrgencyChanged" $ \v → WorkspaceUrgencyChanged <$> v .: "id" <*> v .: "urgent"
        , tryParse "WorkspaceActivated" $ \v → WorkspaceActivated <$> v .: "id" <*> v .: "focused"
        , tryParse "WorkspaceActiveWindowChanged" $ \v → WorkspaceActiveWindowChanged <$> v .: "workspace_id" <*> v .: "active_window_id"
        , tryParse "WindowsChanged" $ \v → WindowsChanged <$> v .: "windows"
        , tryParse "WindowOpenedOrChanged" $ \v → WindowOpenedOrChanged <$> v .: "window"
        , tryParse "WindowClosed" $ \v → WindowClosed <$> v .: "id"
        , tryParse "WindowFocusChanged" $ \v → WindowFocusChanged <$> v .: "id"
        , tryParse "WindowUrgencyChanged" $ \v → WindowUrgencyChanged <$> v .: "id" <*> v .: "urgent"
        , tryParse "WindowLayoutsChanged" $ \v → WindowLayoutsChanged <$> v .: "changes"
        , tryParse "KeyboardLayoutsChanged" $ \v → KeyboardLayoutsChanged <$> v .: "keyboard_layouts"
        , tryParse "KeyboardLayoutSwitched" $ \v → KeyboardLayoutSwitched <$> v .: "idx"
        , tryParse "OverviewOpenedOrClosed" $ \v → OverviewOpenedOrClosed <$> v .: "is_open"
        , tryParse "ConfigLoaded" $ \v → ConfigLoaded <$> v .: "failed"
        ]

-- TODO: Refactor this to use three streams. One for the buffer, one for the lines and one for the events
niriEvents ∷ MonadIO m ⇒ (Event → m ()) → m ()
niriEvents callback = do
  socket ← liftIO $ Network.socket Network.AF_UNIX Network.Stream Network.defaultProtocol
  liftIO $ loadSystemdEnv socketEnvVar
  socket_name ← liftIO $ getEnv (toString socketEnvVar)
  liftIO $ Network.connect socket (Network.SockAddrUnix socket_name)
  buffer ← liftIO $ newIORef ByteString.empty

  liftIO $ Network.sendAll socket "\"EventStream\"\n"
  untilJustM do
    chunk ← liftIO $ Network.recv socket 4096
    if ByteString.null chunk
      then pure $ Just () -- Connection closed
      else do
        -- Append new chunk to existing buffer
        currentBuffer ← liftIO $ readIORef buffer
        let newBuffer = currentBuffer <> chunk
        -- Split buffer into lines
        let (jsonLines, remainingBuffer) = splitLines newBuffer
        -- Update buffer with remaining data
        liftIO $ writeIORef buffer remainingBuffer
        -- Process each complete line
        forM_ (jsonLines <&> Aeson.eitherDecodeStrict) $ \case
          Right event → callback event
          Left errorMsg → liftIO $ hPutStrLn stderr $ "Error parsing Niri message: " <> errorMsg
        pure Nothing
 where
  socketEnvVar = "NIRI_SOCKET" ∷ Text

  -- Split ByteString into complete lines and remaining buffer
  splitLines ∷ ByteString → ([ByteString], ByteString)
  splitLines bs =
    let (line, rest) = ByteString.break (== 10) bs -- 10 is ASCII for '\n'
     in if ByteString.null rest
          then ([], bs) -- No complete line found
          else
            let (nextLines, remaining) = splitLines (ByteString.drop 1 rest)
             in (line : nextLines, remaining)

data NiriState = NiriState
  { workspaces ∷ Map.Map Word64 Workspace
  , windows ∷ Map.Map Word64 Window
  , keyboardLayouts ∷ KeyboardLayouts
  , overviewOpen ∷ Bool
  , configLoaded ∷ Bool
  }
  deriving stock (Eq, Show, Generic)

initialNiriState ∷ NiriState
initialNiriState =
  NiriState
    { workspaces = Map.empty
    , windows = Map.empty
    , keyboardLayouts =
        KeyboardLayouts
          { names = []
          , currentIdx = 0
          }
    , overviewOpen = False
    , configLoaded = False
    }

updateNiriState ∷ Event → NiriState → NiriState
updateNiriState = \case
  WorkspacesChanged newWorkspaces → #workspaces .~ Map.fromList (fmap (\ws → (ws.id, ws)) newWorkspaces)
  WorkspaceUrgencyChanged workspaceId urgent → #workspaces % ix workspaceId % #isUrgent .~ urgent
  WorkspaceActivated workspaceId focused → \st →
    let activatedOutput = st ^? #workspaces % ix workspaceId % #output % _Just
        update_workspace_focus wsId ws
          | wsId == workspaceId = ws & #isActive .~ True & #isFocused .~ focused
          | Just outputName ← ws.output
          , Just activatedOutputName ← activatedOutput
          , outputName == activatedOutputName =
              ws & #isActive .~ False & #isFocused .~ False
          | focused = ws & #isFocused .~ False
          | otherwise = ws
     in st & #workspaces %~ Map.mapWithKey update_workspace_focus
  WorkspaceActiveWindowChanged workspaceId activeWindowId → #workspaces % ix workspaceId % #activeWindowId .~ activeWindowId
  WindowsChanged newWindows → #windows .~ Map.fromList ((\w → (w.id, w)) <$> newWindows)
  WindowOpenedOrChanged window
    | window.isFocused →
        (#windows % at window.id ?~ window) . set (#windows % itraversed % #isFocused) False
    | otherwise → #windows % at window.id ?~ window
  WindowClosed windowId → #windows % at windowId .~ Nothing
  WindowFocusChanged focusWindowId →
    iover
      (#windows % itraversed % #isFocused)
      (\windowId _ → Just windowId == focusWindowId)
  WindowUrgencyChanged windowId urgent → #windows % ix windowId % #isUrgent .~ urgent
  WindowLayoutsChanged changes →
    repeatedly
      (\(windowId, newLayout) → #windows % ix windowId % #layout .~ newLayout)
      changes
  KeyboardLayoutsChanged layouts → #keyboardLayouts .~ layouts
  KeyboardLayoutSwitched idx → #keyboardLayouts % #currentIdx .~ idx
  OverviewOpenedOrClosed isOpen → #overviewOpen .~ isOpen
  ConfigLoaded failed → #configLoaded .~ not failed

repeatedly ∷ Foldable f ⇒ (a → c → c) → f a → c → c
repeatedly = flip . foldl' . flip
