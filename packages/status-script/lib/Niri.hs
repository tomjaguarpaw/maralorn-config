{-# LANGUAGE UndecidableInstances #-}

module Niri
  ( -- * Types
    Workspace (..)
  , Window (..)
  , KeyboardLayouts (..)
  , Event (..)
  )
where

import Data.Aeson (FromJSON (..), Options (..), defaultOptions, genericParseJSON, withObject, (.:))
import Data.Aeson.Types (GFromJSON, Zero, camelTo2)
import GHC.Generics (Rep)
import Relude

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
  { keyboardNames :: [Text]
  -- ^ @keyboard_names@
  , keyboardCurrentIdx :: Word8
  -- ^ @keyboard_current_idx@
  }
  deriving stock (Eq, Show, Generic)
  deriving FromJSON via (SnakeCaseJSON KeyboardLayouts)

-- | Event (custom JSON handling)
data Event
  = -- | @workspaces@
    WorkspacesChanged {workspaces :: [Workspace]}
  | -- | @id@, @urgent@
    WorkspaceUrgencyChanged {id :: Word64, urgent :: Bool}
  | -- | @id@, @focused@
    WorkspaceActivated {id :: Word64, focused :: Bool}
  | -- | @workspace_id@, @active_window_id@
    WorkspaceActiveWindowChanged {workspaceId :: Word64, activeWindowId :: Maybe Word64}
  | -- | @windows@
    WindowsChanged {windows :: [Window]}
  | -- | @window@
    WindowOpenedOrChanged {window :: Window}
  | -- | @id@
    WindowClosed {id :: Word64}
  | -- | @id@
    WindowFocusChanged {focusWindowId :: Maybe Word64}
  | -- | @id@, @urgent@
    WindowUrgencyChanged {id :: Word64, urgent :: Bool}
  | -- | @keyboard_layouts@
    KeyboardLayoutsChanged {keyboardLayouts :: KeyboardLayouts}
  | -- | @idx@
    KeyboardLayoutSwitched {idx :: Word8}
  | -- | @is_open@
    OverviewOpenedOrClosed {isOpen :: Bool}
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
