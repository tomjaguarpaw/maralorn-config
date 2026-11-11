module StatusScript.AppIcon (appIcons) where

import Control.Monad.Extra (findM)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import Reflex (Dynamic)
import Reflex.Host.Headless (MonadHeadlessApp)
import Relude
import StatusScript.Env (Env)
import StatusScript.ReflexUtil (performDynThreaded)
import System.Directory
  ( XdgDirectory (XdgData)
  , XdgDirectoryList (XdgDataDirs)
  , doesDirectoryExist
  , doesFileExist
  , getXdgDirectory
  , getXdgDirectoryList
  , listDirectory
  )
import System.FilePath (isAbsolute, takeExtension, (</>))

-- | Icon file per app id; each app id is resolved once per process lifetime.
appIcons ∷ MonadHeadlessApp t m ⇒ Env → Dynamic t (Set Text) → m (Dynamic t (Map Text FilePath))
appIcons env appIds = do
  cache ← newIORef mempty
  performDynThreaded env appIds mempty \ids → do
    known ← readIORef cache
    new ← Map.fromList <$> forM (toList (Set.difference ids (Map.keysSet known))) \appId → (appId,) <$> resolveAppIcon appId
    let resolved = known <> new
    writeIORef cache resolved
    pure (Map.mapMaybe id (Map.restrictKeys resolved ids))

resolveAppIcon ∷ Text → IO (Maybe FilePath)
resolveAppIcon appId = do
  dirs ← dataDirs
  entry ← desktopEntryFor dirs appId
  maybe (pure Nothing) (iconFile dirs) (Map.lookup "Icon" =<< entry)

dataDirs ∷ IO [FilePath]
dataDirs = (:) <$> getXdgDirectory XdgData "" <*> getXdgDirectoryList XdgDataDirs

desktopEntryFor ∷ [FilePath] → Text → IO (Maybe (Map Text Text))
desktopEntryFor dirs appId =
  findM
    doesFileExist
    [dir </> "applications" </> toString name <> ".desktop" | name ← ordNub [appId, Text.toLower appId], dir ← dirs]
    >>= \case
      Just file → Just . desktopEntryKeys . decodeUtf8 <$> readFileBS file
      Nothing → find matchesWmClass <$> allDesktopEntries dirs
 where
  matchesWmClass entry = (Text.toLower <$> Map.lookup "StartupWMClass" entry) == Just (Text.toLower appId)

allDesktopEntries ∷ [FilePath] → IO [Map Text Text]
allDesktopEntries dirs =
  concat <$> forM dirs \dir → do
    let appDir = dir </> "applications"
    exists ← doesDirectoryExist appDir
    files ←
      if exists
        then filterM doesFileExist . fmap (appDir </>) . filter ((== ".desktop") . takeExtension) =<< listDirectory appDir
        else pure []
    forM files (fmap (desktopEntryKeys . decodeUtf8) . readFileBS)

desktopEntryKeys ∷ Text → Map Text Text
desktopEntryKeys =
  Map.fromList
    . mapMaybe keyValue
    . takeWhile (not . Text.isPrefixOf "[")
    . drop 1
    . dropWhile (/= "[Desktop Entry]")
    . lines
 where
  keyValue line = case Text.breakOn "=" line of
    (key, rest) → (Text.strip key,) . Text.strip <$> Text.stripPrefix "=" rest

iconFile ∷ [FilePath] → Text → IO (Maybe FilePath)
iconFile dirs icon
  | isAbsolute name = bool Nothing (Just name) <$> doesFileExist name
  | otherwise = findM doesFileExist (themed <> pixmaps)
 where
  name = toString icon
  themed = [dir </> "icons" </> "hicolor" </> size </> "apps" </> name <> ext | (size, ext) ← sizes, dir ← dirs]
  pixmaps = [dir </> "pixmaps" </> name <> ext | ext ← [".svg", ".png"], dir ← dirs]
  sizes = ("scalable", ".svg") : [(s <> "x" <> s, ".png") | s ← ["48", "32", "64", "128", "256"]]
