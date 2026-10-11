module Main (main) where

import Codec.Archive.Zip (unpackInto, withArchive)
import Data.Aeson (FromJSON, ToJSON, eitherDecode')
import Data.Aeson qualified as Aeson
import Data.ByteString qualified as ByteString
import Data.Char (isSpace)
import Data.String.Interpolate (i)
import Data.Text qualified as Text
import Network.Wreq (Options, defaults, foldGetWith, getWith, header, responseBody)
import Optics
import Relude
import System.Directory (createDirectory, createDirectoryIfMissing, doesPathExist, renameDirectory)
import System.FilePath (joinPath, takeDirectory, takeExtension, takeFileName, (</>))
import System.IO (withBinaryFile)
import System.IO.Temp (withTempDirectory)

-- | What to import: parsed from a web UI URL of the source server.
data Source = MkSource
  { server ∷ Text
  -- ^ Everything before the web UI route, without trailing slash; the API is below @<server>/api@.
  , selection ∷ Selection
  }

data Selection
  = -- | @/item/<id>@
    OneItem Text
  | -- | @/library/<libraryId>/search?q=<query>@: library id and the query, still percent-encoded as in the URL.
    Search Text Text

-- | The fields of @GET /api/items/<id>?expanded=1@ the import uses.
data Item = MkItem
  { id ∷ Text
  , isFile ∷ Bool
  -- ^ The item is a single file in the library root; the download endpoint then sends that file instead of a zip.
  , relPath ∷ Text
  , media ∷ Media
  }
  deriving stock Generic
  deriving anyclass FromJSON

-- | The fields of @GET /api/libraries/<id>/search@ the import uses.
data SearchResult = MkSearchResult
  { book ∷ [BookHit]
  , series ∷ [SeriesHit]
  , authors ∷ [Ref]
  }
  deriving stock Generic
  deriving anyclass FromJSON

newtype BookHit = MkBookHit {libraryItem ∷ Ref}
  deriving stock Generic
  deriving anyclass FromJSON

newtype SeriesHit = MkSeriesHit {books ∷ [Ref]}
  deriving stock Generic
  deriving anyclass FromJSON

-- | Just the id of an API object: a library item or an author.
newtype Ref = MkRef {id ∷ Text}
  deriving stock Generic
  deriving anyclass FromJSON

-- | The fields of @GET /api/authors/<id>?include=items@ the import uses.
newtype AuthorItems = MkAuthorItems {libraryItems ∷ [Ref]}
  deriving stock Generic
  deriving anyclass FromJSON

data Media = MkMedia
  { metadata ∷ BookMetadata
  , coverPath ∷ Maybe Text
  -- ^ Path on the friend's server; only its extension is used.
  , tags ∷ [Text]
  , chapters ∷ Maybe [Chapter]
  }
  deriving stock Generic
  deriving anyclass FromJSON

data BookMetadata = MkBookMetadata
  { title ∷ Text
  , subtitle ∷ Maybe Text
  , authors ∷ [Author]
  , narrators ∷ [Text]
  , series ∷ [Series]
  , genres ∷ [Text]
  , publishedYear ∷ Maybe Text
  , publishedDate ∷ Maybe Text
  , publisher ∷ Maybe Text
  , description ∷ Maybe Text
  , isbn ∷ Maybe Text
  , asin ∷ Maybe Text
  , language ∷ Maybe Text
  , explicit ∷ Maybe Bool
  , abridged ∷ Maybe Bool
  }
  deriving stock Generic
  deriving anyclass FromJSON

newtype Author = MkAuthor {name ∷ Text}
  deriving stock Generic
  deriving anyclass FromJSON

data Series = MkSeries
  { name ∷ Text
  , sequence ∷ Maybe Text
  }
  deriving stock Generic
  deriving anyclass FromJSON

-- | Both as the API returns it and as metadata.json expects it; times in seconds.
data Chapter = MkChapter
  { start ∷ Double
  , end ∷ Double
  , title ∷ Text
  }
  deriving stock Generic
  deriving anyclass (FromJSON, ToJSON)

-- | The book's metadata.json, in the format audiobookshelf's scanner reads.
data AbsMetadata = MkAbsMetadata
  { tags ∷ [Text]
  , chapters ∷ [Chapter]
  , title ∷ Text
  , subtitle ∷ Maybe Text
  , authors ∷ [Text]
  , narrators ∷ [Text]
  , series ∷ [Text]
  -- ^ @"Name #sequence"@, or just the name when there is no sequence.
  , genres ∷ [Text]
  , publishedYear ∷ Maybe Text
  , publishedDate ∷ Maybe Text
  , publisher ∷ Maybe Text
  , description ∷ Maybe Text
  , isbn ∷ Maybe Text
  , asin ∷ Maybe Text
  , language ∷ Maybe Text
  , explicit ∷ Bool
  , abridged ∷ Bool
  }
  deriving stock Generic
  deriving anyclass ToJSON

libraryRoot ∷ FilePath
libraryRoot = "/disk/persist/media/ott/audiobooks"

parseSource ∷ Text → Maybe Source
parseSource url = item <|> search
 where
  after marker = do
    let (prefix, rest) = Text.breakOnEnd marker url
    server ← Text.stripSuffix marker prefix
    guard (not (Text.null server))
    pure (server, rest)
  firstSegment = Text.takeWhile (`notElem` ['/', '?', '#'])
  present t = t <$ guard (not (Text.null t))
  item = do
    (server, rest) ← after "/item/"
    MkSource server . OneItem <$> present (firstSegment rest)
  search = do
    (server, rest) ← after "/library/"
    let libraryId = firstSegment rest
    queryString ← Text.stripPrefix (libraryId <> "/search?") rest
    query ← asum (map (Text.stripPrefix "q=") (Text.splitOn "&" (Text.takeWhile (/= '#') queryString)))
    MkSource server <$> (Search <$> present libraryId <*> present query)

-- | A folder name for the library: no slashes, no leading dots.
segment ∷ Text → IO FilePath
segment name = case Text.stripEnd (Text.dropWhile (\c → c == '.' || isSpace c) (Text.replace "/" "-" name)) of
  "" → die [i|cannot make a folder name from "#{name}"|]
  cleaned → pure (toString cleaned)

toAbsMetadata ∷ Media → AbsMetadata
toAbsMetadata media =
  MkAbsMetadata
    { tags = media.tags
    , chapters = fromMaybe [] media.chapters
    , title = meta.title
    , subtitle = meta.subtitle
    , authors = map (.name) meta.authors
    , narrators = meta.narrators
    , series = map seriesEntry meta.series
    , genres = meta.genres
    , publishedYear = meta.publishedYear
    , publishedDate = meta.publishedDate
    , publisher = meta.publisher
    , description = meta.description
    , isbn = meta.isbn
    , asin = meta.asin
    , language = meta.language
    , explicit = fromMaybe False meta.explicit
    , abridged = fromMaybe False meta.abridged
    }
 where
  meta = media.metadata
  seriesEntry s = case s.sequence of
    Just sequenceNumber | not (Text.null sequenceNumber) → s.name <> " #" <> sequenceNumber
    _ → s.name

options ∷ Text → Options
options token =
  defaults & lensVL (header "Authorization") .~ ["Bearer " <> encodeUtf8 token]

readToken ∷ IO Text
readToken = do
  token ← Text.strip . maybe "" toText <$> lookupEnv "ABS_TOKEN"
  when
    (Text.null token)
    (die "set ABS_TOKEN to an API token of the source server (its web UI: your user settings, API tokens)")
  pure token

download ∷ Options → Text → FilePath → IO ()
download opts url file =
  withBinaryFile file WriteMode \h →
    foldGetWith opts (\() chunk → ByteString.hPut h chunk) () (toString url)

getJson ∷ FromJSON a ⇒ Options → Text → IO a
getJson opts url = do
  response ← getWith opts (toString url)
  either die pure (eitherDecode' (response ^. lensVL responseBody))

-- | Where the book goes in 'libraryRoot': @Author/[Series/]Title@.
targetFor ∷ Item → IO FilePath
targetFor item = do
  let meta = item.media.metadata
      title = meta.title
  when (null meta.authors) (die [i|"#{title}" has no authors|])
  authorDir ← segment (Text.intercalate ", " (map (.name) meta.authors))
  seriesDir ← traverse (segment . (.name)) (take 1 meta.series)
  titleDir ← segment title
  pure (joinPath (libraryRoot : authorDir : seriesDir <> [titleDir]))

importItem ∷ Options → Text → Item → FilePath → IO ()
importItem opts server item target = do
  let itemId = item.id
      itemUrl = [i|#{server}/api/items/#{itemId}|] ∷ Text
  whenM (doesPathExist target) (die [i|#{target} already exists|])
  -- A dot-prefixed name keeps the audiobookshelf watcher from seeing the staging directory.
  withTempDirectory libraryRoot ".abs-import" \tmp → do
    let staging = tmp </> "item"
    createDirectory staging
    if item.isFile
      then download opts [i|#{itemUrl}/download|] (staging </> takeFileName (toString item.relPath))
      else do
        let zipFile = tmp </> "item.zip"
        download opts [i|#{itemUrl}/download|] zipFile
        withArchive zipFile (unpackInto staging)
    Aeson.encodeFile (staging </> "metadata.json") (toAbsMetadata item.media)
    forM_ item.media.coverPath \path →
      download opts [i|#{itemUrl}/cover?raw=1|] (staging </> ("cover" <> takeExtension (toString path)))
    createDirectoryIfMissing True (takeDirectory target)
    renameDirectory staging target
  putStrLn target

-- | The selected item ids: for a search, the book hits and every book of the series and author hits, without duplicates.
itemIds ∷ Options → Text → Selection → IO [Text]
itemIds opts server = \case
  OneItem itemId → pure [itemId]
  Search libraryId query → do
    result ← getJson @SearchResult opts [i|#{server}/api/libraries/#{libraryId}/search?q=#{query}&limit=1000|]
    authorItems ← forM result.authors \author → do
      let authorId = author.id
      getJson @AuthorItems opts [i|#{server}/api/authors/#{authorId}?include=items|]
    pure . ordNub $
      map (.libraryItem.id) result.book
        <> concatMap (map (.id) . (.books)) result.series
        <> concatMap (map (.id) . (.libraryItems)) authorItems

main ∷ IO ()
main = do
  source ←
    getArgs >>= \case
      [url] → maybe (die usage) pure (parseSource (toText url))
      _ → die usage
  token ← readToken
  let opts = options token
      server = source.server
  ids ← itemIds opts server source.selection
  when (null ids) (die "nothing matches")
  books ← forM ids \itemId → do
    item ← getJson opts [i|#{server}/api/items/#{itemId}?expanded=1|]
    target ← targetFor item
    exists ← doesPathExist target
    putStrLn ((if exists then "skip    " else "import  ") <> target)
    pure (item, target, exists)
  let pending = [(item, target) | (item, target, False) ← books]
  unless (null pending) do
    putText [i|Import #{length pending} books? [y/N] |]
    hFlush stdout
    answer ← getLine
    unless (Text.toLower (Text.strip answer) `elem` ["y", "yes"]) (die "aborted")
    forM_ pending (uncurry (importItem opts server))
 where
  usage = "usage: abs-import <URL of an item or a library search in the source server's web UI>"
