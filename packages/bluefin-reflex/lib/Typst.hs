module Typst (typstPNG, typstPNGPages, typstSVG, typstHTML, bodyContent, typstPlain, typstEscape, typstLines, typstString) where

import Data.ByteString.Lazy qualified as LBS
import Data.String.Interpolate (i)
import Data.Text qualified as Text
import Data.Time.Format (defaultTimeLocale, formatTime)
import Data.Time.LocalTime (getZonedTime)
import Language.Haskell.TH.Syntax (addDependentFile, bindCode, liftTyped)
import Relude
import System.Exit (ExitCode (..))
import System.Process.Typed (byteStringInput, proc, readProcess, setStdin)
import UnliftIO.Directory (listDirectory)
import UnliftIO.Temporary (withSystemTempDirectory)

typstHeader ∷ Text
typstHeader =
  $$( bindCode
        (addDependentFile "lib/typst-header.typ" *> liftIO (decodeUtf8 <$> readFileBS "lib/typst-header.typ"))
        liftTyped
    )

-- | Compile a typst document (the given @header@ prepended to @input@) to the
-- format selected by @args@. A non-zero exit (e.g. a prompt referencing a
-- missing/moving image) is returned as 'Left' with typst's stderr, so callers can
-- fall back gracefully rather than crash. Writes to @output@; with @"-"@ the
-- output is stdout and becomes the 'Right' value, otherwise 'Right' holds the
-- (empty) stdout.
typst ∷ Text → [String] → FilePath → Text → IO (Either Text ByteString)
typst = \header args output input → do
  let document ∷ Text = unlines [header, input]
  let pc =
        setStdin (byteStringInput (LBS.fromStrict (encodeUtf8 document))) $
          proc "typst" $
            "compile" : ["--root", "/"] <> args <> ["-", output]
  readProcess pc <&> \case
    (ExitSuccess, out, _) → Right (LBS.toStrict out)
    (ExitFailure code, _, err) → Left [i|typst compile failed (exit #{code}):\n#{decodeUtf8 err ∷ Text}|]

renderedStamp ∷ IO [String]
renderedStamp = getZonedTime <&> \now → ["--input", "rendered=" <> formatTime defaultTimeLocale "%H:%M:%S" now]

typstPNG ∷ Text → IO (Either Text ByteString)
typstPNG = \input → renderedStamp >>= \stamp → typst typstHeader (["--format", "png", "--ppi", "96"] <> stamp) "-" input

-- | Render typst source to PNG pages, in page order, @width@ pixels wide, at 96 ppi with the header's margin and
-- background. A document that fits in @height@ pixels becomes one page just high enough for it, rounded up to a
-- multiple of @rowHeight@ (so @height@ should be one too); a longer one is split into pages exactly @height@ pixels
-- high. The pages show their number and the time of rendering in the band and leave the elbow open at the bottom for
-- what is drawn below them.
typstPNGPages ∷ Int → Int → Int → Text → IO (Either Text [ByteString])
--              width  height rowHeight
typstPNGPages = \width height rowHeight input → withSystemTempDirectory "dialog-typst" \dir → do
  stamp ← renderedStamp
  let pageWidth = show width <> " * px"
      areaHeight = show height <> " * px"
      pageSize =
        unlines
          [ ""
          , "#show: doc => context {"
          , "  let h = measure(width: " <> pageWidth <> " - (pad + arm + gap + inset) - (pad + inset), doc).height"
          , "  let chrome = pad + band + fil + inset + pad + inset"
          , "  let height = if h + chrome <= "
              <> areaHeight
              <> " { calc.ceil((h + chrome) / ("
              <> show rowHeight
              <> " * px)) * "
              <> show rowHeight
              <> " * px } else { "
              <> areaHeight
              <> " }"
          , "  page(width: " <> pageWidth <> ", height: height, background: dialog-frame(end: false, label: page-label), doc)"
          , "}"
          ]
  typst (typstHeader <> pageSize) (["--format", "png", "--ppi", "96"] <> stamp) (dir <> "/page-{0p}.png") input >>= \case
    Left err → pure (Left err)
    Right _ → do
      names ← sort . filter ("page-" `isPrefixOf`) <$> listDirectory dir
      Right <$> traverse (\name → readFileBS (dir <> "/" <> name)) names

-- | Render typst source as one transparent, frame-less SVG page @width@ pixels wide and as high as its
-- content, for inlining into a web page whose links open in a new window.
typstSVG ∷ Int → Text → IO (Either Text Text)
--         width
typstSVG = \width input → do
  let pageSetup =
        unlines
          [ ""
          , "#set page(width: "
              <> show width
              <> " * px, margin: (x: 12 * px, y: 8 * px), fill: none, background: none, foreground: none)"
          , "#show link: it => underline(text(fill: rgb(\"#1830c0\"), it))"
          ]
  fmap (Text.replace "<a " "<a target=\"_blank\" " . decodeUtf8)
    <$> typst (typstHeader <> pageSetup) ["--format", "svg"] "-" input

-- | Render to HTML via typst's in-development HTML export. The output reflows, so
-- the paged 'typstHeader' is dropped. Note: typst currently omits math from HTML
-- export.
typstHTML ∷ Text → IO (Either Text Text)
typstHTML = fmap (fmap decodeUtf8) . typst "" ["--features", "html", "--format", "html"] "-"

-- | Best-effort plain-text rendering of typst source via @pandoc@. Used as a
-- graceful fallback when compilation to an image fails, and to show readable prompt
-- text (e.g. in the editor header). 'Nothing' when pandoc rejects the source
-- (genuinely malformed), so callers fall back to the raw source.
typstPlain ∷ Text → IO (Maybe Text)
typstPlain = \input → do
  let pc =
        setStdin (byteStringInput (LBS.fromStrict (encodeUtf8 input))) $
          proc "pandoc" ["-f", "typst", "-t", "plain"]
  readProcess pc <&> \case
    (ExitSuccess, out, _) → Just (decodeUtf8 (LBS.toStrict out))
    _ → Nothing

-- | Escape inline typst markup characters in user-supplied text. Line-start
-- markup (headings, lists such as @= x@) and shorthands (@--@, @...@, quotes)
-- are not neutralised.
--
-- >>> typstEscape "*a*"
-- "\\*a\\*"
-- >>> typstEscape "#let x = 1"
-- "\\#let x = 1"
-- >>> typstEscape "a//b"
-- "a\\/\\/b"
-- >>> typstEscape "plain text"
-- "plain text"
typstEscape ∷ Text → Text
typstEscape = Text.concatMap esc
 where
  esc c
    | c `elem` ("\\#$*_`[]<>@~/" ∷ String) = Text.pack ['\\', c]
    | otherwise = Text.singleton c

-- | Escape multi-line user text, preserving newlines as explicit typst line breaks.
--
-- >>> typstLines "a*\nb"
-- "a\\*#linebreak();b"
-- >>> typstLines "a\n.b"
-- "a#linebreak();.b"
typstLines ∷ Text → Text
typstLines = Text.intercalate "#linebreak();" . fmap typstEscape . Text.lines

-- | Escape a string so it is a valid typst string literal.
--
-- >>> typstString "a\"b\nc"
-- "a\\\"b\\nc"
typstString ∷ Text → Text
typstString = Text.concatMap esc
 where
  esc = \case
    '\\' → "\\\\"
    '"' → "\\\""
    '\n' → "\\n"
    '\r' → "\\r"
    '\t' → "\\t"
    c → Text.singleton c

-- | Extract the @\<body>@ contents of a typst HTML-export document, since typst
-- emits a whole @\<!DOCTYPE html>…@ page but embedding it in another page needs
-- only the body. Falls back to the whole document if no body is found.
bodyContent ∷ Text → Text
bodyContent = \html →
  let afterOpen = Text.drop 1 $ Text.dropWhile (/= '>') $ snd $ Text.breakOn "<body" html
   in if Text.null afterOpen then html else fst (Text.breakOn "</body>" afterOpen)
