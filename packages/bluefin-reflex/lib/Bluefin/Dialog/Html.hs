module Bluefin.Dialog.Html (runHtmlDialog, runHtmlWindow) where

import Bluefin.Compound (Handle)
import Bluefin.Dialog
import Bluefin.Dialog.Definition (Input (..))
import Bluefin.Dialog.Keys (assignKeys)
import Bluefin.Dialog.ReflexDom.TH (createCss)
import Bluefin.Eff
import Bluefin.IO
import Bluefin.Internal qualified as Internal
import Bluefin.Reflex (ReflexAction (MkReflexAction), performEffEvent, reflex, withReflex)
import Bluefin.Reflex.Headless (runReflexHeadless)
import Bluefin.Reflex.Widget (Widget (..), hideOnFire, runWidget')
import Control.Arrow.Operational (runKleisliProgram)
import Control.Concurrent.Async (concurrently, race_)
import Control.Concurrent.STM (registerDelay, retry, stateTVar)
import Control.Exception (bracket_)
import Data.Char (isUpper, toUpper)
import Data.List (lookup)
import Data.String.Interpolate (__i)
import Data.Text qualified as Text
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Data.Time.LocalTime (getZonedTime)
import Language.Haskell.TH.Syntax (addDependentFile, bindCode, liftTyped)
import Lucid
  ( Html
  , action_
  , autofocus_
  , base_
  , body_
  , button_
  , charset_
  , class_
  , content_
  , data_
  , datalist_
  , div_
  , doctype_
  , form_
  , formmethod_
  , head_
  , hidden_
  , href_
  , html_
  , httpEquiv_
  , id_
  , input_
  , lang_
  , link_
  , list_
  , meta_
  , method_
  , name_
  , option_
  , pre_
  , readonly_
  , rel_
  , renderBS
  , script_
  , span_
  , style_
  , target_
  , textarea_
  , toHtml
  , toHtmlRaw
  , type_
  , value_
  )
import Network.HTTP.Types
  ( hCacheControl
  , hContentType
  , hLocation
  , parseSimpleQuery
  , status200
  , status303
  , status404
  , status405
  )
import Network.Wai (Application, pathInfo, queryString, requestMethod, responseLBS, responseStream, strictRequestBody)
import Network.Wai.Handler.Warp qualified as Warp
import Reflex hiding (mapMaybe)
import Relude hiding (Handle)
import System.Process.Typed (proc, runProcess_)
import Typst (typstPlain, typstSVG)

-- | Serve the dialog as HTML pages on 127.0.0.1 at the given port. Every browser
-- sees and answers the same, single running dialog; open pages follow prompt
-- updates live. The dialog is given whether a page shows it.
-- Returns when the dialog ends.
runHtmlDialog
  ∷ ∀ es
   . IOE es
  → Int
  -- ^ Port.
  → (∀ t. Reflex.Reflex t ⇒ Dynamic t Visible → App es t)
  → Eff es ()
runHtmlDialog io = \port →
  serveDialog io \web running →
    let settings = Warp.setHost "127.0.0.1" (Warp.setPort port Warp.defaultSettings)
     in race_ (Warp.runSettings settings web) running

-- | Serve the dialog on a free local port and show it in a @dialog-window@ with the
-- given Wayland app id. Closing the window ends the dialog; the window closes when
-- the dialog ends.
runHtmlWindow
  ∷ ∀ es
   . IOE es
  → Text
  -- ^ Wayland app id.
  → (∀ t. Reflex.Reflex t ⇒ App es t)
  → Eff es ()
runHtmlWindow io = \appId app →
  serveDialog
    io
    ( \web running →
        Warp.withApplicationSettings Warp.defaultSettings (pure web) \port →
          race_
            (runProcess_ (proc "dialog-window" [toString appId, "http://127.0.0.1:" <> show port <> "/"]))
            running
    )
    (const app)

-- | Run the dialog while @host@ serves its pages. @host@ gets the web application and
-- the running dialog and returns when either should end.
serveDialog
  ∷ ∀ es
   . IOE es
  → (Application → IO () → IO ())
  → (∀ t. Reflex.Reflex t ⇒ Dynamic t Visible → App es t)
  → Eff es ()
serveDialog io = \host app → Internal.UnsafeMkEff \env → do
  boot ← (\t → show (round (t * 1_000_000) ∷ Integer)) <$> getPOSIXTime
  screen ← newTVarIO (MkScreen 0 Nothing Nothing 0 Nothing)
  pending ← newTVarIO Nothing
  opened ← newEmptyTMVarIO
  host (application boot screen opened) $
    race_ (renderLoop screen pending) $
      -- TODO: Get rid of this unsafeUnEff
      flip Internal.unsafeUnEff env $ runReflexHeadless \r →
        let MkReflexAction act = pagesShown io opened >>= runWidget' . runApp io screen pending . app
         in runEffReader r act

-- | Whether a page shows the dialog; puts the trigger counting open pages into the 'TMVar'.
pagesShown ∷ Handle (h t) ⇒ IOE e → TMVar (Int → IO ()) → ReflexAction h t e (Dynamic t Visible)
pagesShown io opened = MkReflexAction $ effReader \r → withReflex r do
  (changes, count) ← reflex r newTriggerEvent
  shown ← reflex r do
    pages ← foldDyn (+) (0 ∷ Int) changes
    holdUniqDyn (bool Hidden Visible . (> 0) <$> pages)
  effIO io (atomically (putTMVar opened count))
  pure shown

-- | What every browser is shown.
data Screen = MkScreen
  { asked ∷ Int
  -- ^ How many questions have been opened; the newest one's id.
  , question ∷ Maybe Int
  -- ^ The id of the open question; 'Nothing' while the dialog is between questions.
  , page ∷ Maybe Page
  -- ^ The newest rendering of the open question; 'Nothing' until it is rendered.
  , version ∷ Int
  -- ^ Bumped whenever 'page' changes, so open pages know to fetch it again.
  , rejected ∷ Maybe Rejected
  -- ^ The last stale form, until a page has shown the notice about it.
  }

-- | One rendering of an open question, ready to take its answer.
data Page = MkPage
  { question ∷ Int
  -- ^ The question this page renders; stable across prompt updates.
  , msg ∷ Html ()
  -- ^ The prompt, compiled from typst.
  , rendered ∷ Text
  -- ^ The local time this rendering was made, as HH:MM:SS.
  , controls ∷ Text → Html ()
  -- ^ The inputs and buttons inside the page's form, given the search text
  --   from the query string (only the search input uses it).
  , answer ∷ [(Text, Text)] → Reply
  -- ^ What the submitted form fields mean for this rendering.
  }

-- | How a submitted form for the open question is handled.
data Reply
  = -- | Deliver this answer.
    Accepted (IO ())
  | -- | The fields do not fit the question; ignore them.
    Unfit
  | -- | The form names an option the current prompt no longer offers.
    Vanished

-- | The newest prompt of a question, waiting to be rendered.
data Render = MkRender
  { question ∷ Int
  , render ∷ IO Page
  }

-- | A form answered a page that is no longer shown, so its answer was dropped.
newtype Rejected = MkRejected
  { discarded ∷ Maybe Text
  -- ^ The free text the form carried (its non-empty @answer@, else its non-empty
  --   @q@), offered for copying.
  }

-- | The screen after a change of the open question or its page.
reshown ∷ Screen → Maybe Int → Maybe Page → Screen
reshown s q p = MkScreen{asked = s.asked, question = q, page = p, version = s.version + 1, rejected = s.rejected}

-- | Interpret the dialog program into a 'Widget'. Each 'Query' opens a question
-- on the screen and answers once a POST fires its trigger.
runApp ∷ ∀ h t e. Handle (h t) ⇒ IOE e → TVar Screen → TVar (Maybe Render) → App e t → Widget h t e ()
runApp io screen pending = \app → runKleisliProgram interpret app ()
 where
  interpret ∷ Cmd e t i o → i → Widget h t e o
  interpret = \case
    Run f → \i' → MkWidget $ Left <$> f i'
    Query input → \prompt → MkWidget $ fmap Right $ hideOnFire $ MkReflexAction $ effReader $ \r → withReflex r do
      (ev, fire) ← reflex r newTriggerEvent
      initial ← reflex r $ sample (current prompt)
      n ← effIO io $ atomically $ open screen pending \n → renderPage n input fire initial
      -- Only the newest render job is kept; typst runs on the render thread.
      _ ← performEffEvent r $ ffor (updated prompt) \p →
        effIO io $ atomically $ update screen pending n (renderPage n input fire p)
      pure ev

-- | Start a new question, which has no page until its first rendering is published.
open ∷ TVar Screen → TVar (Maybe Render) → (Int → IO Page) → STM Int
open screen pending job = do
  s ← readTVar screen
  let n = s.asked + 1
  writeTVar
    screen
    (MkScreen{asked = n, question = Just n, page = Nothing, version = s.version + 1, rejected = s.rejected})
  writeTVar pending (Just (MkRender{question = n, render = job n}))
  pure n

-- | Queue a fresh rendering for question @n@ unless it has been closed.
update ∷ TVar Screen → TVar (Maybe Render) → Int → IO Page → STM ()
update screen pending n job = do
  s ← readTVar screen
  when (s.question == Just n) $ writeTVar pending (Just (MkRender{question = n, render = job}))

-- | Compile queued renderings, newest first, off the reflex host thread.
renderLoop ∷ TVar Screen → TVar (Maybe Render) → IO ()
renderLoop screen pending = forever do
  job ←
    atomically $
      readTVar pending >>= \case
        Nothing → retry
        Just j → writeTVar pending Nothing $> j
  p ← job.render
  atomically do
    s ← readTVar screen
    when (s.question == Just job.question) $ writeTVar screen (reshown s s.question (Just p))

-- | Render one snapshot of a question: the typst message and the form controls.
renderPage ∷ Int → Input opts res → (res → IO ()) → Prompt opts → IO Page
renderPage n input fire p = do
  compiled ← concurrently (typstSVG 480 p.msg) (typstSVG 1000 p.msg)
  (msg ∷ Html ()) ← case compiled of
    (Right narrow, Right wide) → pure $ div_ [class_ "[&_svg]:block [&_svg]:w-full [&_svg]:h-auto"] do
      div_ [class_ "md:hidden"] (toHtmlRaw narrow)
      div_ [class_ "max-md:hidden"] (toHtmlRaw wide)
    _ → do
      plain ← typstPlain p.msg
      pure $
        pre_ [class_ "px-3 py-2 text-[18px] lg:text-[16px] whitespace-pre-wrap break-words"] (toHtml (fromMaybe p.msg plain))
  rendered ← toText . formatTime defaultTimeLocale "%H:%M:%S" <$> getZonedTime
  pure case input of
    InputSelect →
      MkPage
        { question = n
        , msg
        , rendered
        , controls = \_ →
            optionButtons
              ""
              (const True)
              ((\(k, (label, _)) → (k <$ guard (not (isUpper k)), label)) <$> assignKeys (toList p.opts))
        , answer = choose p.opts fire
        }
    InputSearch →
      MkPage
        { question = n
        , msg
        , rendered
        , controls = \q → do
            div_ [class_ "flex shrink-0 gap-[3px]"] do
              input_ [id_ "dialog-filter", name_ "q", value_ q, autofocus_, class_ (inputClasses <> " flex-1 min-w-0")]
              button_ [type_ "submit", formmethod_ "get", class_ (choiceClasses <> " shrink-0 " <> segmentClasses 1 0)] "Suchen"
            optionButtons "search-rows" (matches q) ((Nothing,) . fst <$> toList p.opts)
        , answer = choose p.opts fire
        }
    InputText →
      let (initial, suggestions) = p.opts
       in MkPage
            { question = n
            , msg
            , rendered
            , controls = \_ → do
                datalist_ [id_ "dialog-suggestions"] $ forM_ suggestions \s → option_ [value_ s] ""
                input_
                  [ id_ "dialog-answer"
                  , name_ "answer"
                  , value_ initial
                  , list_ "dialog-suggestions"
                  , autofocus_
                  , class_ inputClasses
                  ]
                div_ [class_ "flex flex-row-reverse flex-1 gap-[3px]"] do
                  button_ [type_ "submit", class_ (choiceClasses <> " flex-1 " <> segmentClasses 2 1)] "OK"
                  button_ [type_ "submit", name_ "back", class_ (choiceClasses <> " shrink-0 " <> segmentClasses 2 0)] "Zurück"
            , answer = \fields →
                if isJust (lookup "back" fields)
                  then Accepted (fire Nothing)
                  else maybe Unfit (Accepted . fire . Just) (lookup "answer" fields)
            }
    InputEditor →
      MkPage
        { question = n
        , msg
        , rendered
        , controls = \_ → do
            textarea_
              [ id_ "dialog-answer"
              , name_ "answer"
              , autofocus_
              , class_
                  "flex-1 min-h-0 p-3 text-base resize-none bg-[#f8fafc] text-[#0b1422] border-t-2 border-[#6f8cff] focus:outline focus:outline-2 focus:outline-[#9fb4ff]"
              ]
              (toHtml p.opts)
            div_ [class_ "flex shrink-0"] $
              button_ [type_ "submit", class_ (choiceClasses <> " flex-1 " <> segmentClasses 1 0)] do
                span_ [class_ "key-badge"] "Strg+⏎"
                "OK"
        , answer = \fields →
            maybe Unfit (Accepted . fire . Text.replace "\r\n" "\n") (lookup "answer" fields)
        }
 where
  matches q label = Text.toLower q `Text.isInfixOf` Text.toLower label
  -- extra: further classes for the @#dialog-options@ container
  optionButtons ∷ Text → (Text → Bool) → [(Maybe Char, Text)] → Html ()
  optionButtons extra shown labels =
    div_
      [ id_ "dialog-options"
      , class_
          ( "grid grid-cols-2 sm:grid-cols-3 lg:grid-cols-6 auto-rows-[minmax(4rem,auto)] gap-x-[3px] gap-y-[6px] min-h-0 overflow-y-auto "
              <> extra
          )
      ]
      $ forM_ (zip [0 ..] labels) \(i, (key, label)) →
        button_
          ( [type_ "submit", name_ "choice", value_ label, class_ (choiceClasses <> " " <> segmentClasses (length labels) i)]
              <> [data_ "key" (one k) | Just k ← [key]]
              <> [hidden_ "" | not (shown label)]
          )
          do
            forM_ key \k → span_ [class_ "key-badge"] (toHtml (one @Text (toUpper k)))
            toHtml label

-- | Map the submitted option label back to its value, matching the first option
-- with that label.
choose ∷ Seq (Text, a) → (a → IO ()) → [(Text, Text)] → Reply
choose opts fire fields = case lookup "choice" fields of
  Nothing → Unfit
  Just label → maybe Vanished (Accepted . fire) (lookup (Text.replace "\r\n" "\n" label) (toList opts))

-- | The look shared by all buttons: one segment of an LCARS bar with its label in capitals.
-- The caller adds 'segmentClasses' and its sizing.
choiceClasses ∷ Text
choiceClasses =
  "segment flex items-center justify-start min-h-[4rem] px-3 py-1 text-left [overflow-wrap:anywhere] hyphens-auto text-[15px] leading-[1.35] font-bold uppercase tracking-[1.5px]"

-- | Colour and rounding of button @i@ of @total@ laid out in rows of 2, of 3 from @sm@ and of 6
-- from @lg@ on: rows alternate between the two signal blues and the last button of a row gets the
-- rounded cap.
segmentClasses ∷ Int → Int → Text
segmentClasses total i =
  unwords
    [ if even (i `div` 2) then "tone2-deep" else "tone2-light"
    , if even (i `div` 3) then "tone3-deep" else "tone3-light"
    , if even (i `div` 6) then "tone6-deep" else "tone6-light"
    , if capAt 2 then "rounded-r-[32px]" else "rounded-none"
    , if capAt 3 then "sm:rounded-r-[32px]" else "sm:rounded-none"
    , if capAt 6 then "lg:rounded-r-[32px]" else "lg:rounded-none"
    ]
 where
  capAt columns = i `mod` columns == columns - 1 || i == total - 1

-- | A single-line text field.
inputClasses ∷ Text
inputClasses =
  "min-h-[2.75rem] px-3 text-base bg-[#f8fafc] text-[#0b1422] border-t-2 border-[#6f8cff] focus:outline focus:outline-2 focus:outline-[#9fb4ff]"

-- | The id of this server run as sent on the wire, followed by a counter.
wireId ∷ Text → Int → Text
wireId boot n = boot <> "." <> show n

-- | The screen with another stale-form notice.
withRejected ∷ Maybe Rejected → Screen → Screen
withRejected r s = s{rejected = r}

-- | Take the stale-form notice, so that only one page shows it.
takeRejected ∷ TVar Screen → STM (Maybe Rejected)
takeRejected screen = stateTVar screen \s → (s.rejected, withRejected Nothing s)

-- | Wait up to 20 s for a rendered page; 'Left' carries the version when none came.
awaitPage ∷ TVar Screen → IO (Either Int (Int, Page))
awaitPage screen = do
  timeout ← registerDelay 20_000_000
  atomically do
    s ← readTVar screen
    case s.page of
      Just p → pure (Right (s.version, p))
      Nothing → do
        expired ← readTVar timeout
        if expired then pure (Left s.version) else retry

-- | The 'TMVar' gets the trigger that counts @/events@ streams opening (1) and closing (-1).
application ∷ Text → TVar Screen → TMVar (Int → IO ()) → Application
application boot screen opened = \req respond → case (requestMethod req, pathInfo req) of
  ("GET", []) → do
    shown ← awaitPage screen
    case shown of
      Right (v, p) → do
        r ← atomically (takeRejected screen)
        respond . html $ layout True (notice r <> dialog boot v (Just p) (query req))
      Left v → respond . html $ layout False (dialog boot v Nothing "")
  ("GET", ["dialog"]) → do
    shown ← awaitPage screen
    respond . html $ case shown of
      Right (v, p) → dialog boot v (Just p) (query req)
      Left v → dialog boot v Nothing ""
  ("GET", ["events"]) → do
    Warp.pauseTimeout req
    respond $ responseStream status200 [(hContentType, "text/event-stream"), (hCacheControl, "no-store")] \write flush →
      let count n = atomically (readTMVar opened) >>= ($ n)
          loop seen = do
            timeout ← registerDelay 20_000_000
            changed ← atomically do
              v ← (.version) <$> readTVar screen
              if v /= seen
                then pure (Just v)
                else readTVar timeout >>= bool retry (pure Nothing)
            case changed of
              Just v → write (fromString ("data: " <> toString (wireId boot v) <> "\n\n")) *> flush *> loop v
              Nothing → write ": \n\n" *> flush *> loop seen
       in bracket_ (count 1) (count (-1)) (loop (-1))
  ("POST", []) → do
    body ← strictRequestBody req
    let fields = [(decodeUtf8 k, decodeUtf8 v) | (k, v) ← parseSimpleQuery (toStrict body)]
    join (atomically (post boot screen fields))
    respond (responseLBS status303 [(hLocation, "/")] "")
  (_, []) → respond (responseLBS status405 [("Allow", "GET, POST")] "")
  _ → respond (responseLBS status404 [] "")
 where
  html = responseLBS status200 [(hContentType, "text/html; charset=utf-8"), (hCacheControl, "no-store")] . renderBS
  query req = maybe "" decodeUtf8 (join (lookup "q" (queryString req)))

-- | Deliver the answer of a form if it answers the open question, and otherwise
-- record it as stale. Returns the delivery to run outside the transaction.
post ∷ Text → TVar Screen → [(Text, Text)] → STM (IO ())
post boot screen fields = do
  s ← readTVar screen
  let discarded = viaNonEmpty head (filter (not . Text.null) (mapMaybe (`lookup` fields) ["answer", "q"]))
      reject = writeTVar screen (withRejected (Just (MkRejected discarded)) s) $> pass
  case (lookup "question" fields, s.page, s.question) of
    (Just q, Just p, Just n) | q == wireId boot n → case p.answer fields of
      Accepted deliver → writeTVar screen (reshown s Nothing Nothing) $> deliver
      Unfit → pure pass
      Vanished → reject
    _ → reject

-- | The dialog area of a page.
dialog ∷ Text → Int → Maybe Page → Text → Html ()
dialog boot v = \mp q → case mp of
  Just p →
    div_
      [ id_ "dialog"
      , class_ "group flex flex-1 min-h-0"
      , data_ "question" (wireId boot p.question)
      , data_ "version" (wireId boot v)
      ]
      do
        div_ [id_ "dialog-elbow", class_ "w-[36px] max-lg:w-3 shrink-0 rounded-tl-[16px] rounded-bl-[14px]"] ""
        div_ [class_ "flex flex-col flex-1 min-w-0"] do
          div_ [class_ "flex shrink-0 gap-[6px] h-[26px] max-lg:h-4"] do
            div_ [id_ "dialog-band", class_ "flex-1"] $ span_ [id_ "dialog-time"] (toHtml p.rendered)
            div_ [id_ "dialog-cap", class_ "w-[26px] max-lg:w-4 rounded-r-full"] ""
          div_ [id_ "dialog-body", class_ "flex flex-col flex-1 min-h-0 gap-[6px] pt-[8px] pl-[6px]"] do
            div_
              [ id_ "dialog-message"
              , class_
                  "flex-1 min-h-0 overflow-y-auto group-has-[textarea]:flex-initial group-has-[textarea]:max-h-[40%]"
              ]
              p.msg
            form_
              [ id_ "dialog-form"
              , class_ "flex flex-col shrink-0 max-h-[60%] min-h-0 gap-[6px] has-[textarea]:flex-1 has-[textarea]:max-h-none"
              , method_ "post"
              , action_ "/"
              , target_ "_self"
              ]
              do
                input_ [type_ "hidden", name_ "question", value_ (wireId boot p.question)]
                p.controls q
  Nothing →
    div_
      [id_ "dialog", class_ "flex-1 p-4 text-[#98abcc]", data_ "question" "", data_ "version" (wireId boot v)]
      "Einen Moment …"

notice ∷ Maybe Rejected → Html ()
notice = \case
  Nothing → pass
  Just r → div_ [class_ "shrink-0 px-3 py-2 bg-[#e8edf3] border-t-2 border-[#ff5577] text-[15px] lg:text-[13px]"] do
    "Veraltetes Formular verworfen"
    forM_ r.discarded \t →
      textarea_
        [readonly_ "", class_ "w-full mt-1 p-2 text-base bg-[#f8fafc]"]
        (toHtml t)

-- | A whole page. Without a rendered question it asks the browser to retry.
layout ∷ Bool → Html () → Html ()
layout ready body =
  doctype_ *> html_ [lang_ "de"] do
    head_ do
      meta_ [charset_ "utf-8"]
      unless ready $ meta_ [httpEquiv_ "refresh", content_ "1"]
      meta_ [name_ "viewport", content_ "width=device-width, initial-scale=1, interactive-widget=resizes-content"]
      meta_ [name_ "theme-color", content_ "#000000"]
      meta_ [name_ "color-scheme", content_ "dark"]
      link_ [rel_ "manifest", href_ "/app.webmanifest"]
      base_ [target_ "_blank"]
      style_ (css <> pageStyle)
    body_ [class_ "flex flex-col gap-[6px] p-[6px] lg:p-4"] do
      body
      when ready do
        script_ fuzzyScript
        script_ liveScript

-- | Plain CSS appended after the Tailwind output so that it wins over preflight.
pageStyle ∷ Text
pageStyle =
  [__i|
    @font-face { font-family: "B612"; font-weight: 400; font-display: swap; src: local("B612 Regular"), local("B612-Regular"), url(/fonts/B612-Regular.ttf); }
    @font-face { font-family: "B612 Mono"; font-weight: 400; font-display: swap; src: local("B612 Mono Regular"), local("B612Mono-Regular"), url(/fonts/B612Mono-Regular.ttf); }
    @font-face { font-family: "Oxanium"; font-weight: 100 900; font-display: swap; src: url("/fonts/google/Oxanium[wght].ttf"); }
    @font-face { font-family: "Saira"; font-weight: 100 900; font-display: swap; src: url("/fonts/google/Saira[wdth,wght].ttf"); }
    @font-face { font-family: "Saira"; font-weight: 100 900; font-style: italic; font-display: swap; src: url("/fonts/google/Saira-Italic[wdth,wght].ttf"); }
    :root { --band: 16px; --ew: 2px; --gr: 26px;
      --deep-f: rgba(32, 64, 255, .46); --deep-e: \#94a9ff; --deep-g: rgba(32, 64, 255, .85);
      --light-e: \#e0e7ff; --light-g: rgba(111, 140, 255, .8);
      --deep-bg: linear-gradient(180deg, rgba(140, 165, 255, .55) 0%, rgba(32, 64, 255, .30) 48%, rgba(32, 64, 255, .46) 100%);
      --light-bg: linear-gradient(180deg, rgba(205, 218, 255, .62) 0%, rgba(111, 140, 255, .40) 48%, rgba(111, 140, 255, .56) 100%);
      --band-bg: linear-gradient(90deg, rgba(32, 64, 255, .46), rgba(32, 64, 255, .30) 70%, rgba(90, 120, 255, .50));
      --elbow-bg: linear-gradient(90deg, rgba(110, 140, 255, .52), rgba(32, 64, 255, .46)); }
    @media (min-width: 1024px) { :root { --band: 26px; } }
    html { background: linear-gradient(rgba(40, 70, 255, .07) 1px, transparent 1px) 0 0 / 32px 32px, linear-gradient(90deg, rgba(40, 70, 255, .07) 1px, transparent 1px) 0 0 / 32px 32px, radial-gradient(ellipse at 50% 45%, \#081646 0%, \#020514 55%, \#000 85%) fixed \#000; color: \#0b1422; overscroll-behavior: none; -webkit-tap-highlight-color: transparent; }
    * { touch-action: manipulation; }
    html, body { margin: 0; height: 100%; }
    body { font-family: "B612", "DejaVu Sans", sans-serif; }
    \#dialog-message a:focus-visible { outline: 2px solid \#9fb4ff; outline-offset: 1px; }
    \#dialog-options > [hidden] { display: none !important; }
    \#dialog-options mark { background: var(--light-e); color: \#0b1422; text-shadow: none; border-radius: 2px; }
    .key-badge { display: none; }
    @media (hover: hover) and (pointer: fine) {
      .key-badge { display: inline-block; margin-right: 8px; font: 700 15px/1 "Oxanium", sans-serif; text-transform: none; letter-spacing: normal; background: var(--light-e); color: \#0b1422; padding: 3px 6px; border-radius: 2px; text-shadow: none; box-shadow: 0 0 0 1px \#2040ff; } }
    pre, textarea { font-family: "B612 Mono", "DejaVu Sans Mono", monospace; }
    body::after { content: ""; position: fixed; inset: 0; pointer-events: none; z-index: 5; background: repeating-linear-gradient(0deg, rgba(150, 175, 255, .035) 0 1px, transparent 1px 3px); }
    \#dialog-elbow, \#dialog-band, \#dialog-cap { filter: drop-shadow(0 0 14px rgba(40, 80, 255, .85)); }
    \#dialog-elbow {
      background: linear-gradient(var(--deep-e), var(--deep-e)) 100% calc(var(--band) - var(--ew)) / var(--ew) 100% no-repeat, var(--elbow-bg);
      box-shadow: inset var(--ew) 0 0 var(--deep-e), inset 0 var(--ew) 0 var(--deep-e), inset 0 calc(-1 * var(--ew)) 0 var(--deep-e), 0 0 var(--gr) var(--deep-g);
      clip-path: polygon(-60px -60px, 100% -60px, 100% var(--band), calc(100% + 60px) var(--band), calc(100% + 60px) calc(100% + 60px), -60px calc(100% + 60px)); }
    \#dialog-band {
      position: relative; overflow: hidden;
      background: linear-gradient(var(--deep-e), var(--deep-e)) 0 100% / 100% var(--ew) no-repeat, var(--band-bg);
      box-shadow: inset 0 var(--ew) 0 var(--deep-e), inset calc(-1 * var(--ew)) 0 0 var(--deep-e), 0 0 var(--gr) var(--deep-g);
      clip-path: inset(-60px -60px -60px 0); }
    \#dialog-band::before { content: ""; position: absolute; inset: 0; width: 30%; background: linear-gradient(90deg, transparent, rgba(200, 215, 255, .25), transparent); animation: dialog-shimmer 9s linear infinite; }
    @keyframes dialog-shimmer { from { transform: translateX(-100%); } to { transform: translateX(400%); } }
    \#dialog-time { position: absolute; right: 10px; top: 50%; transform: translateY(-50%); font: 700 11px/1 "Oxanium", sans-serif; letter-spacing: 1.5px; color: rgba(240, 244, 255, .92); }
    @media (max-width: 1023.98px) { \#dialog-time { right: 6px; } }
    \#dialog-cap { background: var(--light-bg); box-shadow: inset 0 0 0 var(--ew) var(--light-e), 0 0 var(--gr) var(--light-g); }
    \#dialog-message {
      font-family: "Saira", sans-serif;
      background: linear-gradient(115deg, rgba(255, 255, 255, .45) 0, rgba(255, 255, 255, 0) 35%), linear-gradient(180deg, rgba(255, 255, 255, .6), rgba(255, 255, 255, 0) 64px), linear-gradient(rgba(32, 64, 255, .07) 1px, transparent 1px) 0 0 / 24px 24px, linear-gradient(90deg, rgba(32, 64, 255, .07) 1px, transparent 1px) 0 0 / 24px 24px, rgba(220, 229, 255, .88);
      backdrop-filter: blur(12px) saturate(1.2); border-top: 2px solid \#fff;
      box-shadow: 0 0 0 2px \#94a9ff, 0 0 6px 2px \#c0ceff, 0 0 30px 6px rgba(40, 80, 255, .85), 0 0 90px 10px rgba(32, 64, 255, .5), inset 0 0 30px rgba(111, 140, 255, .18), inset 0 0 0 100vmax transparent; }
    .segment, .tone2-deep { --f: var(--deep-bg); --e: var(--deep-e); --g: var(--deep-g); }
    .tone2-light { --f: var(--light-bg); --e: var(--light-e); --g: var(--light-g); }
    @media (min-width: 640px) {
      .tone3-deep { --f: var(--deep-bg); --e: var(--deep-e); --g: var(--deep-g); }
      .tone3-light { --f: var(--light-bg); --e: var(--light-e); --g: var(--light-g); } }
    @media (min-width: 1024px) {
      .tone6-deep { --f: var(--deep-bg); --e: var(--deep-e); --g: var(--deep-g); }
      .tone6-light { --f: var(--light-bg); --e: var(--light-e); --g: var(--light-g); } }
    \#dialog-options.stacked { grid-template-columns: 1fr; }
    \#dialog-options.stacked > .segment { border-radius: 0 32px 32px 0; }
    \#dialog-options.stacked:not(.search-rows) > .segment:nth-child(odd) { --f: var(--deep-bg); --e: var(--deep-e); --g: var(--deep-g); }
    \#dialog-options.stacked:not(.search-rows) > .segment:nth-child(even) { --f: var(--light-bg); --e: var(--light-e); --g: var(--light-g); }
    \#dialog-options.search-rows { grid-template-columns: 1fr; grid-auto-rows: max-content; }
    \#dialog-options.search-rows > .segment { display: block; --f: var(--deep-bg); --e: var(--deep-e); --g: var(--deep-g); border-radius: 0 32px 32px 0; min-height: 0; padding: 10px 20px 10px 12px; text-align: left; font: 600 16px/1.35 "Saira", sans-serif; text-transform: none; letter-spacing: normal; overflow-wrap: break-word; hyphens: manual; }
    \#dialog-form:has(.stacked) { max-height: none; }
    @media (pointer: fine) {
      \#dialog-body:not(:has(textarea)) { display: grid; grid-template-columns: minmax(0, 1fr); grid-template-rows: minmax(0, auto) minmax(0, auto); align-content: start; }
      \#dialog-body:not(:has(textarea)) > \#dialog-form { max-height: none; } }
    .segment { font-family: "Oxanium", sans-serif; background: var(--f); color: \#fff;
      box-shadow: inset 0 0 0 var(--ew) var(--e), inset 0 0 16px var(--g), 0 0 4px var(--e), 0 0 18px var(--g), 0 0 44px rgba(32, 64, 255, .45);
      text-shadow: 0 0 2px rgba(7, 13, 40, .6), 0 0 8px \#9fb4ff, 0 0 16px \#2040ff; }
    :where(\#dialog-options.search-rows) > .segment { box-shadow: inset 0 0 0 var(--ew) var(--e), inset 0 0 16px var(--g), 0 0 4px var(--e); text-shadow: 0 0 2px rgba(7, 13, 40, .6); }
    .segment:is(:hover, :focus-visible, :active, .current) { outline: none;
      background: linear-gradient(180deg, rgba(215, 225, 255, .72), rgba(140, 165, 255, .55) 50%, rgba(140, 165, 255, .66));
      box-shadow: inset 0 0 0 2.5px \#fff, inset 0 0 22px rgba(200, 215, 255, .8), 0 0 8px \#fff, 0 0 30px rgba(111, 140, 255, .95), 0 0 70px rgba(32, 64, 255, .7);
      text-shadow: 0 0 2px rgba(7, 13, 40, .95), 0 0 6px rgba(7, 13, 40, .7), 0 0 12px \#2040ff; }
    @keyframes dialog-arrive { from { box-shadow: 0 0 0 2px \#fff, 0 0 12px 4px \#e0e7ff, 0 0 60px 16px rgba(60, 100, 255, 1), 0 0 140px 20px rgba(32, 64, 255, .7), inset 0 0 30px rgba(111, 140, 255, .18), inset 0 0 0 100vmax rgba(255, 255, 255, .95); } }
    .arrived { animation: dialog-arrive 450ms ease-out; }
    form.pending :is(button, input, textarea) { opacity: .35; }
    form.pending .submitting { opacity: 1; animation: dialog-pulse 700ms ease-in-out infinite alternate; text-shadow: 0 0 2px rgba(7, 13, 40, .95), 0 0 6px rgba(7, 13, 40, .7); }
    @keyframes dialog-pulse { to { background: rgba(170, 190, 255, .72); box-shadow: inset 0 0 0 3px \#fff, inset 0 0 16px \#fff, 0 0 12px \#fff, 0 0 40px rgba(140, 165, 255, 1), 0 0 90px rgba(32, 64, 255, .8); } }
    @media (prefers-reduced-motion: reduce) {
      \#dialog-band::before { display: none; }
      form.pending .submitting { animation: none; background: rgba(170, 190, 255, .72); box-shadow: inset 0 0 0 3px \#fff, inset 0 0 16px \#fff, 0 0 12px \#fff, 0 0 40px rgba(140, 165, 255, 1), 0 0 90px rgba(32, 64, 255, .8); } }
  |]

-- | fzf-for-js, put into every ready page before 'liveScript'.
fuzzyScript ∷ Text
fuzzyScript =
  $$(bindCode (addDependentFile "vendor/fzf.umd.js" *> liftIO (decodeUtf8 <$> readFileBS "vendor/fzf.umd.js")) liftTyped)

-- | Follows the screen version over server-sent events while the page is visible and swaps the dialog
-- area when it changes, keeping what the user typed and where they scrolled in the same question.
-- Marks a submitted form as pending and flashes the message when a new question arrives.
-- Ranks and highlights the search options with fzf as the user types; the arrow keys move the
-- current option and Enter picks it.
-- Answers a select option by its key badge and the editor by Ctrl+Enter.
-- Lays the options out one per row whenever all of them fit beside the message without scrolling.
liveScript ∷ Text
liveScript =
  [__i|
    const box = () => document.getElementById("dialog");
    let latest = 0, delay = 1000, source = null;
    const arrived = (dialog) => {
      const question = dialog.dataset.question;
      try {
        if (!question || question === sessionStorage.getItem("dialog-question")) return;
        sessionStorage.setItem("dialog-question", question);
      } catch { return; }
      dialog.querySelector("[id=dialog-message]")?.classList.add("arrived");
    };
    let finder = null, finderBox = null, ranked = [], current = 0, marked = new Map();
    const setLabel = (button, positions) => {
      for (const node of [...button.childNodes]) if (!node.classList?.contains("key-badge")) node.remove();
      const chars = button.value.normalize().split("");
      let text = "", highlighted = false;
      const flush = () => {
        if (!text) return;
        button.append(highlighted ? Object.assign(document.createElement("mark"), { textContent: text }) : document.createTextNode(text));
        text = "";
      };
      chars.forEach((char, index) => {
        const on = positions.has(index);
        if (on !== highlighted) { flush(); highlighted = on; }
        text += char;
      });
      flush();
    };
    const setCurrent = (index) => {
      ranked[current]?.classList.remove("current");
      current = Math.max(0, Math.min(index, ranked.length - 1));
      const button = ranked[current];
      if (!button) return;
      button.classList.add("current");
      button.scrollIntoView({ block: "nearest" });
    };
    const filterOptions = (kept) => {
      const filter = document.getElementById("dialog-filter");
      const options = document.getElementById("dialog-options");
      if (!filter || !options) return;
      const buttons = [...options.querySelectorAll(":scope > button")];
      if (finderBox !== options) {
        finder = new fzf.Fzf(buttons, { selector: (button) => button.value, casing: "case-insensitive" });
        finderBox = options;
        marked = new Map();
      }
      ranked[current]?.classList.remove("current");
      const q = filter.value;
      if (q === "") {
        for (const button of marked.keys()) setLabel(button, new Set());
        marked = new Map();
        for (const button of buttons) { button.hidden = false; button.style.order = ""; }
        ranked = buttons;
      } else {
        const entries = finder.find(q);
        for (const button of buttons) { button.hidden = true; button.style.order = ""; }
        const next = new Map(entries.map((entry) => [entry.item, [...entry.positions].join()]));
        for (const button of marked.keys()) if (!next.has(button)) setLabel(button, new Set());
        entries.forEach((entry, rank) => {
          const button = entry.item;
          button.hidden = false;
          button.style.order = rank;
          if (next.get(button) !== marked.get(button)) setLabel(button, entry.positions);
        });
        marked = next;
        ranked = entries.map((entry) => entry.item);
      }
      setCurrent(Math.max(0, ranked.findIndex((button) => button.value === kept)));
    };
    const stackOptions = () => {
      const options = document.getElementById("dialog-options");
      const body = document.getElementById("dialog-body");
      const message = document.getElementById("dialog-message");
      const form = document.getElementById("dialog-form");
      if (!options || !body || !message || !form) return;
      const hidden = [...options.children].filter((button) => button.hidden);
      for (const button of hidden) button.hidden = false;
      options.classList.add("stacked");
      const style = getComputedStyle(body);
      const available = body.clientHeight - parseFloat(style.paddingTop) - parseFloat(style.paddingBottom);
      const needed = message.scrollHeight + message.offsetHeight - message.clientHeight + parseFloat(style.rowGap) + form.scrollHeight;
      options.classList.toggle("stacked", needed <= available + 1);
      for (const button of hidden) button.hidden = true;
    };
    addEventListener("resize", stackOptions);
    document.fonts?.ready.then(stackOptions);
    document.addEventListener("input", (event) => { if (event.target.id === "dialog-filter") filterOptions(); });
    document.addEventListener("keydown", (event) => {
      if (event.isComposing || event.target.id !== "dialog-filter") return;
      if (event.key === "ArrowDown" || event.key === "ArrowUp") {
        event.preventDefault();
        setCurrent(current + (event.key === "ArrowDown" ? 1 : -1));
      } else if (event.key === "Enter") {
        event.preventDefault();
        const button = ranked[current];
        if (button) button.form.requestSubmit(button);
      }
    });
    document.addEventListener("keydown", (event) => {
      if (event.isComposing || event.defaultPrevented || document.querySelector("\#dialog-form.pending")) return;
      const target = event.target;
      if (event.key === "Enter" && (event.ctrlKey || event.metaKey) && target.tagName === "TEXTAREA") {
        event.preventDefault();
        target.form.requestSubmit(target.form.querySelector("button[type=submit]"));
        return;
      }
      if (event.key.length !== 1 || event.ctrlKey || event.altKey || event.metaKey || target.matches("input, textarea")) return;
      const key = event.key.toLowerCase();
      const button = [...document.querySelectorAll("\#dialog-options > button[data-key]")].find((b) => b.dataset.key.toLowerCase() === key);
      if (!button) return;
      event.preventDefault();
      button.form.requestSubmit(button);
    });
    const refresh = async (version) => {
      if (version === box().dataset.version) return;
      const mine = ++latest;
      const response = await fetch("/dialog" + location.search, { cache: "no-store" });
      if (!response.ok) return;
      const holder = document.createElement("div");
      holder.innerHTML = await response.text();
      const old = box(), next = holder.firstElementChild;
      if (mine !== latest || next?.id !== "dialog" || old.querySelector("form.pending")) return;
      const same = next.dataset.question !== "" && next.dataset.question === old.dataset.question;
      const kept = same ? ranked[current]?.value : undefined;
      const active = document.activeElement;
      const scrolled = document.getElementById("dialog-options")?.scrollTop;
      if (same)
        for (const id of ["dialog-filter", "dialog-answer"]) {
          const from = document.getElementById(id), to = next.querySelector("[id=" + id + "]");
          if (from && to && from.value !== from.defaultValue) to.value = from.value;
        }
      old.replaceWith(next);
      arrived(next);
      stackOptions();
      filterOptions(kept);
      if (same && scrolled) { const options = document.getElementById("dialog-options"); if (options) options.scrollTop = scrolled; }
      if (!same) next.querySelector("[autofocus]")?.focus();
      else if (active?.id) {
        const field = document.getElementById(active.id);
        field?.focus();
        if (active.selectionStart != null) field?.setSelectionRange?.(active.selectionStart, active.selectionEnd);
      }
    };
    const listen = () => {
      if (document.hidden || (source && source.readyState !== EventSource.CLOSED)) return;
      const current = new EventSource("/events");
      source = current;
      current.onopen = () => { delay = 1000; };
      current.onmessage = (event) => refresh(event.data);
      current.onerror = () => {
        if (current.readyState !== EventSource.CLOSED) return;
        setTimeout(listen, delay);
        delay = Math.min(delay * 2, 30000);
      };
    };
    document.addEventListener("visibilitychange", () => {
      if (document.hidden) source?.close();
      else listen();
    });
    if (navigator.vibrate) document.addEventListener("click", (event) => { if (event.target.closest?.("\#dialog :is(button, a)")) navigator.vibrate(10); });
    document.addEventListener("submit", (event) => {
      const form = event.target;
      if (form.id !== "dialog-form") return;
      event.submitter?.classList.add("submitting");
      form.classList.add("pending");
      form.inert = true;
    });
    addEventListener("pageshow", (event) => {
      if (!event.persisted) return;
      const form = document.getElementById("dialog-form");
      if (!form) return;
      form.inert = false;
      form.classList.remove("pending");
      form.querySelector(".submitting")?.classList.remove("submitting");
    });
    arrived(box());
    stackOptions();
    filterOptions();
    listen();
  |]

css ∷ Text
css = $$(bindCode createCss liftTyped)
