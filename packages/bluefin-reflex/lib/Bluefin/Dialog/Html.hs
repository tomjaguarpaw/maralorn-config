module Bluefin.Dialog.Html (runHtmlDialog) where

import Bluefin.Compound (Handle)
import Bluefin.Dialog
import Bluefin.Dialog.Definition (Input (..))
import Bluefin.Dialog.ReflexDom.TH (createCss)
import Bluefin.Eff
import Bluefin.IO
import Bluefin.Internal qualified as Internal
import Bluefin.Reflex (ReflexAction (MkReflexAction), performEffEvent, reflex, withReflex)
import Bluefin.Reflex.Headless (runReflexHeadless)
import Bluefin.Reflex.Widget (Widget (..), hideOnFire, runWidget')
import Control.Arrow.Operational (runKleisliProgram)
import Control.Concurrent.Async (race_)
import Control.Concurrent.STM (registerDelay, retry, stateTVar)
import Data.List (lookup)
import Data.String.Interpolate (__i)
import Data.Text qualified as Text
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Data.Time.LocalTime (getZonedTime)
import Language.Haskell.TH (bindCode)
import Language.Haskell.TH.Syntax (liftTyped)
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
import Typst (bodyContent, typstHTML, typstPlain)

-- | Serve the dialog as HTML pages on 127.0.0.1 at the given port. Every browser
-- sees and answers the same, single running dialog; open pages follow prompt
-- updates live. Returns when the dialog ends.
runHtmlDialog
  ∷ ∀ es
   . IOE es
  → Int
  -- ^ Port.
  → (∀ t. Reflex.Reflex t ⇒ App es t)
  → Eff es ()
runHtmlDialog io = \port app → effIO io do
  boot ← (\t → show (round (t * 1_000_000) ∷ Integer)) <$> getPOSIXTime
  screen ← newTVarIO (MkScreen 0 Nothing Nothing 0 Nothing)
  pending ← newTVarIO Nothing
  let settings = Warp.setHost "127.0.0.1" (Warp.setPort port Warp.defaultSettings)
  race_ (Warp.runSettings settings (application boot screen)) $
    race_ (renderLoop screen pending) $
      -- TODO: Get rid of this unsafeUnEff
      Internal.unsafeUnEff $ runReflexHeadless \r →
        let MkReflexAction act = runWidget' (runApp io screen pending app)
         in runEffReader r act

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
  compiled ← typstHTML p.msg
  (msg ∷ Html ()) ← case compiled of
    Right html → pure $ div_ [class_ "px-3 py-2 text-[18px] lg:text-[16px] break-words"] (toHtmlRaw (bodyContent html))
    Left _ → do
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
        , controls = \_ → optionButtons (const True) (fst <$> toList p.opts)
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
            optionButtons (matches q) (fst <$> toList p.opts)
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
              , class_
                  "flex-1 min-h-0 p-3 text-base resize-none bg-[#f8fafc] text-[#0b1422] border-t-2 border-[#6f8cff] focus:outline focus:outline-2 focus:outline-[#9fb4ff]"
              ]
              (toHtml p.opts)
            div_ [class_ "flex shrink-0"] $
              button_ [type_ "submit", class_ (choiceClasses <> " flex-1 " <> segmentClasses 1 0)] "OK"
        , answer = \fields →
            maybe Unfit (Accepted . fire . Text.replace "\r\n" "\n") (lookup "answer" fields)
        }
 where
  matches q label = Text.toLower q `Text.isInfixOf` Text.toLower label
  optionButtons ∷ (Text → Bool) → [Text] → Html ()
  optionButtons shown labels =
    div_
      [ id_ "dialog-options"
      , class_
          "grid grid-cols-2 sm:grid-cols-3 lg:grid-cols-6 auto-rows-[minmax(4rem,auto)] gap-x-[3px] gap-y-[6px] min-h-0 overflow-y-auto"
      ]
      $ forM_ (zip [0 ..] labels) \(i, label) →
        button_
          ( [type_ "submit", name_ "choice", value_ label, class_ (choiceClasses <> " " <> segmentClasses (length labels) i)]
              <> [hidden_ "" | not (shown label)]
          )
          (toHtml label)

-- | Map the submitted option label back to its value, matching the first option
-- with that label.
choose ∷ Seq (Text, a) → (a → IO ()) → [(Text, Text)] → Reply
choose opts fire fields = case lookup "choice" fields of
  Nothing → Unfit
  Just label → maybe Vanished (Accepted . fire) (lookup (Text.replace "\r\n" "\n" label) (toList opts))

-- | The look shared by all buttons: one segment of an LCARS bar with its label in small caps.
-- The caller adds 'segmentClasses' and its sizing.
choiceClasses ∷ Text
choiceClasses =
  "flex items-center justify-end min-h-[4rem] px-3 py-1 text-right [overflow-wrap:anywhere] hyphens-auto text-base font-bold [font-variant:small-caps] tracking-[1.5px] active:bg-[#9fb4ff] active:text-[#070d18] focus-visible:outline focus-visible:outline-2 focus-visible:outline-[#9fb4ff] focus-visible:outline-offset-[-2px]"

-- | Colour and rounding of button @i@ of @total@ laid out in rows of 2, of 3 from @sm@ and of 6
-- from @lg@ on: rows alternate between the two signal blues and the last button of a row gets the
-- rounded cap.
segmentClasses ∷ Int → Int → Text
segmentClasses total i =
  unwords
    [ if even (i `div` 2) then "bg-[#2040ff] text-[#f4f8ff]" else "bg-[#6f8cff] text-[#070d18]"
    , if even (i `div` 3) then "sm:bg-[#2040ff] sm:text-[#f4f8ff]" else "sm:bg-[#6f8cff] sm:text-[#070d18]"
    , if even (i `div` 6) then "lg:bg-[#2040ff] lg:text-[#f4f8ff]" else "lg:bg-[#6f8cff] lg:text-[#070d18]"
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

application ∷ Text → TVar Screen → Application
application boot screen = \req respond → case (requestMethod req, pathInfo req) of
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
      let loop seen = do
            timeout ← registerDelay 20_000_000
            changed ← atomically do
              v ← (.version) <$> readTVar screen
              if v /= seen
                then pure (Just v)
                else readTVar timeout >>= bool retry (pure Nothing)
            case changed of
              Just v → write (fromString ("data: " <> toString (wireId boot v) <> "\n\n")) *> flush *> loop v
              Nothing → write ": \n\n" *> flush *> loop seen
       in loop (-1)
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
        div_ [id_ "dialog-elbow", class_ "w-[36px] max-lg:w-3 shrink-0 bg-[#2040ff] rounded-tl-[16px] rounded-bl-[14px]"] ""
        div_ [class_ "flex flex-col flex-1 min-w-0"] do
          div_ [class_ "flex shrink-0 gap-[6px] h-[26px] max-lg:h-4"] do
            div_ [id_ "dialog-band", class_ "flex-1 bg-[#2040ff]"] $ span_ [id_ "dialog-time"] (toHtml p.rendered)
            div_ [id_ "dialog-cap", class_ "w-[26px] max-lg:w-4 bg-[#6f8cff] rounded-r-full"] ""
          div_ [id_ "dialog-body", class_ "flex flex-col flex-1 min-h-0 gap-[6px] pt-[8px] pl-[6px]"] do
            div_
              [ id_ "dialog-message"
              , class_
                  "flex-1 min-h-0 overflow-y-auto bg-[#e8edf3] border-t-2 border-[#6f8cff] group-has-[textarea]:flex-initial group-has-[textarea]:max-h-[40%]"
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
      meta_ [name_ "theme-color", content_ "#070d18"]
      meta_ [name_ "color-scheme", content_ "dark"]
      link_ [rel_ "manifest", href_ "/app.webmanifest"]
      base_ [target_ "_blank"]
      style_ (css <> pageStyle)
    body_ [class_ "flex flex-col gap-[6px] p-[6px] lg:p-4"] do
      body
      when ready $ script_ liveScript

-- | Plain CSS appended after the Tailwind output so that it wins over preflight.
pageStyle ∷ Text
pageStyle =
  [__i|
    @font-face { font-family: "B612"; font-weight: 400; font-display: swap; src: local("B612 Regular"), local("B612-Regular"), url(/fonts/B612-Regular.ttf); }
    @font-face { font-family: "B612"; font-weight: 700; font-display: swap; src: local("B612 Bold"), local("B612-Bold"), url(/fonts/B612-Bold.ttf); }
    @font-face { font-family: "B612 Mono"; font-weight: 400; font-display: swap; src: local("B612 Mono Regular"), local("B612Mono-Regular"), url(/fonts/B612Mono-Regular.ttf); }
    @font-face { font-family: "B612 Mono"; font-weight: 700; font-display: swap; src: local("B612 Mono Bold"), local("B612Mono-Bold"), url(/fonts/B612Mono-Bold.ttf); }
    @font-face { font-family: "Libertinus Serif"; font-weight: 400; font-display: swap; src: local("Libertinus Serif Regular"), local("LibertinusSerif-Regular"), url(/fonts/libertinus/LibertinusSerif-Regular.otf); }
    @font-face { font-family: "Libertinus Serif"; font-weight: 400; font-style: italic; font-display: swap; src: local("Libertinus Serif Italic"), local("LibertinusSerif-Italic"), url(/fonts/libertinus/LibertinusSerif-Italic.otf); }
    @font-face { font-family: "Libertinus Serif"; font-weight: 700; font-display: swap; src: local("Libertinus Serif Bold"), local("LibertinusSerif-Bold"), url(/fonts/libertinus/LibertinusSerif-Bold.otf); }
    @font-face { font-family: "Libertinus Serif"; font-weight: 700; font-style: italic; font-display: swap; src: local("Libertinus Serif Bold Italic"), local("LibertinusSerif-BoldItalic"), url(/fonts/libertinus/LibertinusSerif-BoldItalic.otf); }
    @font-face { font-family: "Oxanium"; font-weight: 100 900; font-display: swap; src: url("/fonts/google/Oxanium[wght].ttf"); }
    @font-face { font-family: "Saira"; font-weight: 100 900; font-display: swap; src: url("/fonts/google/Saira[wdth,wght].ttf"); }
    @font-face { font-family: "Saira"; font-weight: 100 900; font-style: italic; font-display: swap; src: url("/fonts/google/Saira-Italic[wdth,wght].ttf"); }
    html { background: \#070d18; color: \#0b1422; overscroll-behavior: none; -webkit-tap-highlight-color: transparent; }
    * { touch-action: manipulation; }
    html, body { margin: 0; height: 100%; }
    body { font-family: "B612", "DejaVu Sans", sans-serif; }
    \#dialog-message { font-family: "Libertinus Serif", serif; }
    \#dialog-body { background: radial-gradient(circle at 100% 100%, transparent 8px, \#2040ff 8.5px) left top / 8px 8px no-repeat; }
    \#dialog-band { position: relative; }
    \#dialog-time { position: absolute; right: 10px; top: 50%; transform: translateY(-50%); font: 700 11px/1 "Oxanium", sans-serif; letter-spacing: 1.5px; color: rgba(240, 244, 255, .92); }
    @media (max-width: 1023.98px) { \#dialog-time { right: 6px; } }
    \#dialog-message a { color: \#1830c0; text-decoration: underline; text-decoration-thickness: 1px; text-underline-offset: 2px; border-radius: 2px; }
    \#dialog-message a:hover { text-decoration-thickness: 2px; }
    \#dialog-message a:active { background-color: \#9fb4ff; color: \#070d18; }
    \#dialog-message a:focus-visible { outline: 2px solid \#9fb4ff; outline-offset: 1px; }
    \#dialog-options > [hidden] { display: none; }
    pre, textarea { font-family: "B612 Mono", "DejaVu Sans Mono", monospace; }
    @keyframes dialog-arrive { from { background-color: \#9fb4ff; } }
    .arrived { animation: dialog-arrive 450ms ease-out; }
    form.pending :is(button, input, textarea) { opacity: .4; }
    form.pending .submitting { opacity: 1; animation: dialog-pulse 700ms ease-in-out infinite alternate; }
    @keyframes dialog-pulse { to { background-color: \#9fb4ff; } }
    @media (prefers-reduced-motion: reduce) { form.pending .submitting { animation: none; background-color: \#9fb4ff; } }
  |]

-- | Follows the screen version over server-sent events and swaps the dialog
-- area when it changes, keeping what the user typed and where they scrolled in the same question.
-- Marks a submitted form as pending and flashes the message when a new question arrives.
-- Filters the search options as the user types; Enter picks the first one shown.
liveScript ∷ Text
liveScript =
  [__i|
    const box = () => document.getElementById("dialog");
    let latest = 0, delay = 1000;
    const arrived = (dialog) => {
      const question = dialog.dataset.question;
      try {
        if (!question || question === sessionStorage.getItem("dialog-question")) return;
        sessionStorage.setItem("dialog-question", question);
      } catch { return; }
      dialog.querySelector("[id=dialog-message]")?.classList.add("arrived");
    };
    const filterOptions = () => {
      const filter = document.getElementById("dialog-filter");
      if (!filter) return;
      const q = filter.value.toLowerCase();
      for (const option of document.querySelectorAll("\#dialog-options > button")) option.hidden = !option.value.toLowerCase().includes(q);
    };
    document.addEventListener("input", (event) => { if (event.target.id === "dialog-filter") filterOptions(); });
    document.addEventListener("keydown", (event) => {
      if (event.key !== "Enter" || event.isComposing || event.target.id !== "dialog-filter") return;
      event.preventDefault();
      const top = document.querySelector("\#dialog-options > button:not([hidden])");
      if (top) top.form.requestSubmit(top);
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
      const active = document.activeElement;
      const scrolled = document.getElementById("dialog-options")?.scrollTop;
      if (same)
        for (const id of ["dialog-filter", "dialog-answer"]) {
          const from = document.getElementById(id), to = next.querySelector("[id=" + id + "]");
          if (from && to && from.value !== from.defaultValue) to.value = from.value;
        }
      old.replaceWith(next);
      arrived(next);
      filterOptions();
      if (same && scrolled) { const options = document.getElementById("dialog-options"); if (options) options.scrollTop = scrolled; }
      if (!same) next.querySelector("[autofocus]")?.focus();
      else if (active?.id) {
        const field = document.getElementById(active.id);
        field?.focus();
        if (active.selectionStart != null) field?.setSelectionRange?.(active.selectionStart, active.selectionEnd);
      }
    };
    const listen = () => {
      const source = new EventSource("/events");
      source.onopen = () => { delay = 1000; };
      source.onmessage = (event) => refresh(event.data);
      source.onerror = () => {
        if (source.readyState !== EventSource.CLOSED) return;
        setTimeout(listen, delay);
        delay = Math.min(delay * 2, 30000);
      };
    };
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
    listen();
  |]

css ∷ Text
css = $$(bindCode createCss liftTyped)
