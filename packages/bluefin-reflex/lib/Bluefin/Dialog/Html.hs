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
import Control.Concurrent.STM (registerDelay, retry)
import Data.List (lookup)
import Data.String.Interpolate (__i)
import Data.Text qualified as Text
import Language.Haskell.TH (bindCode)
import Language.Haskell.TH.Syntax (liftTyped)
import Lucid
  ( Html
  , action_
  , autofocus_
  , base_
  , button_
  , charset_
  , class_
  , content_
  , data_
  , datalist_
  , div_
  , doctypehtml_
  , form_
  , head_
  , href_
  , id_
  , input_
  , link_
  , meta_
  , method_
  , name_
  , option_
  , pre_
  , rel_
  , renderBS
  , script_
  , style_
  , target_
  , textarea_
  , toHtml
  , toHtmlRaw
  , type_
  , value_
  )
import Lucid.Base (Attributes, makeAttributes)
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
  screen ← newTVarIO (MkScreen 0 Nothing Nothing 0 Nothing)
  pending ← newTVarIO Nothing
  let settings = Warp.setHost "127.0.0.1" (Warp.setPort port Warp.defaultSettings)
  race_ (Warp.runSettings settings (application screen)) $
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
  rendered ← typstHTML p.msg
  (msg ∷ Html ()) ← case rendered of
    Right html → pure $ div_ [class_ "p-2 max-lg:text-xs"] (toHtmlRaw (bodyContent html))
    Left _ → do
      plain ← typstPlain p.msg
      pure $ pre_ [class_ "p-2 max-lg:text-xs"] (toHtml (fromMaybe p.msg plain))
  pure case input of
    InputSelect →
      MkPage
        { question = n
        , msg
        , controls = \_ → optionButtons (fst <$> toList p.opts)
        , answer = choose p.opts fire
        }
    InputSearch →
      MkPage
        { question = n
        , msg
        , controls = \q → do
            input_ [id_ "dialog-filter", name_ "q", value_ q, autofocus_, class_ inputClasses]
            button_ [type_ "submit", formMethod "get", class_ buttonClasses] "Suchen"
            optionButtons (filter (matches q) (fst <$> toList p.opts))
        , answer = choose p.opts fire
        }
    InputText →
      let (initial, suggestions) = p.opts
       in MkPage
            { question = n
            , msg
            , controls = \_ → do
                datalist_ [id_ "dialog-suggestions"] $ forM_ suggestions \s → option_ [value_ s] ""
                input_
                  [ id_ "dialog-answer"
                  , name_ "answer"
                  , value_ initial
                  , makeAttributes "list" "dialog-suggestions"
                  , autofocus_
                  , class_ inputClasses
                  ]
                button_ [type_ "submit", class_ buttonClasses] "OK"
                button_ [type_ "submit", name_ "back", class_ buttonClasses] "Zurück"
            , answer = \fields →
                if isJust (lookup "back" fields)
                  then Accepted (fire Nothing)
                  else maybe Unfit (Accepted . fire . Just) (lookup "answer" fields)
            }
    InputEditor →
      MkPage
        { question = n
        , msg
        , controls = \_ → do
            textarea_
              [ id_ "dialog-answer"
              , name_ "answer"
              , class_ "font-mono border w-full h-[70vh] p-2 m-1 max-lg:text-xs focus:bg-purple-100"
              ]
              (toHtml p.opts)
            button_ [type_ "submit", class_ buttonClasses] "OK"
        , answer = \fields →
            maybe Unfit (Accepted . fire . Text.replace "\r\n" "\n") (lookup "answer" fields)
        }
 where
  matches q label = Text.toLower q `Text.isInfixOf` Text.toLower label
  optionButtons ∷ [Text] → Html ()
  optionButtons labels =
    div_ [id_ "dialog-options"] $
      forM_ labels \label → button_ [type_ "submit", name_ "choice", value_ label, class_ buttonClasses] (toHtml label)

-- | Map the submitted option label back to its value, matching the first option
-- with that label.
choose ∷ Seq (Text, a) → (a → IO ()) → [(Text, Text)] → Reply
choose opts fire fields = case lookup "choice" fields of
  Nothing → Unfit
  Just label → maybe Vanished (Accepted . fire) (lookup label (toList opts))

buttonClasses, inputClasses ∷ Text
buttonClasses = "lg:p-0.5 lg:px-2 p-3 px-5 m-1 bg-blue-100 active:bg-purple-100"
inputClasses = "lg:p-0.5 lg:px-2 p-3 px-5 m-1 bg-blue-100 focus:bg-purple-100"

formMethod ∷ Text → Attributes
formMethod = makeAttributes "formmethod"

application ∷ TVar Screen → Application
application screen = \req respond → case (requestMethod req, pathInfo req) of
  ("GET", []) → do
    shown ← awaitPage True
    respond . html $ case shown of
      Right (v, p, r) → layout True (notice r <> dialog v (Just p) (query req))
      Left v → layout False (dialog v Nothing "")
  ("GET", ["dialog"]) → do
    shown ← awaitPage False
    respond . html $ case shown of
      Right (v, p, _) → dialog v (Just p) (query req)
      Left v → dialog v Nothing ""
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
              Just v → write (fromString ("data: " <> show v <> "\n\n")) *> flush *> loop v
              Nothing → write ": \n\n" *> flush *> loop seen
       in loop (-1)
  ("POST", []) → do
    body ← strictRequestBody req
    let fields = [(decodeUtf8 k, decodeUtf8 v) | (k, v) ← parseSimpleQuery (toStrict body)]
    join (atomically (post screen fields))
    respond (responseLBS status303 [(hLocation, "/")] "")
  (_, []) → respond (responseLBS status405 [] "")
  _ → respond (responseLBS status404 [] "")
 where
  html = responseLBS status200 [(hContentType, "text/html; charset=utf-8"), (hCacheControl, "no-store")] . renderBS
  query req = maybe "" decodeUtf8 (join (lookup "q" (queryString req)))
  awaitPage clearRejected = do
    timeout ← registerDelay 20_000_000
    atomically do
      s ← readTVar screen
      case s.page of
        Just p → do
          when clearRejected $
            writeTVar
              screen
              (MkScreen{asked = s.asked, question = s.question, page = s.page, version = s.version, rejected = Nothing})
          pure (Right (s.version, p, s.rejected))
        Nothing → do
          expired ← readTVar timeout
          if expired then pure (Left s.version) else retry

-- | Deliver the answer of a form if it answers the open question, and otherwise
-- record it as stale. Returns the delivery to run outside the transaction.
post ∷ TVar Screen → [(Text, Text)] → STM (IO ())
post screen fields = do
  s ← readTVar screen
  let discarded = viaNonEmpty head (filter (not . Text.null) (mapMaybe (`lookup` fields) ["answer", "q"]))
      reject = do
        writeTVar
          screen
          ( MkScreen
              { asked = s.asked
              , question = s.question
              , page = s.page
              , version = s.version
              , rejected = Just (MkRejected discarded)
              }
          )
        pure pass
  case (readMaybe . toString =<< lookup "question" fields, s.page) of
    (Just n, Just p) | s.question == Just (n ∷ Int) → case p.answer fields of
      Accepted deliver → writeTVar screen (reshown s Nothing Nothing) $> deliver
      Unfit → pure pass
      Vanished → reject
    _ → reject

-- | The dialog area of a page.
dialog ∷ Int → Maybe Page → Text → Html ()
dialog v = \mp q → case mp of
  Just p →
    div_ [id_ "dialog", data_ "question" (show p.question), data_ "version" (show v)] do
      p.msg
      form_ [id_ "dialog-form", method_ "post", action_ "/", target_ "_self"] do
        input_ [type_ "hidden", name_ "question", value_ (show p.question)]
        p.controls q
  Nothing → div_ [id_ "dialog", data_ "question" "", data_ "version" (show v)] "Einen Moment …"

notice ∷ Maybe Rejected → Html ()
notice = \case
  Nothing → pass
  Just r → div_ [class_ "p-2 max-lg:text-xs"] do
    "Veraltetes Formular verworfen"
    forM_ r.discarded \t →
      textarea_
        [makeAttributes "readonly" "", class_ "font-mono border w-full p-2 m-1 max-lg:text-xs focus:bg-purple-100"]
        (toHtml t)

-- | A whole page. Without a rendered question it asks the browser to retry.
layout ∷ Bool → Html () → Html ()
layout ready body = doctypehtml_ do
  head_ do
    meta_ [charset_ "utf-8"]
    unless ready $ meta_ [makeAttributes "http-equiv" "refresh", content_ "1"]
    meta_ [name_ "viewport", content_ "width=device-width, initial-scale=1"]
    link_ [rel_ "manifest", href_ "/app.webmanifest"]
    base_ [target_ "_blank"]
    style_ ("html, body { background: #eff1f5; padding: 0; margin: 0; height: 100%; }\n" <> css)
  body
  when ready $ script_ liveScript

-- | Follows the screen version over server-sent events and swaps the dialog
-- area when it changes, keeping what the user typed into the same question.
liveScript ∷ Text
liveScript =
  [__i|
    const box = () => document.getElementById("dialog");
    new EventSource("/events").onmessage = async (event) => {
      if (event.data === box().dataset.version) return;
      const response = await fetch("/dialog" + location.search, { cache: "no-store" });
      const holder = document.createElement("div");
      holder.innerHTML = await response.text();
      const old = box(), next = holder.firstElementChild;
      if (+next.dataset.version < +old.dataset.version) return;
      const same = next.dataset.question !== "" && next.dataset.question === old.dataset.question;
      const active = document.activeElement;
      if (same)
        for (const id of ["dialog-filter", "dialog-answer"]) {
          const from = document.getElementById(id), to = next.querySelector("[id=" + id + "]");
          if (from && to && from.value !== from.defaultValue) to.value = from.value;
        }
      old.replaceWith(next);
      if (same && active?.id) {
        const field = document.getElementById(active.id);
        field?.focus();
        if (active.selectionStart != null) field?.setSelectionRange?.(active.selectionStart, active.selectionEnd);
      }
    };
  |]

css ∷ Text
css = $$(bindCode createCss liftTyped)
