-- | The day plan in inbox: the main menu's summary with “what now”, editing a day block by block,
--   creating a todo, and planning an item. Every edit re-reads the day file and is written at once, so hand edits and syncs in
--   between are respected.
module Inbox.DayPlan (dayMenu, editPlan, newTodo, planAction, issueLabel) where

import Data.Sequence qualified as Seq
import Data.Text qualified as Text
import Data.Time
  ( Day
  , DayOfWeek (..)
  , TimeOfDay
  , addDays
  , dayOfWeek
  , defaultTimeLocale
  , diffDays
  , formatTime
  , getZonedTime
  , localDay
  , zonedTimeToLocalTime
  )
import Inbox (Action (..), Focus (..), Menu (..), MenuEntry (..), Queue (..), attempt, parseDay, plainTypst, typstText)
import Network.Wreq (Options)
import Relude
import StatusScript.DayPlan
import StatusScript.DayPlan.Files (Config (..), dayPath, plannedDays, readDay, readTemplates, writeDay)
import StatusScript.DayPlan.Live (Agenda (..), ChecklistRef (..), OpenItem (..), currentAgenda, renderProblem)
import StatusScript.DayPlan.Syntax (entryRef, parseIssueRef, parseWindow, weekdayNames, windowText)
import StatusScript.Modules.GitHub (FoundIssue (..), getToken, openIssueTitle, searchIssues)
import StatusScript.Modules.Habitica (Todo (..), completeTodo, fetchTodos, habiticaOptions, tickChecklistItem)
import Vikunja
  ( Bucket (..)
  , Project (..)
  , Task (..)
  , View (..)
  , defaultKanban
  , defaultProject
  , fetchOpenTasks
  , scheduleBucketNames
  )
import Vikunja qualified

-- | The main menu: the plan's “what now” and “what next” as summary, then the actions, among them marking “what now” done where it comes from.
dayMenu ∷ Options → Config → IO [Queue] → IO Menu
dayMenu opts cfg queues = do
  agenda ← attempt (currentAgenda cfg)
  names ← either (const []) (fmap (.name)) <$> attempt queues
  let summary = either plainTypst agendaSummary agenda
      now = listToMaybe . (.now) =<< rightToMaybe agenda
      tick checklist = do
        options ← habiticaOptions cfg.habiticaUserId
        tickChecklistItem options checklist.task checklist.item
      focus = do
        item ← now
        checklist ← item.checklist
        guard (checklist.text `elem` names)
        pure (item.title, WorkOn MkFocus{queue = checklist.text, finish = tick checklist})
      done = do
        item ← now
        finish ← case item.checklist of
          Just checklist → Just (tick checklist)
          Nothing →
            parseSingle item.key >>= \case
              VikunjaTask n →
                Just (Vikunja.fetchTask opts n >>= traverse_ \(value, task) → Vikunja.ensureChange opts task Vikunja.markDone value)
              HabiticaTodo habiticaId → Just do
                options ← habiticaOptions cfg.habiticaUserId
                completeTodo options habiticaId
              GitHubIssue _ → Nothing
        pure ("Erledigt: " <> item.title, Perform (Act finish))
  pure
    MkMenu
      { summary
      , entries =
          fromList
            ( maybeToList focus
                <> maybeToList done
                <> [ ("Neues Todo", Perform (newTodo opts))
                   , ("Inbox abarbeiten", WorkThrough)
                   , ("Tagesplan bearbeiten", Perform (editPlan opts cfg))
                   ]
            )
      }

agendaSummary ∷ Agenda → Text
agendaSummary agenda = Text.intercalate "\n\n" (catMaybes [Just nowLine, nextBlock, problemBlock])
 where
  nowLine =
    "*Jetzt:* " <> case agenda.now of
      [] → "Nichts geplant"
      item : _ → typstText item.title
  nextBlock = guard (not (null agenda.next)) $> ("*Danach:*\n" <> bullets ((.title) <$> agenda.next))
  problemBlock = guard (not (null agenda.problems)) $> ("*Probleme:*\n" <> bullets agenda.problems)

bullets ∷ [Text] → Text
bullets = Text.intercalate "\n" . fmap (\t → "- " <> typstText t)

-- | Ask for a title and create a task with it in the Vikunja inbox.
newTodo ∷ Options → Action
newTodo opts =
  Ask "Neues Todo" "" \case
    "" → Left "Der Titel darf nicht leer sein."
    title → Right (Act (Vikunja.createTask opts Vikunja.NewTask{title, description = ""}))

-- | “In Tagesplan” for an item: pick a day, then a block of that day or a new one, and append the
--   item. The function builds the action that follows the write, as for the item's other actions;
--   a problem with the edit is shown instead.
planAction ∷ Config → (IO () → Action) → Single → Text → Action
planAction cfg wrap single label = pickDay cfg \day →
  Load do
    (_, plan, _) ← readDay cfg day
    let blockOption (n, block) =
          ( windowLabel block <> " (" <> show (length block.items) <> " Einträge)"
          , Load (planned day (const n))
          )
        newBlockOption = ("Neuer Block", pickWindow \from to → Load (appendBlockTo day from to))
    pure (Choose "In welchen Block?" (fromList ((blockOption <$> zip [0 ..] plan.blocks) <> [newBlockOption])))
 where
  entry = Single single
  cleanLabel = Text.unwords (Text.words label)
  planned day pick = maybe (wrap (pure ())) Display <$> addTo day pick
  addTo day pick =
    edit cfg day \document plan →
      inBlock (pick plan) (\block → Right . addItem block entry cleanLabel) document plan
  appendBlockTo day from to = do
    appendProblem ← edit cfg day \document _ → Right (appendBlock from to document)
    case appendProblem of
      Just problem → pure (Display problem)
      Nothing → planned day \plan → length plan.blocks - 1

editPlan ∷ Options → Config → Action
editPlan opts cfg = pickDay cfg (dayScreen opts cfg)

-- | Today and the next six days, then every later day that has a day file, or a typed date.
pickDay ∷ Config → (Day → Action) → Action
pickDay cfg k = Load do
  today ← localDay . zonedTimeToLocalTime <$> getZonedTime
  planned ← plannedDays cfg
  let days = sortNub ([today .. addDays 6 today] <> filter (>= today) planned)
      label day = case diffDays day today of
        0 → "Heute"
        1 → "Morgen"
        n
          | n < 7 → weekdayName (dayOfWeek day)
          | otherwise → weekdayName (dayOfWeek day) <> " " <> toText (formatTime defaultTimeLocale "%d.%m.%Y" day)
  pure . Choose "Welcher Tag?" . fromList $
    [(label day, k day) | day ← days]
      <> [("Datum eingeben", Ask "Datum (JJJJ-MM-TT)" "" (fmap k . parseDay))]

weekdayName ∷ DayOfWeek → Text
weekdayName = \case
  Monday → "Montag"
  Tuesday → "Dienstag"
  Wednesday → "Mittwoch"
  Thursday → "Donnerstag"
  Friday → "Freitag"
  Saturday → "Samstag"
  Sunday → "Sonntag"

pickWindow ∷ (Maybe TimeOfDay → Maybe TimeOfDay → Action) → Action
pickWindow k =
  Choose
    "Zeitfenster"
    ( fromList
        [ ("Ganzer Tag", k Nothing Nothing)
        ,
          ( "Zeitfenster eingeben"
          , Ask "Zeitfenster (HH:MM-HH:MM, -HH:MM, HH:MM-)" "" \answer →
              maybe (Left "Kein gültiges Zeitfenster.") (Right . uncurry k) (parseWindow answer)
          )
        ]
    )

windowLabel ∷ Block → Text
windowLabel block
  | isNothing block.from && isNothing block.to = "Ganzer Tag"
  | otherwise = windowText block.from block.to

itemLabel ∷ PlannedItem → Text
itemLabel item = if Text.null item.label then entryRef item.entry else item.label

-- | Re-read the day and apply the edit to what was read; the message when it does not apply.
edit ∷ Config → Day → (Document → DayPlan → Either Text Document) → IO (Maybe Text)
edit cfg day change = do
  (document, plan, _) ← readDay cfg day
  case change document plan of
    Left err → pure (Just err)
    Right changed → Nothing <$ writeDay cfg day changed

-- | Edit, then continue with the screen, or show why the edit does not apply.
editThen ∷ Config → Day → (Document → DayPlan → Either Text Document) → Action → Action
editThen cfg day change next = Load (maybe next Display <$> edit cfg day change)

-- | An edit of the block at the index, as found in the freshly read plan.
inBlock ∷ Int → (Block → Document → Either Text Document) → Document → DayPlan → Either Text Document
inBlock n change document plan = case plan.blocks !!? n of
  Nothing → Left "Block nicht mehr vorhanden."
  Just block → change block document

-- | An edit of the item at the index in the block at the index, if it still is the same entry.
inItem
  ∷ Int → Int → Entry → (Block → PlannedItem → Document → Document) → Document → DayPlan → Either Text Document
inItem n i entry change = inBlock n \block document → case block.items !!? i of
  Just item | item.entry == entry → Right (change block item document)
  _ → Left "Eintrag nicht mehr vorhanden."

-- | The day: template, blocks and problems, re-read each time it is shown.
dayScreen ∷ Options → Config → Day → Action
dayScreen opts cfg day = Load do
  (templates, templateProblems) ← readTemplates cfg
  (_, plan, dayProblems) ← readDay cfg day
  let (used, chosenProblems) = dayTemplate (dayPath cfg day) templates day plan
      suggested = suggestedTemplate templates day
      problems = renderProblem <$> templateProblems <> dayProblems <> chosenProblems
      templateLine = case used of
        Nothing → "keine"
        Just t
          | plan.template == Just t.name → t.name
          | otherwise → t.name <> " (Vorschlag)"
      blockLines = [windowLabel b <> ": " <> Text.intercalate ", " (itemLabel <$> b.items) | b ← plan.blocks]
      weekday = maybe "" fst (find ((== dayOfWeek day) . snd) weekdayNames)
      heading = Text.unwords [weekday, toText (formatTime defaultTimeLocale "%d.%m.%Y" day)]
      prompt =
        Text.intercalate
          "\n\n"
          ( ["*Tagesplan " <> typstText heading <> "*", "Vorlage: " <> typstText templateLine]
              <> [bullets blockLines | not (null blockLines)]
              <> ["*Probleme:*\n" <> bullets problems | not (null problems)]
          )
      back = dayScreen opts cfg day
      templateOption t =
        let isSuggested = ((.name) <$> suggested) == Just t.name
         in ( t.name <> if isSuggested then " (Vorschlag)" else ""
            , editThen cfg day (\document _ → Right (chooseTemplate t.name document)) back
            )
      ordered = maybe templates (\s → s : filter (\t → t.name /= s.name) templates) suggested
      blockOption (n, b) =
        (windowLabel b <> " (" <> show (length b.items) <> " Einträge)", blockScreen opts cfg day n)
  pure . Choose prompt . fromList $
    [("Vorlage wählen", Choose "Vorlage wählen" (fromList (templateOption <$> ordered))) | not (null templates)]
      <> (blockOption <$> zip [0 ..] plan.blocks)
      <> [ ("Neuer Block", pickWindow (newBlock opts cfg day))
         , ("Fertig", Act pass)
         ]

newBlock ∷ Options → Config → Day → Maybe TimeOfDay → Maybe TimeOfDay → Action
newBlock opts cfg day from to =
  Load do
    problem ← edit cfg day \document _ → Right (appendBlock from to document)
    (_, plan, _) ← readDay cfg day
    pure (maybe (blockScreen opts cfg day (length plan.blocks - 1)) Display problem)

-- | One block with its items, re-read each time it is shown.
blockScreen ∷ Options → Config → Day → Int → Action
blockScreen opts cfg day n = Load do
  (_, plan, _) ← readDay cfg day
  pure case plan.blocks !!? n of
    Nothing → Display "Block nicht mehr vorhanden."
    Just block →
      let prompt =
            "*"
              <> typstText (windowLabel block)
              <> "*\n\n"
              <> if null block.items then "Keine Einträge." else bullets (itemLabel <$> block.items)
          itemOption (i, item) = (itemLabel item, itemScreen opts cfg day n i item.entry)
       in Choose prompt . fromList $
            [("Hinzufügen", addSource opts cfg day n)]
              <> (itemOption <$> zip [0 ..] block.items)
              <> [ ("Block löschen", Choose "Block wirklich löschen?" (one ("Löschen", deleteBlock opts cfg day n)))
                 , ("Zurück zum Tag", dayScreen opts cfg day)
                 ]

deleteBlock ∷ Options → Config → Day → Int → Action
deleteBlock opts cfg day n =
  editThen cfg day (inBlock n \block document → Right (removeBlock block document)) (dayScreen opts cfg day)

-- | One item among its block's items, re-read each time it is shown.
itemScreen ∷ Options → Config → Day → Int → Int → Entry → Action
itemScreen opts cfg day n i entry = Load do
  (_, plan, _) ← readDay cfg day
  pure case plan.blocks !!? n of
    Just block
      | Just item ← block.items !!? i
      , item.entry == entry →
          let marked j other
                | j == i = "- *" <> typstText (itemLabel other) <> "*"
                | otherwise = "- " <> typstText (itemLabel other)
              prompt =
                "*"
                  <> typstText (windowLabel block)
                  <> "*\n\n"
                  <> Text.intercalate "\n" (zipWith marked [0 ∷ Int ..] block.items)
              lastIndex = length block.items - 1
              move j = change (\b _ → moveItem b i j) (itemScreen opts cfg day n (max 0 (min lastIndex j)) entry)
           in Choose prompt . fromList $
                [ ("Ganz nach oben", move 0)
                , ("Eins hoch", move (i - 1))
                , ("Eins runter", move (i + 1))
                , ("Ganz nach unten", move lastIndex)
                , ("Entfernen", change (\_ planned document → removeItem planned document) back)
                , ("Zurück zum Block", back)
                ]
    _ → Display "Eintrag nicht mehr vorhanden."
 where
  back = blockScreen opts cfg day n
  change f next = Load do
    (_, before, _) ← readDay cfg day
    problem ← edit cfg day (inItem n i entry f)
    (_, after, _) ← readDay cfg day
    let window = fmap \block → (block.from, block.to)
        sameBlock = length before.blocks == length after.blocks && window (before.blocks !!? n) == window (after.blocks !!? n)
    pure $ case problem of
      Just err → Display err
      Nothing | sameBlock → next
      Nothing → dayScreen opts cfg day

addSource ∷ Options → Config → Day → Int → Action
addSource opts cfg day n =
  Choose
    "Was hinzufügen?"
    ( fromList
        [
          ( "Vikunja-Aufgabe"
          , Search "Vikunja-Aufgabe" (fmap (\t → (t.title, add (Single (VikunjaTask t.id)) t.title)) <$> fetchOpenTasks opts)
          )
        ,
          ( "Vikunja-Spalte"
          , Choose
              "Vikunja-Spalte"
              ( fmap
                  ( \(name, Bucket b) → let Project p = defaultProject; View v = defaultKanban in (name, add (Live (VikunjaBucket (MkBucketRef p v b))) name)
                  )
                  scheduleBucketNames
              )
          )
        ,
          ( "Habitica-Todo"
          , Search "Habitica-Todo" do
              todos ← fetchTodos =<< habiticaOptions cfg.habiticaUserId
              pure (fromList [(todo.text, add (Single (HabiticaTodo todo.id)) todo.text) | todo ← todos])
          )
        , ("GitHub-Issue", Search "GitHub-Issue" githubOptions)
        , ("GitHub-Issue eingeben", Ask "Issue (owner/repo#N)" "" typed)
        , ("Zurück zum Block", back)
        ]
    )
 where
  back = blockScreen opts cfg day n
  add entry label =
    editThen
      cfg
      day
      (inBlock n \block document → Right (addItem block entry (Text.unwords (Text.words label)) document))
      back
  githubOptions = do
    token ← getToken
    found ← searchIssues token "is:issue is:open assignee:@me archived:false sort:updated-desc"
    pure $
      Seq.fromList
        [ (issueLabel issue.ref issue.title, add (Single (GitHubIssue issue.ref)) (issueLabel issue.ref issue.title))
        | issue ← found
        ]
  typed answer = case parseIssueRef answer of
    Nothing → Left "Kein Issue im Format owner/repo#N."
    Just ref →
      Right . Load $
        getToken >>= (`openIssueTitle` ref) <&> \case
          Nothing → Display ("Kein offenes Issue: " <> answer)
          Just title → add (Single (GitHubIssue ref)) (issueLabel ref title)

-- | The label a planned issue gets: @owner/repo#N: title@.
issueLabel ∷ IssueRef → Text → Text
issueLabel MkIssueRef{owner, repo, number} title = owner <> "/" <> repo <> "#" <> show number <> ": " <> title
