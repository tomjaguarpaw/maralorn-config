-- | Evaluating the user's Matrix push rules locally, to tell whether an event would notify.
module Inbox.Matrix.PushRules (PushRules, Context (..), parsePushRules, notifies) where

import Data.Aeson (Result (..), Value (..), fromJSON, withObject, (.!=), (.:?))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Parser)
import Data.Char (isAlphaNum)
import Data.List (stripPrefix)
import Data.Text qualified as Text
import Relude

-- | The user's push rules, by kind, each kind in the server's order. Disabled rules are left out.
data PushRules = MkPushRules
  { override ∷ [Rule]
  , content ∷ [Rule]
  , room ∷ [Rule]
  , sender ∷ [Rule]
  , underride ∷ [Rule]
  }

-- | One enabled push rule.
data Rule = MkRule
  { conditions ∷ [Condition]
  -- ^ All must hold. Content, room and sender rules get the one condition their pattern or
  --   rule id stands for.
  , notify ∷ Bool
  -- ^ Whether the actions contain @notify@.
  }

-- | A push rule condition.
data Condition
  = -- | @event_match@: the string at the dotted key matches the glob case-insensitively, for
    --   @content.body@ anywhere at word boundaries, otherwise as a whole.
    EventMatch Text Text
  | -- | @event_property_is@: the value at the dotted key equals this one.
    PropertyIs Text Value
  | -- | @event_property_contains@: the array at the dotted key contains this value.
    PropertyContains Text Value
  | -- | @contains_display_name@: the body contains the user's display name at word boundaries.
    ContainsDisplayName
  | -- | @room_member_count@: the joined member count passes this test.
    MemberCount (Int → Bool)
  | -- | @sender_notification_permission@: the sender's power level reaches the level the room
    --   requires for this @notifications@ key, e.g. @room@.
    SenderPermission Text
  | -- | A condition kind this client does not know; it never holds.
    Unknown

-- | What push rules look at besides the event itself.
data Context = MkContext
  { user ∷ Text
  -- ^ The user's own Matrix id.
  , displayName ∷ Maybe Text
  -- ^ The user's global display name.
  , memberCount ∷ Maybe Int
  -- ^ The room's joined members, when the server said.
  , powerLevels ∷ Value
  -- ^ The content of the room's @m.room.power_levels@ state, 'Null' without one.
  }

-- | Parses the body of @GET /pushrules/@.
parsePushRules ∷ Value → Parser PushRules
parsePushRules = withObject "PushRules" \top → do
  global ← top .:? "global" .!= KeyMap.empty
  let kind name parseRule = do
        rules ← global .:? name .!= []
        catMaybes <$> traverse (withObject "Rule" (parseEnabled parseRule)) rules
  override ← kind "override" conditionsRule
  content ← kind "content" \obj → do
    pat ← obj .:? "pattern" .!= ""
    pure [EventMatch "content.body" pat]
  room ← kind "room" (idRule "room_id")
  sender ← kind "sender" (idRule "sender")
  underride ← kind "underride" conditionsRule
  pure MkPushRules{..}
 where
  conditionsRule obj = do
    raw ← obj .:? "conditions" .!= []
    traverse parseCondition raw
  idRule key obj = do
    ruleId ← obj .:? "rule_id" .!= ""
    pure [EventMatch key ruleId]
  parseEnabled parseConditions obj = do
    enabled ← obj .:? "enabled" .!= True
    if enabled
      then do
        conds ← parseConditions obj
        actions ← obj .:? "actions" .!= ([] ∷ [Value])
        pure (Just MkRule{conditions = conds, notify = String "notify" `elem` actions})
      else pure Nothing

parseCondition ∷ Value → Parser Condition
parseCondition = withObject "Condition" \obj → do
  kind ← obj .:? "kind" .!= ("" ∷ Text)
  key ← obj .:? "key" .!= ""
  pat ← obj .:? "pattern" .!= ""
  value ← obj .:? "value" .!= Null
  isTest ← obj .:? "is" .!= ""
  permission ← obj .:? "key" .!= ""
  pure case kind of
    "event_match" → EventMatch key pat
    "event_property_is" → PropertyIs key value
    "event_property_contains" → PropertyContains key value
    "contains_display_name" → ContainsDisplayName
    "room_member_count" → maybe Unknown MemberCount (parseCount isTest)
    "sender_notification_permission" → SenderPermission permission
    _ → Unknown

parseCount ∷ Text → Maybe (Int → Bool)
parseCount spec = case Text.span (`elem` ("=<>" ∷ String)) spec of
  (op, number) → do
    n ← readMaybe (toString number)
    test ← case op of
      "" → Just (==)
      "==" → Just (==)
      "<=" → Just (<=)
      ">=" → Just (>=)
      "<" → Just (<)
      ">" → Just (>)
      _ → Nothing
    pure (`test` n)

-- | Whether the event would notify the user: never for their own events, otherwise as the first
--   matching rule says.
notifies ∷ PushRules → Context → Value → Bool
notifies rules ctx event
  | stringAt "sender" event == Just ctx.user = False
  | otherwise = case find (all (holds ctx event) . (.conditions)) allRules of
      Just rule → rule.notify
      Nothing → False
 where
  allRules = rules.override <> rules.content <> rules.room <> rules.sender <> rules.underride

holds ∷ Context → Value → Condition → Bool
holds ctx event = \case
  EventMatch key pat → case stringAt key event of
    Just text
      | key == "content.body" → atWords (glob (lower pat)) (lower text)
      | otherwise → any null (glob (lower pat) (lower text))
    Nothing → False
  PropertyIs key expected → valueAt key event == Just expected
  PropertyContains key expected → case valueAt key event of
    Just (Array items) → expected `elem` items
    _ → False
  ContainsDisplayName → case (ctx.displayName, stringAt "content.body" event) of
    (Just name, Just body) | not (Text.null name) → atWords (maybeToList . stripPrefix (lower name)) (lower body)
    _ → False
  MemberCount test → maybe False test ctx.memberCount
  SenderPermission key →
    let senderLevel =
          fromMaybe
            (fromMaybe 0 (numberAt ["users_default"]))
            (numberAt ["users", fromMaybe "" (stringAt "sender" event)])
     in senderLevel >= fromMaybe 50 (numberAt ["notifications", key])
  Unknown → False
 where
  numberAt path = case valueAtPath path ctx.powerLevels of
    Just v | Success n ← fromJSON v → Just (n ∷ Double)
    _ → Nothing
  lower = toString . Text.toLower

-- | The remainders after each way the glob matches a prefix of the text.
glob ∷ String → String → [String]
glob [] text = [text]
glob ('*' : rest) text = concatMap (glob rest) (tails text)
glob ('?' : rest) (_ : text) = glob rest text
glob ('?' : _) [] = []
glob (p : rest) (c : text) | p == c = glob rest text
glob _ _ = []

-- | Whether the matcher, which returns the remainders after a match at the start of its input,
--   matches somewhere in the text with no word character directly before or after the match.
atWords ∷ (String → [String]) → String → Bool
atWords match text =
  or
    [ any endsAtBoundary (match suffix)
    | (before, suffix) ← zip (Nothing : map Just text) (tails text)
    , startsAtBoundary before
    ]
 where
  startsAtBoundary = maybe True (not . isWordChar)
  endsAtBoundary = maybe True (not . isWordChar) . viaNonEmpty head
  isWordChar c = isAlphaNum c || c == '_'

stringAt ∷ Text → Value → Maybe Text
stringAt key event = case valueAt key event of
  Just (String s) → Just s
  _ → Nothing

valueAt ∷ Text → Value → Maybe Value
valueAt = valueAtPath . splitKey

valueAtPath ∷ [Text] → Value → Maybe Value
valueAtPath [] v = Just v
valueAtPath (k : ks) (Object obj) = KeyMap.lookup (Key.fromText k) obj >>= valueAtPath ks
valueAtPath _ _ = Nothing

-- | Splits a dotted key at unescaped dots; @\\.@ is a literal dot and @\\\\@ a literal backslash.
splitKey ∷ Text → [Text]
splitKey = go "" . toString
 where
  go acc [] = [toText (reverse acc)]
  go acc ('\\' : c : rest) | c == '.' || c == '\\' = go (c : acc) rest
  go acc ('.' : rest) = toText (reverse acc) : go "" rest
  go acc (c : rest) = go (c : acc) rest
