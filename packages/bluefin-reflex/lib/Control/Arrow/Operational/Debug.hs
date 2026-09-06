-- | Debugging and introspection helpers for 'Program' from
-- "Control.Arrow.Operational".
--
-- 'countInsts' bounds how many instructions a (possibly infinite) program
-- contains, while 'arrowStats' \/ 'arrowStatsBy' collect structural statistics.
module Control.Arrow.Operational.Debug
  ( countInsts
  , Stats (..)
  , arrowStats
  , arrowStatsBy
  )
where

import Control.Arrow.Operational
import Data.Map.Strict qualified as Map
import Data.String.Interpolate (i)
import Relude

-- | Count the number of instructions ('Cmd' nodes) in a program, giving up with
-- an error message once the given limit is exceeded.
--
-- Each 'Cmd' counts as exactly one instruction; the 'InstFirst' \/ 'InstLeft'
-- wrappers do not. 'InstUnleft' sub-programs are recursed into and share the same
-- budget. The limit is checked incrementally, so this terminates even on an
-- infinite (self-referential) program.
--
-- A program consisting solely of 'Pure' yields @'Right' 0@.
countInsts ∷ ∀ inst i o. Natural → Program inst i o → Either Text Natural
countInsts limit = go 0
 where
  go ∷ Natural → Program inst a b → Either Text Natural
  go !n = \case
    Pure _ → Right n
    Cmd _ inst rest → do
      let n' = n + 1
      when (n' > limit) $ Left [i|Instruction count exceeded limit of #{limit}.|]
      n'' ← goInst n' inst
      go n'' rest
  goInst ∷ Natural → Inst inst a b → Either Text Natural
  goInst n = \case
    Inst _ → Right n
    InstFirst x → goInst n x
    InstLeft x → goInst n x
    InstUnleft p → go n p

-- | Structural statistics about a 'Program', accumulated across the whole tree
-- (recursing into 'InstUnleft' sub-programs).
--
-- Each 'Cmd' is a single instruction, classified by its core as either a base
-- 'Inst' ('baseInsts') or an 'InstUnleft' ('unlefts'). The surrounding
-- 'InstFirst' \/ 'InstLeft' wrappers are not separate instructions, but their
-- nesting depth is recorded via 'firsts', 'lefts' and the 'stackDepths'
-- histogram. 'ids' \/ 'arrs' tally the 'AdjoinId' carried by every 'Cmd' and the
-- terminal 'Pure'.
--
-- @label@ holds the result of an optional labelling function applied to each base
-- instruction (see 'arrowStatsBy'); 'labels' is empty when no labeller is given.
data Stats label = Stats
  { instructions ∷ Natural
  -- ^ total number of instructions ('Cmd' nodes)
  , baseInsts ∷ Natural
  -- ^ instructions whose core is a base 'Inst'
  , unlefts ∷ Natural
  -- ^ instructions whose core is 'InstUnleft'
  , firsts ∷ Natural
  -- ^ total 'InstFirst' wrappers seen
  , lefts ∷ Natural
  -- ^ total 'InstLeft' wrappers seen
  , stackDepths ∷ Map Natural Natural
  -- ^ histogram mapping wrapper-stack depth to the number of instructions with
  --   that depth
  , ids ∷ Natural
  -- ^ 'Id' 'AdjoinId' nodes
  , arrs ∷ Natural
  -- ^ 'Arr' 'AdjoinId' nodes
  , labels ∷ Map label Natural
  -- ^ per-label counts of base instructions
  }
  deriving stock Show

instance Ord label ⇒ Semigroup (Stats label) where
  a <> b =
    Stats
      { instructions = a.instructions + b.instructions
      , baseInsts = a.baseInsts + b.baseInsts
      , unlefts = a.unlefts + b.unlefts
      , firsts = a.firsts + b.firsts
      , lefts = a.lefts + b.lefts
      , stackDepths = Map.unionWith (+) a.stackDepths b.stackDepths
      , ids = a.ids + b.ids
      , arrs = a.arrs + b.arrs
      , labels = Map.unionWith (+) a.labels b.labels
      }

instance Ord label ⇒ Monoid (Stats label) where
  mempty =
    Stats
      { instructions = 0
      , baseInsts = 0
      , unlefts = 0
      , firsts = 0
      , lefts = 0
      , stackDepths = Map.empty
      , ids = 0
      , arrs = 0
      , labels = Map.empty
      }

-- | Collect 'Stats' about a program without labelling instructions.
--
-- Note: unlike 'countInsts' this is unbounded and will not terminate on an
-- infinite program.
arrowStats ∷ Program inst i o → Stats Void
arrowStats = statsWith (const Nothing)

-- | Collect 'Stats' about a program, additionally counting the different kinds
-- of base instructions as classified by the given labelling function.
--
-- Note: unlike 'countInsts' this is unbounded and will not terminate on an
-- infinite program.
arrowStatsBy ∷ Ord label ⇒ (∀ a b. inst a b → label) → Program inst i o → Stats label
arrowStatsBy label = statsWith (Just . label)

statsWith ∷ ∀ inst label i o. Ord label ⇒ (∀ a b. inst a b → Maybe label) → Program inst i o → Stats label
statsWith label = goP
 where
  z ∷ Stats label
  z = mempty
  goP ∷ Program inst a b → Stats label
  goP = \case
    Pure f → adjoin f
    Cmd f inst rest → adjoin f <> z{instructions = 1} <> analyseInst 0 inst <> goP rest
  analyseInst ∷ Natural → Inst inst a b → Stats label
  analyseInst depth = \case
    Inst cmd →
      z
        { baseInsts = 1
        , labels = maybe Map.empty (`Map.singleton` 1) (label cmd)
        , stackDepths = Map.singleton depth 1
        }
    InstFirst x → z{firsts = 1} <> analyseInst (depth + 1) x
    InstLeft x → z{lefts = 1} <> analyseInst (depth + 1) x
    InstUnleft p → z{unlefts = 1, stackDepths = Map.singleton depth 1} <> goP p
  adjoin ∷ AdjoinId (->) a b → Stats label
  adjoin = \case
    Id → z{ids = 1}
    Arr _ → z{arrs = 1}
