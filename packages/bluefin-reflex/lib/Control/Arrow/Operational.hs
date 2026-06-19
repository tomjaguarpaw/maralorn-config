{- | The impmlementation in this module was first self-derived but is very similar to the one in
https://arxiv.org/html/2506.12212v1
-}
module Control.Arrow.Operational where

import Control.Arrow
import Control.Category
import Control.Monad
import Data.Profunctor (Choice (..), Profunctor (..), Strong (..))
import Relude hiding (First, first, id, (.))

data AdjoinId (arr ∷ Type → Type → Type) i o where
  Id ∷ AdjoinId arr i i
  Arr ∷ arr i o → AdjoinId arr i o

instance Category arr ⇒ Category (AdjoinId arr) where
  id = Id
  Arr f . Arr g = Arr (f . g)
  Id . f = f
  f . Id = f

instance Arrow arr ⇒ Arrow (AdjoinId arr) where
  arr f = Arr (arr f)
  first = \case
    (Arr f) → Arr (first f)
    Id → Id

instance ArrowChoice arr ⇒ ArrowChoice (AdjoinId arr) where
  left = \case
    (Arr f) → Arr (left f)
    Id → Id

data Program inst i o where
  Pure ∷ AdjoinId (->) i o → Program inst i o
  Cmd ∷ AdjoinId (->) i r1 → Inst inst r1 r2 → Program inst r2 o → Program inst i o

data Inst inst i o where
  Inst ∷ inst i o → Inst inst i o
  InstFirst ∷ Program inst i o → Inst inst (i, x) (o, x)
  InstLeft ∷ Program inst i o → Inst inst (Either i x) (Either o x)

instance Category (Program inst) where
  id = Pure id

  -- Scrutinise the right operand first so that a left-recursively defined
  -- program — @loop = step >>> loop@, which is @loop . step@ — stays productive:
  -- when the right operand is a concrete 'Cmd' we can emit its head without
  -- forcing the (possibly self-referential) left operand. Matching the left
  -- operand first (the naive clause order) makes @loop@ diverge when forced.
  prog1 . prog2 = case prog2 of
    Cmd f2 c2 r2 → Cmd f2 c2 (prog1 . r2)
    Pure g → case prog1 of
      Pure f → Pure (f . g)
      Cmd f c r → Cmd (f . g) c r

instance Arrow (Program inst) where
  arr f = Pure (arr f)
  first = \case
    Pure f → Pure (first f)
    p → opInst (InstFirst p)

instance ArrowChoice (Program inst) where
  left = \case
    Pure f → Pure (left f)
    p → opInst (InstLeft p)

instance Functor (Program inst i) where
  fmap = \f → (>>> arr f)

instance Applicative (Program inst i) where
  pure = arr . const
  (<*>) = \f x → f &&& x >>> arr (uncurry ($))

opInst ∷ Inst inst i o → Program inst i o
opInst inst = Cmd Id inst (Pure Id)

op ∷ inst i o → Program inst i o
op cmd = opInst (Inst cmd)

runProgram
  ∷ ∀ inst arr i o
   . (Choice arr, Strong arr, Category arr)
  ⇒ (∀ a b. inst a b → arr a b)
  → Program inst i o
  → arr i o
runProgram runCmd = do
  let
    runInst ∷ Inst inst a b → arr a b
    runInst = \case
      Inst cmd → runCmd cmd
      InstFirst p → first' (go p)
      InstLeft p → left' (go p)
    go ∷ Program inst a b → arr a b
    go = \case
      Pure f → adjoinedLmap f id
      Cmd f i r → do
        let continueWith = case r of
              Pure f' → adjoinedRmap f'
              x → (>>> go x)
        adjoinedLmap f (continueWith (runInst i))
  go

runKleisliProgram ∷ ∀ m inst i o. Monad m ⇒ (∀ a b. inst a b → a → m b) → Program inst i o → i → m o
runKleisliProgram run = runKleisli . runProgram (Kleisli . run)

runPureProgram ∷ (∀ a b. inst a b → a → b) → Program inst i o → i → o
runPureProgram = runProgram

adjoinedLmap ∷ Profunctor arr ⇒ AdjoinId (->) i r → arr r o → arr i o
adjoinedLmap = \case
  Arr f → lmap f
  Id → id

adjoinedRmap ∷ Profunctor arr ⇒ AdjoinId (->) r o → arr i r → arr i o
adjoinedRmap = \case
  Arr f → rmap f
  Id → id
