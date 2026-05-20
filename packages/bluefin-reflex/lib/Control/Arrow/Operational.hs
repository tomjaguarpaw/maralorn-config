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

data ProgramT a inst i o where
  Pure ∷ a i o → ProgramT a inst i o
  Cmd ∷ a i r1 → Inst inst r1 r2 → ProgramT a inst r2 o → ProgramT a inst i o

data Inst inst i o where
  Inst ∷ inst i o → Inst inst i o
  InstFirst ∷ Inst inst i o → Inst inst (i, x) (o, x)
  InstLeft ∷ Inst inst i o → Inst inst (Either i x) (Either o x)

instance Category arr ⇒ Category (ProgramT arr inst) where
  id = Pure id
  Pure f . Pure g = Pure (f . g)
  Cmd f c r . Pure g = Cmd (f . g) c r
  c1 . Cmd f2 c2 r2 = Cmd f2 c2 (c1 . r2)

instance Arrow arr ⇒ Arrow (ProgramT arr inst) where
  arr f = Pure (arr f)
  first = \case
    Pure f → Pure (first f)
    Cmd f c r → Cmd (first f) (InstFirst c) (first r)

instance ArrowChoice arr ⇒ ArrowChoice (ProgramT arr inst) where
  left = \case
    Pure f → Pure (left f)
    Cmd f c r → Cmd (left f) (InstLeft c) (left r)

type Program inst = ProgramT (AdjoinId (->)) inst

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
      InstFirst i → first' (runInst i)
      InstLeft i → left' (runInst i)
  let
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
