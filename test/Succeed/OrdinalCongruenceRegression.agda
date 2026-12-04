{-# OPTIONS --without-K --no-projection-like #-}
module OrdinalCongruenceRegression where
open import Agda.Builtin.Nat using (Nat; zero; suc; _+_)

module Weights (parameter : Nat) where
  indicator : Nat → Nat
  indicator zero = parameter
  indicator (suc _) = 1
module Counting where
  open Weights zero public

sum : Nat → (Nat → Nat) → Nat
sum zero f = zero
sum (suc n) f = f n + sum n f

postulate event : Nat → Nat
record Ordinal : Set₁ where
  constructor ordinal
  field
    carrier : Set
    extra : Nat
open Ordinal

underlying : Ordinal → Set
underlying o = carrier o

postulate
  P : Set → Set
  given : P (underlying (ordinal Nat (sum 4294967296 (λ s → Weights.indicator zero (event s)))))

open Counting using (indicator)
result : P (underlying (ordinal Nat (sum 4294967296 (λ s → indicator (event s)))))
result = given
