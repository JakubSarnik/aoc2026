import Std.Data.HashSet.Basic
import Std.Data.Iterators.Combinators.Zip
import Mathlib.NumberTheory.Zsqrtd.GaussianInt

open System

structure Day where
  part1 : String → Nat
  part2 : String → Nat

notation "ℤ[i]" => GaussianInt

instance : Hashable ℤ[i] where
  hash x := hash (⟨x.re, x.im⟩ : Int × Int)

#synth DecidableEq ℤ[i]

structure SparseGrid where
  rows : Nat
  columns : Nat
  vertices : Std.HashSet ℤ[i]
  deriving Repr

def String.toSparseGrid (str : String) (f : Char → Bool) :
    SparseGrid :=
  Id.run do
    let mut set := Std.HashSet.emptyWithCapacity
    let rows := str.lines.ensureTermination.toList
    let mut cs := 0

    for ⟨row, r⟩ in rows.zipIdx do
      let columns := row.chars.ensureTermination.toList

      if cs == 0 then
        cs := columns.length

      for ⟨char, c⟩ in columns.zipIdx do
        if f char then
          set := set.insert ⟨c, r⟩

    ⟨rows.length, cs, set⟩
