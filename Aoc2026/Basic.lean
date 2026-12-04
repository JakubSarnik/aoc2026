import Std.Data.HashSet.Basic
import Std.Data.Iterators.Combinators.Zip
import Mathlib.NumberTheory.Zsqrtd.GaussianInt

open System

notation "ℤ[i]" => GaussianInt

instance : Hashable ℤ[i] where
  hash x := hash (⟨x.re, x.im⟩ : Int × Int)

#synth DecidableEq ℤ[i]

structure SparseGrid where
  rows : Nat
  columns : Nat
  vertices : Std.HashSet ℤ[i]
  deriving Repr

def System.FilePath.readLines (path : FilePath) : IO (List String) :=
  Array.toList <$> IO.FS.lines path

def System.FilePath.readAsLine (path : FilePath) : IO (List Char) :=
  String.toList <$> IO.FS.readFile path

def System.FilePath.readAll (path : FilePath) : IO String := IO.FS.readFile path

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
