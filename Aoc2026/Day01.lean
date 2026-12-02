import Aoc2026.Basic
import Std.Data.HashMap

namespace Day01

open System

def testInput := FilePath.mk "test-inputs/d01.txt"
def input     := FilePath.mk "inputs/d01.txt"

def solution (path : FilePath) (cmp : Nat → Nat → Bool) : IO Nat := do
  let mut totals := Std.HashMap.emptyWithCapacity

  for num in String.toNat! <$> (← path.readLines) do
    totals := totals.alter num <| fun x =>
      match x with
        | none => some 1
        | some x => some <| 1 + x

  let sorted := (fun ⟨k, _⟩ => k)
    <$> (totals.toArray.qsort (fun ⟨_, v₁⟩ ⟨_, v₂⟩ => cmp v₁ v₂))

  pure <| sorted[0]! * sorted[1]! * sorted[2]!

def part1 (path : FilePath) : IO Nat := solution path (· > ·)
def part2 (path : FilePath) : IO Nat := solution path (· < ·)

#eval part1 testInput
#eval part2 testInput

end Day01
