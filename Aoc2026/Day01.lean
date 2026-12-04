import Aoc2026.Basic
import Std.Data.HashMap

namespace Day01

def solution (input : String) (cmp : Nat → Nat → Bool) : Nat :=
  Id.run do
    let mut totals := Std.HashMap.emptyWithCapacity

    for num in input.lines.map String.Slice.toNat! do
      totals := totals.alter num <| fun x =>
        match x with
          | none => some 1
          | some x => some <| 1 + x

    let sorted := (fun ⟨k, _⟩ => k)
      <$> (totals.toArray.qsort (fun ⟨_, v₁⟩ ⟨_, v₂⟩ => cmp v₁ v₂))

    pure <| sorted[0]! * sorted[1]! * sorted[2]!

def part1 (input : String) : Nat := solution input (· > ·)
def part2 (input : String) : Nat := solution input (· < ·)

def day : Day where
  part1 := part1
  part2 := part2

end Day01
