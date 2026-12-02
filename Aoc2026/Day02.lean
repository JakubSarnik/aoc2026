import Aoc2026.Basic

namespace Day02

open System

def testInput := FilePath.mk "test-inputs/d02.txt"
def input     := FilePath.mk "inputs/d02.txt"

def getPosition (c : Char) : Nat := "roygbv".toList.idxOf c

example : getPosition 'r' = 0 := rfl
example : getPosition 'g' = 3 := rfl

def getPositions (c : List Char) : List Nat := getPosition <$> c

def six : Nat → Nat
  | 0 => 6
  | n => n

def unsix : Nat → Nat
  | 6 => 0
  | n => n

def step (pos : Nat) (nextPos : Nat) : Nat :=
  six ∘ Int.toNat <| (nextPos - pos) % 6

example : step 3 1 = 4 := by rfl

def move (positions : List Nat) : Nat :=
  positions.foldl
    (fun (⟨pos, sum⟩ : Nat × Nat) nextPos => ⟨nextPos, sum + step pos nextPos⟩) ⟨0, 0⟩
    |>.snd

example : getPositions "obbvb".toList = [1, 4, 4, 5, 4] := by rfl
example : move (getPositions "obbvb".toList) = 16 := by rfl

def part1 (path : FilePath) : IO Nat := do
  (move ∘ getPositions) <$> path.readAsLine

def rearrange : List Nat → List Nat :=
  Functor.map unsix ∘ List.mergeSort (le := (· > ·)) ∘ Functor.map six

example : rearrange (getPositions "rybryb".toList) = getPositions "rrbbyy".toList := by
  simp [getPositions, Functor.map, getPosition, List.idxOf, List.findIdx, List.findIdx.go]
  simp [rearrange, Functor.map, six, List.mergeSort, unsix]

example : move (getPositions "rrbbyy".toList) = 32 := by rfl

def part2 (path : FilePath) : IO Nat :=
  (move ∘ rearrange ∘ getPositions) <$> path.readAsLine

end Day02
