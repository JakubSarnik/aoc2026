import Aoc2026.Basic

namespace Day02

def getPosition (c : Char) : Nat := "roygbv".toList.idxOf c

def getPositions (c : List Char) : List Nat := getPosition <$> c

def six : Nat → Nat
  | 0 => 6
  | n => n

def unsix : Nat → Nat
  | 6 => 0
  | n => n

def step (pos : Nat) (nextPos : Nat) : Nat :=
  six ∘ Int.toNat <| (nextPos - pos) % 6

def move (positions : List Nat) : Nat :=
  positions.foldl
    (fun (⟨pos, sum⟩ : Nat × Nat) nextPos => ⟨nextPos, sum + step pos nextPos⟩) ⟨0, 0⟩
    |>.snd

def rearrange : List Nat → List Nat :=
  Functor.map unsix ∘ List.mergeSort (le := (· > ·)) ∘ Functor.map six

def part1 (input : String) : Nat := input.toList |> getPositions |> move

def part2 (input : String) : Nat := input.toList |> getPositions |> rearrange |> move

def day : Day where
  part1 := part1
  part2 := part2

end Day02
