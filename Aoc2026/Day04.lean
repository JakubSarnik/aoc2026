import Aoc2026.Basic
import Batteries.Data.List.Basic

namespace Day04

def getColorNum (colors : List Char) : Nat :=
  colors.filter (· != '?') |>.mergeSort.eraseReps.length

def fitsInto (colors : List Char) (len : Nat) : Bool :=
  let areChunksConsistent (chunks : List (List Char)) :=
    chunks.transpose.all (fun row => getColorNum row <= 1)

  colors.all (· == '?') || areChunksConsistent (colors.toChunks len)

def getMinimalPatternLen (colors : List Char) : Nat :=
  let minimalLen := max 1 (getColorNum colors)
  let maximalLen := colors.length

  Id.run do
    for len in minimalLen ...< maximalLen do
      if fitsInto colors len then
        return len

    pure maximalLen

def part1 (input : String) : Nat :=
  input.lines.map (fun s => s.chars.toList |> getMinimalPatternLen) |>.fold (· + ·) 0

def part2 (input : String) : Nat :=
  input.toList.filter (· != '\n') |> getMinimalPatternLen

def day : Day where
  part1 := part1
  part2 := part2

end Day04
