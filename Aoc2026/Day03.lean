import Aoc2026.Basic

namespace Day03

open System

def input := FilePath.mk "inputs/d03.txt"

def AxisAligned.goesRight (vec : ℤ[i]) : Bool := vec.re >= 1 && vec.im == 0
def General.goesRight (vec : ℤ[i]) : Bool := vec.re >= 1 && vec.im >= 0

def countSquares (trees : SparseGrid) (goesRight : ℤ[i] → Bool) : Nat :=
  let getEndpoints (start : ℤ[i]) : List ℤ[i] :=
    trees.vertices.filter (fun tree => goesRight <| tree - start) |>.toList

  let squareExists (first second : ℤ[i]) : Bool :=
    let side := second - first

    [first + side * ⟨0, 1⟩, second + side * ⟨0, 1⟩].all (trees.vertices.contains ·)

  let processTree (tree : ℤ[i]) : Nat :=
    getEndpoints tree |>.countP (fun nextTree => squareExists tree nextTree)

  trees.vertices.fold (fun count tree => count + processTree tree) 0

def loadGrid (path : FilePath) : IO SparseGrid :=
  (String.toSparseGrid · (· == '#')) <$> path.readAll

def part1 (path : FilePath) : IO Nat :=
  (countSquares · AxisAligned.goesRight) <$> loadGrid path

def part2 (path : FilePath) : IO Nat :=
  (countSquares · General.goesRight) <$> loadGrid path

end Day03
