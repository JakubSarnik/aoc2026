import Aoc2026.Basic

namespace Day03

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

def loadGrid (input : String) : SparseGrid :=
  input.toSparseGrid (· == '#')

def part1 (input : String) : Nat :=
  countSquares (loadGrid input) AxisAligned.goesRight

def part2 (input : String) : Nat :=
  countSquares (loadGrid input) General.goesRight

def day : Day where
  part1 := part1
  part2 := part2

end Day03
