import Aoc2026

def days : List Day := [
  Day01.day,
  Day02.day,
  Day03.day,
  Day04.day,
  Day05.day,
]

def padDay (day : Nat) : String :=
  if day < 10 then
    s!"0{day}"
  else
    s!"{day}"

def inputPath (day : Nat) : System.FilePath :=
  System.FilePath.mk s!"inputs/d{padDay day}.txt"

def main : IO Unit := do
  IO.println "Advent of Code 2026"

  for ⟨day, i⟩ in days.zipIdx do
    let input ← IO.FS.readFile <| inputPath (i + 1)

    IO.println s!"\nDay {padDay (i + 1)}"
    IO.println s!"Part 1: {day.part1 input}"
    IO.println s!"Part 2: {day.part2 input}"
