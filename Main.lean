import Aoc2026

def day01 : IO Unit := do
  IO.println "Day 01"

  IO.println s!"Part 1: {← Day01.part1 Day01.input}"
  IO.println s!"Part 2: {← Day01.part2 Day01.input}"

def day02 : IO Unit := do
  IO.println "Day 02"

  IO.println s!"Part 1: {← Day02.part1 Day02.input}"
  IO.println s!"Part 2: {← Day02.part2 Day02.input}"

def day03 : IO Unit := do
  IO.println "Day 03"

  IO.println s!"Part 1: {← Day03.part1 Day03.input}"
  IO.println s!"Part 2: {← Day03.part2 Day03.input}"

def main : IO Unit := do
  IO.println "Advent of Code 2026"

  day01
  day02
  day03
