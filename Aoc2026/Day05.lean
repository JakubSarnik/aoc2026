import Aoc2026.Basic

namespace Day05

inductive Command
  | Append     : Nat → Command
  | MultiplyBy : Nat → Command
  | DivideBy   : Nat → Command
  | Replace    : Nat → Nat → Command
  | ToOctal    : Command
  | BackSpace  : Command
  deriving Repr

def Command.fromSlice (s : String.Slice) : Command :=
  let text := s.drop 1 |>.dropEnd 1

  if text == "oct" then
    ToOctal
  else if text == "bksp" then
    BackSpace
  else if text.startsWith '*' then
    MultiplyBy <| text.drop 1 |>.toNat!
  else if text.startsWith '/' then
    DivideBy <| text.drop 1 |>.toNat!
  else if text.contains "->" then
    let pat := text.split "->" |>.toStringArray
    Replace (pat[0]!.toNat!) (pat[1]!.toNat!)
  else
    Append text.toNat!

def Command.apply' (c : Command) (n : Nat) : Nat :=
  let rec toOctalAux (n : Nat) (acc : List String) : List String :=
    if n = 0 then
      acc
    else
      toOctalAux (n / 8) ((n % 8).repr :: acc)

  let transmuteToOctal (n : Nat) : Nat :=
    let res := toOctalAux n [] |> String.join
    if res.isEmpty then
      0
    else
      res.toNat!

  let replaceDigits (n : Nat) (d₁ d₂ : Nat) : Nat :=
    n.repr.replace (d₁.repr) (d₂.repr) |>.toNat!

  match c with
    | Append d      => 10 * n + d
    | MultiplyBy m  => n * m
    | DivideBy m    => n / m
    | Replace d₁ d₂ => replaceDigits n d₁ d₂
    | ToOctal       => transmuteToOctal n
    | BackSpace     => n / 10

def Command.apply (c : Command) (n : Nat) : Nat :=
  let res := c.apply' n

  if res.repr.length > 4 then
    n
  else
    res

def Command.applyToSet (c : Command) (ns : Std.HashSet Nat) : Std.HashSet Nat :=
  ns.fold (fun set n => set.insert <| c.apply n) ∅

def parseCommands (input : String) : List Command :=
  input.split Char.isWhitespace |>.map Command.fromSlice |>.toList

def applyCommands (cmds : List Command) (ns : Std.HashSet Nat) : Std.HashSet Nat :=
  cmds.map (fun c => c.applyToSet ns) |>.foldl Std.HashSet.union ns

def part1 (input : String) : Nat :=
  let cmds := parseCommands input
  List.iterate (applyCommands cmds) {0} 4 |>.getLast!.fold (· + ·) 0

-- Partial, because termination of the fixpoint computation is nontrivial.
partial def part2 (input : String) : Nat :=
  let cmds := parseCommands input

  let rec applyUntilFixpoint (ns : Std.HashSet Nat) : Std.HashSet Nat :=
    let next := applyCommands cmds ns

    if ns == next then
      ns
    else
      applyUntilFixpoint next

  applyUntilFixpoint {0} |>.fold (· + ·) 0

def day : Day where
  part1 := part1
  part2 := part2

end Day05
