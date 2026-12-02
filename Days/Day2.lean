import Std.Data.Iterators

namespace Day2

def toInstructions (input : String) : Array Nat :=
  let colors := "roygbv".toList
  input.toList.filterMap (colors.idxOf? ·)
    |>.toArray

def distance (position : Nat) (instruction : Nat) : Nat :=
  let remainder := position % 6

  if remainder < instruction then
    instruction - remainder
  else
    (6 - remainder) + instruction

def partOne (input : Array Nat) : Nat :=
  input.foldl (fun a b => a + distance a b) 0

def partTwo (instructions : Array Nat) : Nat :=
  -- count up each color
  let totals := instructions.foldl
    (fun t instruction => t.modify instruction (· + 1))
    (Array.replicate 6 0)

  -- sequence through the colors in the most expensive order
  [0, 5, 4, 3, 2, 1].iter
    |>.flatMap (fun idx => (Std.Iter.repeat id idx).take totals[idx]!)
    |>.fold (fun a b => a + distance a b) 0

def results (path : String) : IO (List String) := do
  let input <- IO.FS.readFile path
  let instructions := toInstructions input
  return [
    toString (partOne instructions),
    toString (partTwo instructions),
  ]

end Day2
