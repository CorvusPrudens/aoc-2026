import Std.Data.HashMap

def readInput : IO String := do
  IO.FS.readFile "input/day1_real.txt"

def parse (compare : Int -> Int -> Bool) (input : String) : Int :=
  input.split Char.isWhitespace
    |>.filterMap String.Slice.toInt?
    |>.fold (fun (set : Std.HashMap Int Int) x => set.insert x (set.getD x 0 + 1)) {}
    |>.toList
    |>.mergeSort (fun (_, a) (_, b) => compare a b)
    |>.take 3
    |>.map (fun (x, _) => x)
    |>.foldl (· * ·) 1

def main : IO Unit := do
  let input <- readInput
  input |> parse (· > ·) |> IO.println
  input |> parse (· < ·) |> IO.println
