import Std.Data.HashMap

namespace Day1

def parse (compare : Int -> Int -> Bool) (input : String) : Int :=
  input.split Char.isWhitespace
    |>.filterMap String.Slice.toInt?
    |>.fold (fun (set : Std.HashMap Int Int) x => set.insert x (set.getD x 0 + 1)) {}
    |>.toList
    |>.mergeSort (fun (_, a) (_, b) => compare a b)
    |>.take 3
    |>.map (fun (x, _) => x)
    |>.foldl (· * ·) 1

def results (path : String) : IO (List String) := do
  let input <- IO.FS.readFile path
  return [
    input |> parse (· > ·) |> toString,
    input |> parse (· < ·) |> toString,
  ]

end Day1
