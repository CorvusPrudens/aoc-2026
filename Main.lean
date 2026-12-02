
import Days.Day1
import Days.Day2

def printResults (f: String -> IO (List String)) (s : String) : IO Unit := do
  let results <- f s
  for result in results do
    IO.println result

def main : IO Unit := do
  printResults Day2.results "input/day2_real.txt"
