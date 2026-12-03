import Std.Data.HashMap.Basic
inductive Waypoint where
  | r | o | y | g | b | v
  deriving DecidableEq, Hashable

def Waypoint.all : List Waypoint :=
  [.r, .o, .y, .g, .b, .v]

theorem Waypoint.all_complete (i: Waypoint) :
  i ∈ Waypoint.all := by
  cases i <;> simp [Waypoint.all]

def Waypoint.idx : Waypoint -> Nat := Waypoint.all.idxOf

def Waypoint.ofChar? : Char -> Option Waypoint
  | 'r' => Waypoint.r
  | 'o' => Waypoint.o
  | 'y' => Waypoint.y
  | 'g' => Waypoint.g
  | 'b' => Waypoint.b
  | 'v' => Waypoint.v
  | _ => none

def Waypoint.move (start dest : Waypoint) : Nat :=
  let n := Waypoint.all.length
  let distance := (n - start.idx + dest.idx) % n
  if distance == 0 then n else distance

structure RobotState where
  position: Waypoint
  distance: Nat

def main : IO Unit := do
  let input <- IO.FS.readFile "priv/input/Day02.txt"
  let instructions : List Waypoint := input
    |> String.toList
    |> .filterMap Waypoint.ofChar?

  let initialState : RobotState :=  {
    position := Waypoint.r
    distance := 0
  }

  let part1 := instructions.foldl ( λ robot instruction =>
    {
      position := instruction
      distance := robot.distance + Waypoint.move robot.position instruction
    }
  ) initialState

  IO.println s!"The answer to part 1 is: {part1.distance}"

  let rec part2solve
    (current: Waypoint)
    (remaining: List Waypoint)
    (distance: Nat) : Waypoint × List Waypoint × Nat :=
      match remaining with
      | [] => (current, [], distance)
      | first :: rest =>
        let nextWaypoint :=
          rest.foldl (λ best candidate =>
            if current.move candidate > current.move best then
              candidate
            else
              best
          ) first

        part2solve
          nextWaypoint
          (remaining.erase nextWaypoint)
          (distance + current.move nextWaypoint)
  termination_by remaining.length
  decreasing_by
    sorry

  let (_, _, part2distance) :=
      part2solve initialState.position instructions 0

  IO.println s!"The answer to part 2 is: {part2distance}"
