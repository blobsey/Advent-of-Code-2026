import Std.Data.HashSet.Basic

abbrev Tree := (Int × Int)

def main : IO Unit := do
  let input <- IO.FS.readFile "priv/input/Day03.txt"
  let grid := input.splitOn "\n"
    |> List.filter (λ line => !(line.all Char.isWhitespace))
    |> List.map (λ line => line.toList)

  let treeCoords : Std.HashSet Tree :=
    grid.zipIdx.foldl (λ acc (row, i) =>
      row.zipIdx.foldl (λ acc (cell, j) =>
        if cell == '#' then
          acc.insert (Int.ofNat i, Int.ofNat j)
        else
          acc
      ) acc
    ) {}

  let rowMax := treeCoords.fold (λ acc c => max c.1 acc) 0
  let colMax := treeCoords.fold (λ acc c => max c.2 acc) 0
  let maxSquareSize := (min rowMax colMax).toNat

  let squareCount1 : Nat := treeCoords.fold (λ squares c =>
    (List.range' 1 maxSquareSize).foldl (λ squares squareSize =>
      let squareSize := Int.ofNat squareSize
      let corners : Std.HashSet Tree := {
        c,
        (c.1, c.2 + squareSize),
        (c.1 + squareSize, c.2),
        (c.1 + squareSize, c.2 + squareSize)
      }

      if corners.all treeCoords.contains then
        squares + 1
      else
        squares
    ) squares
  ) 0

  IO.println s!"The answer to part 1 is: {squareCount1}"

  let rec unorderedPairs (xs : List Tree) : List (Tree × Tree) :=
    match xs with
    | [] => []
    | first :: rest =>
      rest.map (λ second => (first, second)) ++ unorderedPairs rest

  let unorderedTreePairs := unorderedPairs treeCoords.toList

  let squaresPart2 : Std.HashSet (List Tree) :=
    unorderedTreePairs.foldl (λ squares pair =>
      let (corner1, corner2) := pair
      -- the "movement vector" to get from one corner to the next, clockwise
      let transform1To2 := (corner2.1 - corner1.1, corner2.2 - corner1.2)

      -- Go from corner2 to corner3 by rotating the transform vector
      let transform2To3 := (transform1To2.2, -transform1To2.1)
      let corner3 :=
        (corner2.1 + transform2To3.1,
        corner2.2 + transform2To3.2)

      let transform3To4 := (transform2To3.2, -transform2To3.1)
      let corner4 :=
        (corner3.1 + transform3To4.1,
        corner3.2 + transform3To4.2)

      let corners : Std.HashSet (Int × Int) := {
        corner1, corner2,
        corner3, corner4
      }

      if corners.all treeCoords.contains then
        squares.insert
          ([corner1, corner2, corner3, corner4].mergeSort
            (fun a b =>
              a.1 < b.1 || (a.1 == b.1 && a.2 <= b.2)))
      else
        squares
    ) {}

  IO.println s!"The answer to part 2 is: {squaresPart2.size}"
