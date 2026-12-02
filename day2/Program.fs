
open System.IO

type Waypoint =
    | Red
    | Orange
    | Yellow
    | Green
    | Blue
    | Violet with
    member this.GetNextWaypoint () =
        match this with
        | Red -> Orange
        | Orange -> Yellow
        | Yellow -> Green
        | Green -> Blue
        | Blue -> Violet
        | Violet -> Red
    static member FromChar =
        function
        | 'r' -> Red
        | 'o' -> Orange
        | 'y' -> Yellow
        | 'g' -> Green
        | 'b' -> Blue
        | 'v' -> Violet
        | _ch -> failwith "Invalid character"

let readFile (path: string) =
    use reader = new StreamReader(path)
    let str = reader.ReadToEnd()
    str.Trim().ToCharArray()
    |> Array.map Waypoint.FromChar

let rec travelToTarget acc target (current: Waypoint) =
    if current = target && acc > 0 then acc
    else travelToTarget (acc+1) target (current.GetNextWaypoint())

let travelTheProgram program =
    ((0, Waypoint.Red), program)
    ||> Array.fold (fun (acc, current) target ->
        let r = travelToTarget 0 target current
        (acc+r, target))
    |> (fst >> printfn "%i")

module Puzzle1 =
    let execute () =
        readFile "input.txt"
        |> travelTheProgram

module Puzzle2 =
    let sortByDistance x y =
        match x, y with
        | Red, Red -> 0
        | Red, _ -> -1
        | Orange, Red -> 1
        | Orange, Orange -> 0
        | Orange, _ -> 1
        | Yellow, Orange -> -1
        | Yellow, Yellow -> 0
        | Yellow, _ -> 1
        | Green, Orange
        | Green, Yellow -> -1
        | Green, Green -> 0
        | Green, _ -> 1
        | Blue, Blue -> 0
        | Blue, Red
        | Blue, Violet -> 1
        | Blue, _ -> -1
        | Violet, Violet -> 0
        | Violet, Red -> 1
        | Violet, _ -> -1

    let execute () =
        readFile "input.txt"
        |> Array.sortWith sortByDistance
        |> travelTheProgram

Puzzle1.execute()
Puzzle2.execute()