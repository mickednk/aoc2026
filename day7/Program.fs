open System.IO

let (|Regex|_|) pattern input =
    let m = System.Text.RegularExpressions.Regex.Match(input, pattern)
    if m.Success then Some [ for g in m.Groups -> g.Value ]
    else None

type Coordinate =
    | Coordinates of x: int * y: int
    | Between of location1: string * location2: string
    | AwayFrom of x: int * y: int * location: string

module Instruction =
    let tryFromString = function
        | Regex "^(?<location>.+?)\sis\sat\s(?<x>\d{1,}),(?<y>\d{1,})$" [ _; location; x; y ] ->
            Some (location, Coordinates (int x, int y))
        | Regex "^(?<location>.+?)\sis\s(?<x>[+-]\d{1,}),(?<y>[+-]\d{1,})\sfrom\s(?<target>.+?)$" [ _; location; x; y; target ] ->
            Some (location,AwayFrom (int x, int y, target))
        | Regex "^(?<location>.+?)\sis\sbetween\s(?<loc1>.+?)\sand\s(?<loc2>.+?)$" [ _; location; loc1; loc2 ] ->
            Some (location, Between (loc1, loc2))
        | _ -> None

let readFile (path: string) =
    use reader = new StreamReader(path)
    seq {
        while not reader.EndOfStream do
            let row = reader.ReadLine()
            match Instruction.tryFromString row with
            | Some instruction -> yield instruction
            | None -> ()
    }
    |> Map.ofSeq


module Puzzle1 =
    let sub (y1, x1) (y2, x2) = y1 - y2, x1 - x2
    let add (y1, x1) (y2, x2) = y1 + y2, x1 + x2

    let rec resolvePosition instructions = function
        | Coordinates (x,y) -> (x,y)
        | AwayFrom (x,y, target) ->
            let targetCoordinates =
                Map.tryFind target instructions
                |> Option.map (resolvePosition instructions)
                |> Option.defaultWith (fun () -> failwith $"Failure to find %s{target}")

            add targetCoordinates (x,y)

        | Between (loc1, loc2) ->
            let loc1Coordinates =
                Map.tryFind loc1 instructions
                |> Option.map (resolvePosition instructions)
                |> Option.defaultWith (fun () -> failwith $"Failure to find %s{loc1}")

            let loc2Coordinates =
                Map.tryFind loc2 instructions
                |> Option.map (resolvePosition instructions)
                |> Option.defaultWith (fun () -> failwith $"Failure to find %s{loc2}")

            let coordinates =
                sub loc2Coordinates loc1Coordinates
                |> fun (x,y) -> x/2, y/2
                |> add loc1Coordinates

            coordinates

    let execute () =
        let instructions = readFile "input.txt"
        let x,y =
            instructions.TryFind "SHOVEL"
            |> Option.defaultWith (fun () -> failwith "Failed to find shovel")
            |> resolvePosition instructions
        
        printfn "%i,%i" x y

Puzzle1.execute()