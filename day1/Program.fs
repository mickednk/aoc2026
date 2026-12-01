open System
open System.IO

let readFileAndCount (path: string) =
    let rec readRowAndCount (reader: StreamReader) (acc: Map<int, int>) =
        if not reader.EndOfStream then
            match Int32.TryParse (reader.ReadLine()) with
            | true, v ->
                acc.Change(
                    v,
                    function
                    | Some x -> x+1
                    | None -> 1
                    >> Some)
            | false, _ -> acc
            |> readRowAndCount reader
        else acc

    use reader = new StreamReader(path)
    readRowAndCount reader Map.empty
    |> Map.toList

module Puzzle1 =
    let run () =
        readFileAndCount "input.txt"
        |> List.sortByDescending snd
        |> List.take 3
        |> List.fold (fun state (num, _) -> state * num) 1
        |> printfn "%i"

module Puzzle2 =
    let run () =
        readFileAndCount "input.txt"
        |> List.sortBy snd
        |> List.take 3
        |> List.fold (fun state (num, _) -> state * num) 1
        |> printfn "%i"

Puzzle1.run ()
Puzzle2.run ()