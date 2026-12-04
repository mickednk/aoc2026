
open System.IO
open FSharp.Collections
open FSharp.Core

let readFile (path: string) =
    use reader = new StreamReader(path)
    seq {
        let mutable rowIndex = 0
        while not reader.EndOfStream do
            let line = reader.ReadLine()
            for index in 0..line.Length-1 do
                if line[index] = '#' then
                    yield (rowIndex, index)
            rowIndex <- rowIndex+1
    }
    |> List.ofSeq

module Puzzle1 =
    let isSquare (indexes: Map<int, int list>) (y: int) (x1: int) (x2: int) =
        let len = x2 - x1
        indexes.TryFind (y+len)
        |> Option.map (fun positions ->
            List.contains x1 positions &&
            List.contains x2 positions)
        |> Option.defaultValue false

    let rec traverseTrees indexes acc rowIndex =
        let rec traverseTree indexes acc rowIndex = function
            | x1 :: x2 :: tail ->
                if isSquare indexes rowIndex x1 x2 then
                    traverseTree indexes (acc + 1) rowIndex (x1 :: tail)
                else
                    traverseTree indexes acc rowIndex (x1 :: tail)
            | [ _ ]
            | [] -> acc

        function
        | x :: tail ->
            let acc = traverseTree indexes acc rowIndex (x :: tail)
            traverseTrees indexes acc rowIndex tail
        | [] -> acc

    let findSquares (indexes: Map<int, int list>) =
        (0, indexes) ||> Map.fold (traverseTrees indexes)

    let execute () =
        (Map.empty, readFile "input.txt")
        ||> List.fold (fun state (y,x) ->
            state.Change(y,
                function
                | Some positions -> List.append positions [ x ]
                | None -> List.singleton x
                >> Some))
        |> findSquares
        |> printfn "%i"

module Puzzle2 =
    let sub (y1, x1) (y2, x2) = y1 - y2, x1 - x2
    let add (y1, x1) (y2, x2) = y1 + y2, x1 + x2

    let tryGetSquares corner1 corner2 trees =
        let testSquare trees target1 target2 =
            Set.contains target1 trees && Set.contains target2 trees

        let direction1 = sub corner2 corner1 |> fun (y, x) -> x, -y
        let direction2 = sub corner2 corner1 |> fun (y, x) -> -x, y

        let target1 = add corner1 direction1
        let target2 = add corner2 direction1
        let target3 = add corner1 direction2
        let target4 = add corner2 direction2

        seq {
            if testSquare trees target1 target2 then
                yield (Set.ofList [ corner1, corner2, target1, target2 ])
            if testSquare trees target3 target4 then
                yield (Set.ofList [ corner1, corner2, target3, target4 ])
        }
        |> Set.ofSeq

    let rec findSquares treeLookup acc =
        let rec findCorners treeLookup acc = function
        | tree1 :: tree2 :: trees ->
            match tryGetSquares tree1 tree2 (Set.remove tree2 treeLookup) with
            | squares when Set.isEmpty squares ->
                findCorners (Set.remove tree2 treeLookup) acc (tree1 :: trees)
            | squares ->
                findCorners (Set.remove tree2 treeLookup) (Set.union squares acc) (tree1 :: trees)
        | [ _ ]
        | [] -> acc

        function
        | tree1 :: trees ->
            let acc = findCorners (Set.remove tree1 treeLookup) acc (tree1 :: trees)
            findSquares (Set.remove tree1 treeLookup) acc trees
        | [ _ ]
        | [] -> acc

    let execute () =
        let trees = readFile "input.txt"
        let treeLookup = Set.ofList trees
        findSquares treeLookup Set.empty trees
        |> fun res -> printfn $"%i{res.Count}"


Puzzle1.execute ()
Puzzle2.execute ()