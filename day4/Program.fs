open System.IO

let readFile (path: string) =
    use reader = new StreamReader(path)
    seq {
        while not reader.EndOfStream do
            yield reader.ReadLine().Trim().ToCharArray()
    }
    |> Array.ofSeq

let getKnowCharsAndPositions chars =
    let mutable index = 0
    (Map.empty, chars)
    ||> Array.fold (fun (state: Map<_,_>) -> function
        | ch when ch = '?' ->
            state
        | ch ->
            state.Change(ch,
                Option.map (fun st -> st @ [ index ])
                >> Option.orElse (Some [ index ]))
        >> fun state ->
            index <- index+1
            state)

let processRow (chars: Map<char, int list>): int =
    let getOriginalPositions strLen positions =
        (Set.empty, positions)
        ||> List.fold (fun st position ->
            st.Add(position % strLen))

    let getCharsOriginalPositions strLen chars =
        (List.empty, chars)
        ||> List.fold (fun state (_, positions) ->
            getOriginalPositions strLen positions
            |> Set.toList
            |> List.append state)

    let rec testPositions len charsAndPositions =
        let res = getCharsOriginalPositions len charsAndPositions
        if res = List.distinct res then
            len
        else
            testPositions (len+1) charsAndPositions

    if chars.Count <= 1 then 1
    else testPositions chars.Count (Map.toList chars)


module Puzzle1 =
    let execute () =
        readFile "input.txt"
        |> Array.map getKnowCharsAndPositions
        |> Array.sumBy processRow
        |> printfn "%i"
 
module Puzzle2 =
    let execute () =
        readFile "input.txt"
        |> Array.concat
        |> getKnowCharsAndPositions
        |> processRow
        |> printfn "%i"
 
Puzzle1.execute()
Puzzle2.execute()