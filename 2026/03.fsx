#load "common.fsx"
open System

let sample1 =
    """#.#.#
.....
#.#.#
.....
#.#.#"""

type IsTree =
    | Tree
    | Open

let parsePosition (value: char) =
    match value with
    | '#' -> Tree
    | '.' -> Open
    | _ -> failwith (sprintf "could not parse position: %c" value)

let parse (values: string array) =
    let sizeY = values |> Array.length
    let sizeX = values |> Array.head |> String.length

    let grid =
        values
        |> Array.mapi (fun y line -> line |> Seq.mapi (fun x value -> ((x, y), value |> parsePosition)))
        |> Seq.concat
        |> Map.ofSeq
    ((sizeX, sizeY), grid)
let isTreeSquare size (grid: Map<int * int, IsTree>) (x, y) =
    [(x,y);(x+size-1, y+size-1); (x, y+size-1); (x+size-1, y)]
    |> List.forall (fun pos -> Map.tryFind pos grid = Some Tree)

let getTreeSquares (size: int) ((sizeX, sizeY), (grid: Map<int * int, IsTree>)) =
    let possiblePositions = seq {0..(sizeX-size)}
    possiblePositions
    |> Seq.map (fun x -> possiblePositions |> Seq.map (fun y -> (x, y)))
    |> Seq.concat
    |> Seq.filter (isTreeSquare size grid)
    |> Seq.length
let getMaxSquare sizeX sizeY=
    min sizeX sizeY
let compute ((sizeX, sizeY), grid) =
    let maxSquare = getMaxSquare sizeX sizeY
    seq {2..maxSquare}
    |> Seq.sumBy (fun size -> getTreeSquares size ((sizeX, sizeY), grid))

let sample1Result = sample1.ByNewLine()|> parse |> compute
let part1 = Files[3] |> parse |> compute

// let compute2 ((sizeX, sizeY), grid) =
//     let part1 = compute ((sizeX, sizeY), grid)


// let sample2Result = sample1.ByNewLine() |> parse |> compute2
// let part2 = Files[3] |> parse |> compute2