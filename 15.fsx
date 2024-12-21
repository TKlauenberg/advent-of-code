#load "common.fsx"
open System

let smalSample =
    """########
#..O.O.#
##@.O..#
#...O..#
#.#.O..#
#...O..#
#......#
########

<^^>>>vv<v>>v<<"""

let sample =
    """##########
#..O..O.O#
#......O.#
#.OO..O.O#
#..O@..O.#
#O#..O...#
#O..O..O.#
#.OO.O.OO#
#....O...#
##########

<vv>^<v^>v>^vv^v>v<>v^v<v<^vv<<<^><<><>>v<vvv<>^v^>^<<<><<v<<<v^vv^v>^
vvv<<^>^v^^><<>>><>^<<><^vv^^<>vvv<>><^^v>^>vv<>v<<<<v<^v>^<^^>>>^<v<v
><>vv>v^v^<>><>>>><^^>vv>v<^^^>>v^v^<^^>v^^>v^<^v>v<>>v^v^<v>v^^<^^vv<
<<v<^>>^^^^>>>v^<>vvv^><v<<<>^^^vv^<vvv>^>v<^^^^v<>^>vvvv><>>v^<<^^^^^
^><^><>>><>^^<<^^v>>><^<v>^<vv>>v>>>^v><>^v><<<<v>>v<v<v>vvv>^<><<>^><
^>><>^v<><^vvv<^^<><v<<<<<><^v<<<><<<^^<v<^^^><^>>^<v^><<<^>>^v<v^v<v^
>^>>^v>vv>^<<^v<>><<><<v<<v><>v<^vv<<<>^^v^>^^>>><<^v>>v^v><^^>>^<>vv^
<><^^>^^^<><vvvvv^v<v<<>^v<v>v<<^><<><<><<<^^<<<^<<>><<><^^^>^^<>^>v<>
^^>vv<^v^v<vv>^<><v<^v>^^^>>>^^vvv^>vvv<>>>^<^>>>>>^<<^v>^vvv<>^<><<v>
v^^>>><<^^<>>^v^<v^vv<>v^<<>^<^v^v><^<<<><<^<v><v<>vv>>v><v^<vv<>v^<<^"""

type Move =
    | UP
    | DOWN
    | LEFT
    | RIGHT

type WarehousePart =
    | Empty
    | Box
    | Wall
    | Robot

type Warehouse =
    { Map: Map<(int * int), WarehousePart>
      Moves: Move list }

let parseMove (c: char) =
    match c with
    | '^' -> Some UP
    | 'v' -> Some DOWN
    | '<' -> Some LEFT
    | '>' -> Some RIGHT
    | _ -> None

let parseWarehousePart (c: char) =
    match c with
    | '.' -> Empty
    | 'O' -> Box
    | '#' -> Wall
    | '@' -> Robot
    | _ -> failwith "Invalid character"

let parseWarehouseMap (lines: string array) =
    lines
    |> Array.mapi (fun y l -> l |> Seq.mapi (fun x c -> ((x, y), parseWarehousePart c)))
    |> Seq.collect id
    |> Map.ofSeq

let readData (lines: string array) =
    let firstLine = lines |> Array.head

    let wareHouse =
        lines
        |> Array.tail
        |> Array.takeWhile (fun l -> l <> firstLine)
        |> (fun x -> Array.concat [ [| firstLine |]; x; [| firstLine |] ])
        |> parseWarehouseMap

    let moves =
        lines
        |> Array.skipWhile (fun l -> l.StartsWith('#'))
        |> Array.tail
        |> Array.reduce (fun acc l -> acc + l)
        |> Seq.choose parseMove
        |> Seq.toList

    { Map = wareHouse; Moves = moves }

let getStartPosition map =
    map |> Map.findKey (fun k v -> v = Robot)

let movePosition (position: int * int) (move: Move) =
    match move with
    | UP -> (fst position, snd position - 1)
    | DOWN -> (fst position, snd position + 1)
    | LEFT -> (fst position - 1, snd position)
    | RIGHT -> (fst position + 1, snd position)

let rec canMove map position move =
    let newPosition = movePosition position move

    match map |> Map.tryFind newPosition with
    | Some Empty -> true
    | Some Box -> canMove map newPosition move
    | _ -> false

let rec doMove map (position: int * int) (move: Move) =
    if not (canMove map position move) then
        map
    else
        let newPosition = movePosition position move
        let currentPart = map |> Map.find position

        match map |> Map.tryFind newPosition with
        | Some Empty ->

            map |> Map.add newPosition currentPart |> Map.add position Empty

        | Some Box ->
            doMove map newPosition move
            |> Map.add newPosition currentPart
            |> Map.add position Empty

        | _ -> map

let rec doMoves warehouse =
    if List.isEmpty warehouse.Moves then
        warehouse
    else
        let startPosition = getStartPosition warehouse.Map

        let newMap = doMove warehouse.Map startPosition (List.head warehouse.Moves)

        doMoves
            { Map = newMap
              Moves = (List.tail warehouse.Moves) }

let getGpsValue (x, y) = y * 100 + x

let getSumOfBoxes warehouse =
    warehouse.Map
    |> Map.toSeq
    |> Seq.filter (fun (_, v) -> v = Box)
    |> Seq.sumBy (fun (position, _) -> getGpsValue position)

let printWarehouse warehouse =
    let maxX = warehouse.Map |> Map.keys |> Seq.map fst |> Seq.max |> (+) 1
    let maxY = warehouse.Map |> Map.keys |> Seq.map snd |> Seq.max |> (+) 1

    seq {
        for y in 0..maxY do
            for x in 0..maxX do
                match warehouse.Map |> Map.tryFind (x, y) with
                | Some Empty -> yield "."
                | Some Box -> yield "O"
                | Some Wall -> yield "#"
                | Some Robot -> yield "@"
                | _ -> yield " "

            yield "\n"
    }
    |> String.concat ""


let smallSampleResult1 =
    smalSample.ByNewLine() |> readData |> doMoves |> getSumOfBoxes

let sampleResult1 = sample.ByNewLine() |> readData |> doMoves |> getSumOfBoxes

let result1 = Files.[15] |> readData |> doMoves |> getSumOfBoxes

// part 2
type WarehousePart2 =
    | Empty
    | BoxLeftPart
    | BoxRightPart
    | Wall
    | Robot

type Warehouse2 =
    { Map: Map<(int * int), WarehousePart2>
      Moves: Move list }

let parseWarehousePart2 (c: char) =
    match c with
    | '.' -> Empty
    | '[' -> BoxLeftPart
    | ']' -> BoxRightPart
    | '#' -> Wall
    | '@' -> Robot
    | _ -> failwith "Invalid character"

let transformWarehousePart part =
    match part with
    | '.' -> ".."
    | 'O' -> "[]"
    | '#' -> "##"
    | '@' -> "@."
    | x -> x.ToString()

let transformLine line =
    line |> Seq.map transformWarehousePart |> String.concat ""

let transform (lines: string array) = lines |> Array.map transformLine

let parseWarehouseMap2 (lines: string array) =
    lines
    |> Array.mapi (fun y l -> l |> Seq.mapi (fun x c -> ((x, y), parseWarehousePart2 c)))
    |> Seq.collect id
    |> Map.ofSeq

let readData2 (lines: string array) =
    let firstLine = lines |> Array.head

    let wareHouse =
        lines
        |> Array.tail
        |> Array.takeWhile (fun l -> l <> firstLine)
        |> (fun x -> Array.concat [ [| firstLine |]; x; [| firstLine |] ])
        |> parseWarehouseMap2

    let moves =
        lines
        |> Array.skipWhile (fun l -> l.StartsWith('#'))
        |> Array.tail
        |> Array.reduce (fun acc l -> acc + l)
        |> Seq.choose parseMove
        |> Seq.toList

    { Map = wareHouse; Moves = moves }

let rec canMove2 map position move =
    let newPosition = movePosition position move

    match map |> Map.tryFind newPosition with
    | Some Empty -> true
    | Some BoxLeftPart
    | Some BoxRightPart when move = LEFT || move = RIGHT -> canMove2 map newPosition move
    | Some BoxLeftPart ->
        canMove2 map newPosition move
        && canMove2 map (movePosition newPosition RIGHT) move
    | Some BoxRightPart ->
        canMove2 map newPosition move
        && canMove2 map (movePosition newPosition LEFT) move
    | _ -> false

let rec doMove2 map (position: int * int) (move: Move) =
    if not (canMove2 map position move) then
        map
    else
        let newPosition = movePosition position move
        let currentPartOpt = map |> Map.tryFind position

        if currentPartOpt = None then
            printfn "Position %A not found" position

        let currentPart = currentPartOpt |> Option.defaultValue Empty

        match map |> Map.tryFind newPosition with
        | Some Empty ->

            map |> Map.add newPosition currentPart |> Map.add position Empty

        | Some BoxLeftPart
        | Some BoxRightPart when move = RIGHT || move = LEFT ->
            doMove2 map newPosition move
            |> Map.add newPosition currentPart
            |> Map.add position Empty
        | Some BoxLeftPart ->
            doMove2 map newPosition move
            |> (fun map -> doMove2 map (movePosition newPosition RIGHT) move)
            |> Map.add newPosition currentPart
            |> Map.add position Empty
        | Some BoxRightPart ->
            doMove2 map newPosition move
            |> (fun map -> doMove2 map (movePosition newPosition LEFT) move)
            |> Map.add newPosition currentPart
            |> Map.add position Empty
        | _ -> map
let printWarehouse2 warehouse =
    let maxX = warehouse.Map |> Map.keys |> Seq.map fst |> Seq.max |> (+) 1
    let maxY = warehouse.Map |> Map.keys |> Seq.map snd |> Seq.max |> (+) 1

    seq {
        for y in 0..maxY do
            for x in 0..maxX do
                match warehouse.Map |> Map.tryFind (x, y) with
                | Some Empty -> yield "."
                | Some BoxLeftPart -> yield "["
                | Some BoxRightPart -> yield "]"
                | Some Wall -> yield "#"
                | Some Robot -> yield "@"
                | _ -> yield " "

            yield "\n"
    }
    |> String.concat ""
let rec doMoves2 warehouse =
    if List.isEmpty warehouse.Moves then
        warehouse
    else
        let startPositionOpt = warehouse.Map |> Map.tryFindKey (fun _ v -> v = Robot)

        if startPositionOpt = None then
            failwith (sprintf "Robot not found in %s" (printWarehouse2 warehouse))
        let startPosition = startPositionOpt |> Option.defaultValue (0, 0)
        let newMap = doMove2 warehouse.Map startPosition (List.head warehouse.Moves)

        doMoves2
            { Map = newMap
              Moves = (List.tail warehouse.Moves) }

let getSumOfBoxes2 warehouse =
    warehouse.Map
    |> Map.toSeq
    |> Seq.filter (fun (_, v) -> v = BoxLeftPart)
    |> Seq.sumBy (fun (position, _) -> getGpsValue position)



let sampleResult2 =
    sample.ByNewLine() |> transform |> readData2 |> doMoves2 |> getSumOfBoxes2
let result2 = Files.[15] |> transform |> readData2 |> doMoves2 |> getSumOfBoxes2
