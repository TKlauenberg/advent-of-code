#load "common.fsx"
open System

let sample1 =
    """groovyyoyo"""

type Waypoints =
    | RED =1
    | ORANGE = 2
    | Yellow = 3
    | GREEN = 4
    | BLUE = 5
    | VIOLET = 6

let parseWaypoint (value: char) =
    match value with
    | 'r' -> Waypoints.RED
    | 'o' -> Waypoints.ORANGE
    | 'y' -> Waypoints.Yellow
    | 'g' -> Waypoints.GREEN
    | 'b' -> Waypoints.BLUE
    | 'v' -> Waypoints.VIOLET
    | _ -> failwith (sprintf "could not parse waypoint: %c" value)

let computeDistance (waypoint1: Waypoints) (waypoint2: Waypoints) =
    let distance = int waypoint2 - int waypoint1
    if distance <= 0 then 6+ distance else distance

let compute (data: string array) =
    data
    |> Array.head
    |> Seq.map parseWaypoint
    |> Seq.fold (fun (prev: Waypoints, acc: int) curr ->
        curr, acc + computeDistance prev curr
    ) (Waypoints.RED, 0)
    |> snd


let sample1Result = sample1.ByNewLine() |> compute
let part1 = Files[2] |> compute

let compute2 (data: string array) =
    data
    |> Array.head
    |> Seq.map parseWaypoint
    |> Seq.groupBy id
    |> Seq.map (fun (key, group) -> key, Seq.length group)
    |> Seq.toArray

let sample2Result = sample1.ByNewLine() |> compute2
let part2 = Files[2] |> compute2


