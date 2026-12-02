#load "common.fsx"
open System

let sample1 =
    """57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76"""

let groupAndSort (data: string array) =
    data
    |> Array.map int
    |> Array.toSeq
    |> Seq.groupBy id
    |> Seq.map (fun (key, values) -> key, Seq.length values)
    |> Seq.sortBy snd

let createResult (groupedAndSorted: seq<int * int>) =
    groupedAndSorted
    // select first 3 elements
    |> Seq.take 3
    |> Seq.map fst
    |> Seq.reduce (*)

let compute (data: string array) =
    data
    |> groupAndSort
    |> Seq.rev
    |> createResult

let compute2 (data: string array) =
    data
    |> groupAndSort
    |> createResult

let sample1Result = sample1.ByNewLine() |> compute
let part1 = Files[1] |> compute

let sample2Result = sample1.ByNewLine() |> compute2
let part2 = Files[1] |> compute2


