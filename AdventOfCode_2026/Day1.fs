module Day1

open Xunit

let find3MostCommon (input: int list) : int list =
    input
    |> List.groupBy id
    |> List.sortByDescending (fun (_, group) -> List.length group)
    |> List.take 3
    |> List.map fst

let find3LeastCommon (input: int list) : int list =
    input
    |> List.groupBy id
    |> List.sortBy (fun (_, group) -> List.length group)
    |> List.take 3
    |> List.map fst

let multiply (numbers: int list) : int =
    numbers |> List.reduce (*)

let exampleNumbers =
    [
        57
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
        76
    ]

[<Fact>]
let ``Find the three most common inputs`` () =
    let mostCommon = exampleNumbers |> find3MostCommon
    Assert.Equivalent(mostCommon, [57; 43; 76])

[<Fact>]
let ``Find the three least common inputs`` () =
    let leastCommon = exampleNumbers |> find3LeastCommon
    Assert.Equivalent(leastCommon, [45; 78; 55])

[<Fact>]
let ``Multiply the three most common inputs`` () =
    let result = [57; 43; 76] |> multiply
    Assert.Equal(186276, result)

[<Fact>]
let ``Multiply the three most common inputs from file`` () =
    let input =
        AdventOfCode_2026.Shared.readLines "day 1 input.txt"
        |> List.map int
        |> find3MostCommon
        |> multiply
        
    Assert.Equal(128108430, input)

[<Fact>]
let ``Multiply the three least common inputs from file`` () =
    let input =
        AdventOfCode_2026.Shared.readLines "day 1 input.txt"
        |> List.map int
        |> find3LeastCommon
        |> multiply
        
    Assert.Equal(511511116, input)