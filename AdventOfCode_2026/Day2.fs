module Day2

open System.Collections.Generic
open Xunit

let getDistances () =
    let letters = "roygbv".ToCharArray() |> Seq.map id
    let length = letters |> Seq.length
    Seq.allPairs letters letters
    |> Seq.map (fun (a, b) ->
        let left = letters |> Seq.findIndex (fun x -> x = a)
        let right = letters |> Seq.findIndex (fun x -> x = b)
        let distance = //abs (posA - posB)
            match left, right with
            | left, right when left < right -> right - left
            | left, right when left > right ->
                length - left + right
            | _ -> length
        ($"{a}{b}", distance)
    )
    |> dict

let calculateDistance (distances: IDictionary<string, int>) (input: string) : int =
    let initialPosition = "r"
    initialPosition + input
    |> Seq.pairwise
    |> Seq.sumBy (fun (left, right) -> distances[$"{left}{right}"])

[<Theory>]
[<InlineData("ro", 1)>]
[<InlineData("ry", 2)>]
[<InlineData("rg", 3)>]
[<InlineData("rb", 4)>]
[<InlineData("rv", 5)>]
[<InlineData("oy", 1)>]
[<InlineData("og", 2)>]
[<InlineData("ob", 3)>]
[<InlineData("ov", 4)>]
[<InlineData("yg", 1)>]
[<InlineData("yb", 2)>]
[<InlineData("yv", 3)>]
[<InlineData("gb", 1)>]
[<InlineData("gv", 2)>]
[<InlineData("bv", 1)>]
[<InlineData("rr", 6)>]
[<InlineData("yy", 6)>]
[<InlineData("gg", 6)>]
[<InlineData("bb", 6)>]
[<InlineData("vv", 6)>]
[<InlineData("vr", 1)>]
[<InlineData("vb", 5)>]
[<InlineData("go", 4)>]
let ``Calculate distances between colors`` (pair: string, expectedDistance: int) =
    let distances = getDistances()
    let actualDistance = distances.[pair]
    Assert.Equal(expectedDistance, actualDistance)

[<Theory>]
[<InlineData("roygbv", 11)>]
[<InlineData("rgybvo", 19)>]
[<InlineData("vbgyor", 30)>]
[<InlineData("vvvvvv", 35)>]
[<InlineData("rbvvbgvvvbbgorrbrrgvvbvrbrvbbgobvrbvbboggovvgovorbvvobrrrvgrbbovbvbbvovvgvbbvrgbbobvbrrbogobbobgrbvgbvrrvgvvbvbrovbvboovoovbgbboovoobobobvovogvrobvvvvvvbvrbvbbooroogobrorvobrovovgbvbvbborrrbvrorobvogvvrvbgbbvbrgboobbrgbvbrvbggbogovrvrvrbvbvvvbvogrvbvrvorovbvorobovrvogrvrgbgvvrrbrbvvvbvvovvorrvbvbrvbvogvgvrrggrgrvbgvbbvobrogrbbvrrggobvvvbvvbgbrvgovbbgrbvgrvobvbbbvrgovrvbbvooobrrrrgvvbgooggrvvbvrobvrvbobvbvrorbvoobrbrvvvoooovoggbbborgrgobvgorobvvbvborgvovvrrrgvgvbgobobobvborgrbvovovvvbvgrrbvbggbrvobogovvrvvgvrbvgvobvvbbbrrvrgbvvbovbbgvobvvgbbovrogbogbvgbbbvvvobrbvvbgvvboboggbbrborbbbvbvbobogovvvboovbvbrvovvgbbrroroobobvbgvrgbroogrovbrrrbobvvrobbgogrbrvvbrggvvrogoorvvovbggbovvgvbvrorvbovrvboorbrvbrrborbvovrvbovvvbvbrbrvvgorvbovbvvbgorvvvvbrorvgrovvvrbbbvggobbvobvvbbgbbrbgboogrobrooobbogbgbovovrbvvogrrrvvrbbvvbrovogogobrvgvovbovogbrovbobrobrvvbooovvobbvvgbgboobbrvbbovvbbrvbbbovvbobooovvbobgvvvovvggrvbrbbbvbvbrbogbrgvgovrvbrgvovbrvvvvovovvvvorrbvgogrvbbbrborrvbvvogvv", 3527)>]
let ``Calculate distance for a sequence of colors`` input expectedDistance =
    let distances = getDistances()
    let actualDistance = calculateDistance distances input
    Assert.Equal(expectedDistance, actualDistance)