module AdventOfCode_2026.Shared

let readLines (filePath: string) : string list =
    System.IO.File.ReadAllLines(filePath)
    |> Array.toList