open System.IO

let data =
    File.ReadAllLines $"{__SOURCE_DIRECTORY__}/inputs/day01.txt"
    |> Array.map int
    |> Array.countBy id

let productOf3 (data: (int * int) array) =
    data |> Array.splitAt 3 |> fst |> Array.map fst |> Array.reduce (*)

printfn "Product of top 3 most frequent numbers: %d" (data |> Array.sortByDescending snd |> productOf3)

printfn "Product of last 3 least frequent numbers: %d" (data |> Array.sortBy snd |> productOf3)
