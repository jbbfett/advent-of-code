open System.IO

let pattern = [ 'r'; 'o'; 'y'; 'g'; 'b'; 'v' ]

let data =
    File.ReadAllBytes $"{__SOURCE_DIRECTORY__}/inputs/day02.txt"
    |> Array.map char
    |> Array.toList

let rec travel program (distance: int) =
    match program with
    | [] -> distance
    | head :: tail ->
        let pos = (distance + 1) % pattern.Length
        let arr1, arr2 = pattern |> List.splitAt pos
        let diff = arr2 @ arr1 |> List.findIndex (fun c -> c = head) |> fun i -> i + 1

        travel tail (distance + diff)

let distance = travel data 0

printfn "Distance: %i" distance

let distanceMap =
    pattern |> List.mapi (fun i c -> c, if i <> 0 then i else 6) |> Map.ofList

let inline compareEntries a b =
    let posA = distanceMap.[a]
    let posB = distanceMap.[b]
    compare posB posA

let rearranged = data |> List.sortWith compareEntries

let distanceRearranged = travel rearranged 0

printfn "Distance rearranged: %i" distanceRearranged
