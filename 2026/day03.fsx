let testInput1 =
    "#...#
.....
.....
.....
#...#" // 0,0->0 0,4->4 4,0->20 4,4->24

let testInput2 =
    "#.#.#
.....
#.#.#
.....
#.#.#"

let testInput3 =
    ".#...
....#
.....
#....
...#." //0,1 1,4 3,0 4,3

let testInput4 =
    "..#..
.....
#...#
.....
..#.." //0,2 2,0 2,4 4,2

let testInput5 =
    "#.###
.##.#
##.##
.#.#.
.##.#"

let testInput6 =
    "#######
#######
#######
#######
#######
#######
#######"

let input =
    System.IO.File.ReadAllText $"{__SOURCE_DIRECTORY__}/inputs/day03.txt"

let size = input.Split "\n" |> Array.length

let data =
    System.Text.Encoding.ASCII.GetBytes(input.Replace("\n", ""))
    |> Array.mapi (fun i b -> if b = 35uy then i else -1)
    |> Array.filter (fun i -> i <> -1)
    |> Array.map (fun i -> i / size, i % size)

type Square =
    {
        TopLeft: (int * int) option
        TopRight: (int * int) option
        BottomLeft: (int * int) option
        BottomRight: (int * int) option
    }

let addVertexIfValid v acc square =
    square,
    match square with
    | {
          TopLeft = Some(x, y)
          TopRight = None
          BottomLeft = None
          BottomRight = None
      } ->
        if fst v >= x && snd v > y then
            Array.append [| { square with TopRight = Some v } |] acc
        elif fst v > x && snd v < y then
            Array.append [| { square with BottomLeft = Some v } |] acc
        else
            acc
    | {
          TopLeft = Some(x, y)
          TopRight = Some(x': int, y': int)
          BottomLeft = None
          BottomRight = None
      } when fst v = x + (y' - y) && snd v = y - (x' - x) -> Array.append [| { square with BottomLeft = Some v } |] acc
    | {
          TopLeft = Some(x, y)
          TopRight = None
          BottomLeft = Some(x': int, y': int)
          BottomRight = None
      } when fst v = x + (y - y') && snd v = y + (x' - x) -> Array.append [| { square with TopRight = Some v } |] acc
    | {
          TopLeft = Some(x, y)
          TopRight = Some(x', y')
          BottomLeft = Some(x'', y'')
          BottomRight = None
      } when fst v = x' + x'' - x && snd v = y' + y'' - y -> Array.append [| { square with BottomRight = Some v } |] acc
    | _ -> acc

let rec findSquares (data: (int * int) array) (squares: Square array) =
    if data.Length > 0 then
        let current = Array.head data

        squares
        |> Array.mapFold (addVertexIfValid current) Array.empty
        |> fun (squares', acc) -> Array.append acc squares'
        |> fun squares' ->
            if fst current < size - 1 && snd current < size - 1 then
                let square =
                    {
                        TopLeft = Some current
                        TopRight = None
                        BottomLeft = None
                        BottomRight = None
                    }

                Array.append [| square |] squares'
            else
                squares'
        |> findSquares (Array.tail data)
    else
        squares

let squares =
    findSquares data Array.empty

let count =
    squares
    |> Array.filter (fun s ->
        s.TopLeft.IsSome
        && s.TopRight.IsSome
        && s.BottomLeft.IsSome
        && s.BottomRight.IsSome)
    |> Array.length

printfn "Squares: %i" count
