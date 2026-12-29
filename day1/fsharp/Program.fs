open System.IO
open System.Text
open System.Collections.Generic


type Cmd =
    | Left of int
    | Right of int

type Dir =
    | North
    | South
    | East
    | West

type Coord = int * int

// "../input.txt"
let read path =
    File.ReadAllText(path)
    |> fun txt -> txt.Split(',')
    |> Array.map (fun s -> s.TrimStart().TrimEnd())
    |> Array.map (fun s ->
        let dist = int (s[1..])

        let dir =
            match s[0] with
            | 'L'
            | 'l' -> Left dist
            | 'R'
            | 'r' -> Right dist
            | _ -> failwith "no direction"

        dir)

let input = read "../input.txt"

let turnLeft (d: Dir) : Dir =
    match d with
    | North -> West
    | West -> South
    | South -> East
    | East -> North

let turnRight (d: Dir) : Dir =
    match d with
    | North -> East
    | East -> South
    | South -> West
    | West -> North

let forward (c: Coord) (d: Dir) =
    let x, y = c

    match d with
    | North -> x, y + 1
    | East -> x + 1, y
    | West -> x - 1, y
    | South -> x, y - 1



let sim cmds =
    let mutable x = 0
    let mutable y = 0
    let mutable dir = North

    let act (c: Cmd) =
        match c with
        | Left n ->
            if dir = North then
                dir <- West
                x <- x - n
            elif dir = East then
                dir <- North
                y <- y + n
            elif dir = West then
                dir <- South
                y <- y - n
            elif dir = South then
                dir <- East
                x <- x + n
        | Right n ->
            if dir = North then
                dir <- East
                x <- x + n
            elif dir = East then
                dir <- South
                y <- y - n
            elif dir = South then
                dir <- West
                x <- x - n
            elif dir = West then
                dir <- North
                y <- y + n

    cmds |> Array.iter act
    abs (x) + abs (y), dir


let part1 () = sim input

// ============ ok so sim2 gave wrong answers =======================
// see dirty.fs 

let sim2 cmds =
    let mutable xy: Coord = 0, 0
    let mutable dir: Dir = North
    let mutable locs: Coord list = []

    let record (xy : Coord) = 
        locs <- xy :: locs

    let forwardIter (n:int) = 
        for i = 1 to n do 
            xy <- forward xy dir
            record xy

    let act (c: Cmd) =
        match c with
        | Left n -> 
            dir <- turnLeft dir
            forwardIter n

        | Right n -> 
            dir <- turnRight dir
            forwardIter n 

    locs <- (0,0) :: locs
    cmds 
    |> Array.iter act
    List.rev locs


let example2 = [| Right 8 ; Right 4 ; Right 4 ; Right 8 |] 

let rec meetAgain xs = 
    match xs with 
    | [] -> None
    | hd :: tl -> 
          if List.contains hd tl then Some hd 
          else meetAgain tl 

let part2 () = 
    let c = meetAgain (sim2 input)
    match c with 
    | Some (x,y) -> abs(x) + abs(y)
    | None -> failwith "expected to meet again"


printfn $"part1 = {part1 ()}"
printfn $"part2 = {part2 ()}"


