
// ============ ok so sim2 gave wrong answers =======================

let sim2 cmds = 
    let mutable x = 0
    let mutable y = 0
    let mutable dir = North
    let mutable dict = Dictionary<(int * int), int>()

    let record () = 
            if dict.ContainsKey(x,y) then 
                    dict[(x,y)] <- (dict[(x,y)] + 1)
                    printfn $" first hit twice {x} {y}"
            else 
               dict[(x,y)] <- 1

    let for_x (n : int) (delta : int) = 
        for i = 0 to n do 
            x <- x + delta
            record ()
        
    let for_y (n : int) (delta : int) = 
        for i = 0 to n do 
            y <- y + delta
            record () 

    let act (c:Cmd) = 
        match c with 
        | Left n ->
            if dir = North then 
                dir <- West 
                //x <- x - n
                for_x n (-1)
            elif dir = East then 
                dir <- North
                //y <- y + n 
                for_y n 1
                
            elif dir = West then 
                dir <- South 
                //y <- y - n 
                for_y n (-1)
            elif dir = South then 
                dir <- East 
                //x <- x + n 
                for_x n 1
        | Right n -> 
            if dir = North then 
                dir <- East 
                //x <- x + n
                for_x n 1
            elif dir = East then 
                dir <- South
                //y <- y - n 
                for_y n (-1)
            elif dir = South then 
                dir <- West 
                //x <- x - n 
                for_x n (-1)
            elif dir = West then 
                dir <- North 
                //y <- y + n 
                for_y n 1
    cmds
    |> Array.iter act
    abs(x)+abs(y),dir
    





                     

// For more information see https://aka.ms/fsharp-console-apps
//printfn "Hello from F#"
    let mutable dict = Dictionary<(int * int), int>()

    let record () = 
            if dict.ContainsKey(x,y) then 
                    dict[(x,y)] <- (dict[(x,y)] + 1)
                    printfn $" first hit twice {x} {y}"
            else 
               dict[(x,y)] <- 1

    let for_x (n : int) (delta : int) = 
        for i = 0 to n do 
            x <- x + delta
            record ()
        
    let for_y (n : int) (delta : int) = 
        for i = 0 to n do 
            y <- y + delta
            record () 


