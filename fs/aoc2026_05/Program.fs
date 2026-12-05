open Pervs

type Op =
   | Lit of int
   | Mul of int
   | Div of int
   | Rep of int * int
   | Oct

let parse lines =
   (MVec.empty, lines) ||> foldWhile (fun acc (ln : String) ->
      ln.Split ' '
      |> traverse (fun (op : String) ->
         match op[1..op.Length - 2] with
         | "oct" -> Ok Oct
         | "bksp" -> Ok (Div 10)
         | s ->
            if s.StartsWith '*' then Aoc.parse s[1..] ||! lazy "invalid input" |>> Mul
            elif s.StartsWith '/' then Aoc.parse s[1..] ||! lazy "invalid input" |>> Div
            else
               match s.Split "->" with
               | [|x; y|] ->
                  Aoc.parse x
                  >>= fun x -> Aoc.parse y |>> fun y -> Rep (x, y)
                  ||! lazy "invalid input"
               | _ -> Aoc.parse s ||! lazy "invalid input" |>> Lit)
      |>> fun ops ->
         acc.AddRange ops
         acc)


let step n op =
   let rec rep acc i x y m =
      if m = 0 then acc else
         let a = m % 10
         rep (acc + ((if a = x then y else a) * (pown 10 i))) (i + 1) x y (m / 10)
   match op with
   | Lit(m) -> (n * 10) + m
   | Mul(m) -> n * m
   | Div(m) -> n / m
   | Rep(x, y) -> if x = 0 && n = 0 then y else rep 0 0 x y n
   | Oct -> (sprintf "%o" n) |> Aoc.parse |> Option.get // W/e I'm lazy and dumb

let one lines =
   parse lines ||! lazy "invalid input" |>> fun ops ->
      let rec bfs acc seen edge m =
         let edge =
            edge
            |> VSeq.collect (fun n -> ops |> VSeq.map (fun op -> step n op))
            |> Set.ofVSeq
            |> flip Set.difference seen
         let acc = (acc + ((0, edge) ||> fold (+)))
         if m = 1 then acc else bfs acc (Set.union seen edge) edge (m - 1)
      printfn "%d" (bfs 0 (Set.singleton 0) (Set.singleton 0) 3)
      ops

let two ops =
   let rec dfs seen n =
      ((n, seen |> Set.add n), ops) ||> fold (fun (acc, seen) op ->
         let n = step n op
         if n > 9999 || seen |> Set.contains n then (acc, seen) else dfs seen n |>> (+) acc)
   printfn "%d" (dfs Set.empty 0 |> fst)
   Ok ()

[<EntryPoint>]
let main args = Aoc.run (one >=> two) args
