open Pervs
open Microsoft.Z3 // Here we go again...

type Op =
   | At of int * int
   | Between of String * String
   | From of int * int * String

let parse lines =
   lines |> traverse (fun (ln : String) -> monad {
      let parts = ln.Split ' '
      match parts[2] with
      | "at" ->
         match parts[3].Split ',' with
         | [|x; y|] ->
            let! x = Aoc.parse x ||! lazy "invalid input"
            let! y = Aoc.parse y ||! lazy "invalid input"
            return parts[0], At (x, y)
         | _ -> return! Error "invalid input"
      | "between" -> return parts[0], Between (parts[3], parts[5])
      | p ->
         match p.Split ',' with
         | [|x; y|] ->
            let! x = Aoc.parse x ||! lazy "invalid input"
            let! y = Aoc.parse y ||! lazy "invalid input"
            return parts[0], From (x, y, parts[4])
         | _ -> return! Error "invalid input" })

let one lines = monad {
   let! ops : MVec<_> = parse lines
   let ops' = HashMap.ofVSeq (ops |> VSeq.map (fun (k, v) -> KeyValuePair (k, v)))
   let rec eval seen loc =
      match seen |> HashMap.tryFind loc with
      | Some p -> p ||! lazy "cycle"
      | None ->
         seen.Add (loc, None)
         let p = monad {
            match ops'[loc] with
            | At (x, y) -> return x, y
            | Between (l, l1) ->
               let! (x, y) = eval seen l
               let! (x1, y1) = eval seen l1
               return x + ((x1 - x) / 2), y + ((y1 - y) / 2)
            | From (dx, dy, l) ->
               let! (x, y) = eval seen l
               return x + dx, y + dy }
         p |> Result.tap (fun p -> seen[loc] <- Some p)
   let! (x, y) = eval HashMap.empty "SHOVEL"
   printfn "%d, %d" x y
   ops }

let two ops =
   use ctx = new Context ()
   let solver = ctx.MkSolver ()
   let vars = HashMap.empty
   let get lab =
      match vars |> HashMap.tryFind lab with
      | Some p -> p
      | None ->
         let p = ctx.MkRealConst (lab + "_x"), ctx.MkRealConst (lab + "_y")
         vars[lab] <- p
         p

   ops |> MVec.iter (fun (lab, op) ->
      let x, y = get lab
      match op with
      | At (a, b) ->
         solver.Assert (ctx.MkEq (x, ctx.MkReal a))
         solver.Assert (ctx.MkEq (y, ctx.MkReal b))
      | Between (l, l1) ->
         let x1, y1 = get l
         let x2, y2 = get l1
         solver.Assert (ctx.MkEq (ctx.MkMul (ctx.MkReal 2, x), ctx.MkAdd (x1, x2)))
         solver.Assert (ctx.MkEq (ctx.MkMul (ctx.MkReal 2, y), ctx.MkAdd (y1, y2)))
      | From (dx, dy, l) ->
         let x1, y1 = get l
         solver.Assert (ctx.MkEq (x, ctx.MkAdd (x1, ctx.MkReal dx)))
         solver.Assert (ctx.MkEq (y, ctx.MkAdd (y1, ctx.MkReal dy))))

   if solver.Check () <> Status.SATISFIABLE then Error "uhh" else
      let model = solver.Model
      let show e =
         let r = model.Evaluate e :?> RatNum
         sprintf "%O/%O" r.BigIntNumerator r.BigIntDenominator
      let x, y = get "X"
      printfn "%s, %s" (show x) (show y)
      Ok ()

[<EntryPoint>]
let main args = Aoc.run (one >=> two) args
