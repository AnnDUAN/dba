
open Ir

module S = Set.Make(Int)
module M = Map.Make(Int)

(* Very small, local constant propagation & dead-move elimination *)

let run (p: IR.prog) : IR.prog =
  let const_fold_instr (env: int M.t) (i: IR.instr) : IR.instr * int M.t =
    let opv = function
      | IR.imm n -> Some n
      | IR.tmp r -> M.find_opt r env
      | IR.sym _ -> None
    in
    let bin op a b =
      match opv a, opv b with
      | Some x, Some y -> Some (match op with
          | "add" -> x + y | "sub" -> x - y | "mul" -> x * y
          | "div" -> if y=0 then x else x / y
          | "mod" -> if y=0 then 0 else x mod y
          | "lt" -> if x < y then 1 else 0
          | "le" -> if x <= y then 1 else 0
          | "gt" -> if x > y then 1 else 0
          | "ge" -> if x >= y then 1 else 0
          | "eq" -> if x = y then 1 else 0
          | "neq" -> if x <> y then 1 else 0
          | "and" -> if (x<>0)&&(y<>0) then 1 else 0
          | "or" -> if (x<>0)||(y<>0) then 1 else 0
          | _ -> x)
      | _ -> None
    in
    match i with
    | IR.IMove (rd, op) ->
        (match opv op with
         | Some n -> (IR.IMove (rd, IR.imm n), M.add rd n env)
         | None -> (IR.IMove (rd, (match op with IR.tmp r -> (match M.find_opt r env with Some n->IR.imm n | None->op) | _ -> op)), M.remove rd env))
    | IR.IBin (m, rd, a, b) ->
        (match bin m a b with
         | Some n -> (IR.IMove (rd, IR.imm n), M.add rd n env)
         | None ->
             let a' = match a with IR.tmp r -> (match M.find_opt r env with Some n->IR.imm n | None->a) | _ -> a in
             let b' = match b with IR.tmp r -> (match M.find_opt r env with Some n->IR.imm n | None->b) | _ -> b in
             (IR.IBin (m, rd, a', b'), M.remove rd env))
    | IR.ILabel _ | IR.IJump _ | IR.IBr _
    | IR.ICall _ | IR.IRet _ -> (i, env)
  in
  let process_func (f: IR.func) =
    let body', _ =
      List.fold_left (fun (acc, env) i ->
        let i', env' = const_fold_instr env i in
        (acc @ [i'], env')
      ) ([], M.empty) f.body
    in
    { f with body = body' }
  in
  List.map process_func p
