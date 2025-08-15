
open Ast

module IR = struct
  type reg = int
  type label = string
  type operand =
    | imm of int
    | tmp of reg
    | sym of string

  type instr =
    | ILabel of label
    | IMove of reg * operand
    | IBin of string * reg * operand * operand   (* rd <- op a b; op in {add,sub,mul,div,mod,lt,le,gt,ge,eq,neq,and,or} (logical use 0/1) *)
    | IJump of label
    | IBr of reg * label * label                 (* if reg != 0 jump L1 else L2 *)
    | ICall of string * int                      (* call fn with n args; args in a0.. *)
    | IRet of operand option

  type func = {
    fname: string;
    params: string list;
    body: instr list;
    locals: string list;
  }

  type prog = func list
end
include IR

let tmp_counter = ref 0
let fresh_tmp () = incr tmp_counter; !tmp_counter
let fresh_label =
  let c = ref 0 in fun base -> incr c; Printf.sprintf "%s_%d" base !c

(* env for codegen from AST to IR: map variables to home temps *)
module StringMap = Map.Make(String)
type cg_env = { v2t: int StringMap.t; params: string list; locals: string list; }

let bind_local env name =
  let t = fresh_tmp () in
  { env with v2t = StringMap.add name t env.v2t; locals = name :: env.locals }, t

let lookup env name =
  match StringMap.find_opt name env.v2t with
  | Some t -> t
  | None -> failwith ("ir: unknown var "^name)

let rec gen_expr env = function
  | EInt n ->
      let t = fresh_tmp () in
      [IMove (t, imm n)], t
  | EVar x ->
      let t = lookup env x in
      [], t
  | EParen e -> gen_expr env e
  | EUn (Pos, e) -> gen_expr env e
  | EUn (Neg, e) ->
      let code, t1 = gen_expr env e in
      let t = fresh_tmp () in
      code @ [IBin ("sub", t, imm 0, tmp t1)], t
  | EUn (Not, e) ->
      let code, t1 = gen_expr env e in
      let t = fresh_tmp () in
      (* logical not: t = (t1 == 0) *)
      code @ [IBin ("eq", t, tmp t1, imm 0)], t
  | EBin (op, a, b) ->
      let code1, t1 = gen_expr env a in
      let code2, t2 = gen_expr env b in
      let t = fresh_tmp () in
      let m = match op with
        | Add -> "add" | Sub -> "sub" | Mul -> "mul" | Div -> "div" | Mod -> "mod"
        | Lt -> "lt" | Le -> "le" | Gt -> "gt" | Ge -> "ge" | Eq -> "eq" | Neq -> "neq"
        | And -> "and" | Or -> "or"
      in
      code1 @ code2 @ [IBin (m, t, tmp t1, tmp t2)], t
  | ECall (fn, args) ->
      let codes, temps = List.split (List.map (gen_expr env) args) in
      let code = List.concat codes in
      let t = fresh_tmp () in
      code @ [ICall (fn, List.length args); IMove (t, tmp 0)], t  (* assume a0 is tmp 0 in later lowering *)
      
let rec gen_stmt env = function
  | SEmpty -> [], env
  | SExpr e -> let code, _ = gen_expr env e in code, env
  | SDecl (x, e) ->
      let code, t1 = gen_expr env e in
      let env', t = bind_local env x in
      code @ [IMove (t, tmp t1)], env'
  | SAssign (x, e) ->
      let code, t1 = gen_expr env e in
      let t = lookup env x in
      code @ [IMove (t, tmp t1)], env
  | SBlock ss ->
      List.fold_left (fun (acc, env') s ->
        let code, env'' = gen_stmt env' s in
        (acc @ code, env'')
      ) ([], env) ss
  | SIf (c, s1, so) ->
      let cc, t = gen_expr env c in
      let l_then = fresh_label "then" in
      let l_else = fresh_label "else" in
      let l_end = fresh_label "endif" in
      let c1, env1 = gen_stmt env s1 in
      let c2, env2 =
        match so with None -> ([], env) | Some s2 -> gen_stmt env s2
      in
      let else_label, else_code =
        match so with None -> l_end, [] | Some _ -> l_else, (ILabel l_else :: c2)
      in
      (cc @ [IBr (t, l_then, else_label)]
       @ (ILabel l_then :: c1) @ [IJump l_end]
       @ else_code @ [ILabel l_end], env)
  | SWhile (c, body) ->
      let l_cond = fresh_label "while_cond" in
      let l_body = fresh_label "while_body" in
      let l_end = fresh_label "while_end" in
      let cc, t = gen_expr env c in
      let cb, env' = gen_stmt env body in
      (ILabel l_cond :: cc @ [IBr (t, l_body, l_end)]
       @ (ILabel l_body :: cb) @ [IJump l_cond; ILabel l_end], env')
  | SBreak ->
      (* Lowering of break/continue is simplified: handled in codegen via markers *)
      ([ (* no-op in IR; codegen will need structured info, but we'll skip for MVP *) ]), env
  | SContinue -> ([], env)
  | SReturn eo ->
      (match eo with
       | None -> [IRet None], env
       | Some e -> let code, t = gen_expr env e in code @ [IRet (Some (tmp t))], env)

let gen_func (f: func) : IR.func =
  let env0 = { v2t = StringMap.empty; params = List.map (fun p -> p.pname) f.params; locals = [] } in
  (* bind params as temps *)
  let env1, _ =
    List.fold_left (fun (e, idx) p ->
      let e', t = bind_local e p in
      (* param value will be moved from a-reg later *)
      (e', idx+1)
    ) (env0, 0) (List.map (fun p->{pname=p.pname}) f.params)
  in
  let code, env2 = gen_stmt env1 f.body in
  {
    fname = f.fname;
    params = List.map (fun p -> p.pname) f.params;
    body = code;
    locals = List.rev env2.locals;
  }

let gen_compunit (fs: compunit) : IR.prog =
  List.map gen_func fs
