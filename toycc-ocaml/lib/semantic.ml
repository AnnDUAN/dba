
open Ast

exception Semantic_error of (int * int) * string

module StringMap = Map.Make(String)

type vinfo = { offset: int }  (* stack offset for locals; simplistic *)
type finfo = { rett: typ; params: string list }

type env = {
  funcs: finfo StringMap.t;
}

let empty_env = { funcs = StringMap.empty }

let rec find_main funcs =
  match funcs with
  | [] -> false
  | f::tl ->
      if f.fname = "main" && f.rett = TInt && f.params = [] then true
      else find_main tl

let check_compunit (fs: compunit) : compunit =
  (* register functions *)
  let env =
    List.fold_left (fun e f ->
      if StringMap.mem f.fname e.funcs then
        raise (Semantic_error ((0,0), "duplicate function "^f.fname));
      let params = List.map (fun p -> p.pname) f.params in
      { funcs = StringMap.add f.fname { rett = f.rett; params } e.funcs }
    ) empty_env fs
  in
  if not (find_main fs) then
    raise (Semantic_error ((0,0), "missing entry: int main()"));
  (* per-func checks *)
  List.iter (check_func env) fs;
  fs

and check_func env (f: func) =
  (* simple checks: return paths for int functions, break/continue usage, variable scoping *)
  let _ =
    let module S = struct
      type scope = {
        vars: (string, unit) Hashtbl.t;
        parent: scope option;
      }

      let new_scope parent = { vars = Hashtbl.create 16; parent }
      let rec has_var sc x =
        if Hashtbl.mem sc.vars x then true
        else match sc.parent with None -> false | Some p -> has_var p x
      let add_var sc x =
        if Hashtbl.mem sc.vars x then raise (Semantic_error ((0,0), "duplicate variable "^x));
        Hashtbl.add sc.vars x ()
      let rec check_stmt sc in_loop = function
        | SBlock ss ->
            let sc' = new_scope (Some sc) in
            List.iter (fun s -> check_stmt sc' in_loop s) ss
        | SEmpty -> ()
        | SExpr e -> ignore (check_expr sc e)
        | SDecl (name, e) ->
            ignore (check_expr sc e); add_var sc name
        | SAssign (name, e) ->
            if not (has_var sc name) then raise (Semantic_error ((0,0), "use of undeclared "^name));
            ignore (check_expr sc e)
        | SIf (c, s1, so) ->
            let t = check_expr sc c in
            (match t with _ -> ());
            check_stmt sc in_loop s1;
            (match so with None -> () | Some s2 -> check_stmt sc in_loop s2)
        | SWhile (c, body) ->
            ignore (check_expr sc c);
            check_stmt sc true body
        | SBreak -> if not in_loop then raise (Semantic_error ((0,0), "break outside loop"))
        | SContinue -> if not in_loop then raise (Semantic_error ((0,0), "continue outside loop"))
        | SReturn eo ->
            (match f.rett, eo with
            | TInt, Some e -> ignore (check_expr sc e)
            | TInt, None -> raise (Semantic_error ((0,0), "int function must return a value"))
            | TVoid, Some _ -> raise (Semantic_error ((0,0), "void function cannot return a value"))
            | TVoid, None -> ())
      and check_expr sc = function
        | EInt _ -> ()
        | EVar x -> if not (has_var sc x) then raise (Semantic_error ((0,0), "use of undeclared "^x))
        | ECall (fn, args) ->
            (match StringMap.find_opt fn env.funcs with
            | None -> raise (Semantic_error ((0,0), "call to undeclared function "^fn))
            | Some finfo ->
                let argc = List.length args in
                if argc <> List.length finfo.params then
                  raise (Semantic_error ((0,0), "argument count mismatch in call to "^fn));
                List.iter (fun a -> ignore (check_expr sc a)) args)
        | EBin (_, a, b) -> ignore (check_expr sc a); ignore (check_expr sc b)
        | EUn (_, e) -> ignore (check_expr sc e)
        | EParen e -> ignore (check_expr sc e)
      end in
      let sc0 = S.new_scope None in
      (* params in scope *)
      List.iter (fun p -> S.add_var sc0 p.pname) f.params;
      S.check_stmt sc0 false f.body
  in
  (* NOTE: we do not enforce all-returned-paths statically; minimal check above. *)
  ()
