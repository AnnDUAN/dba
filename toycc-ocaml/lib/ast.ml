
module Ast = struct
  type binop =
    | Add | Sub | Mul | Div | Mod
    | Lt | Gt | Le | Ge | Eq | Neq
    | And | Or

  type unop = Pos | Neg | Not

  type expr =
    | EInt of int
    | EVar of string
    | ECall of string * expr list
    | EBin of binop * expr * expr
    | EUn of unop * expr
    | EParen of expr

  type stmt =
    | SBlock of stmt list
    | SEmpty
    | SExpr of expr
    | SDecl of string * expr                (* int x = expr; *)
    | SAssign of string * expr              (* x = expr; *)
    | SIf of expr * stmt * stmt option
    | SWhile of expr * stmt
    | SBreak
    | SContinue
    | SReturn of expr option

  type typ = TInt | TVoid

  type param = { pname: string }

  type func = {
    rett: typ;
    fname: string;
    params: param list;
    body: stmt;
  }

  type compunit = func list
end
include Ast
