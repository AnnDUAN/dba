
{
  open Parser
  exception Lexing_error of string

  let kw_table = Hashtbl.create 32
  let () =
    List.iter (fun (k,t) -> Hashtbl.add kw_table k t)
    [ "int", INT; "void", VOID; "if", IF; "else", ELSE;
      "while", WHILE; "break", BREAK; "continue", CONTINUE; "return", RETURN ]
}

let digit = ['0'-'9']
let nzdigit = ['1'-'9']
let letter = ['A'-'Z''a'-'z''_']
let id = letter (letter|digit)*
let number = '-'? ( '0' | nzdigit digit* )

rule token = parse
  | [' ' '\t' '\r' '\n']      { token lexbuf }
  | "/*"                      { comment lexbuf; token lexbuf }
  | "//" [^'\n']* '\n'        { token lexbuf }
  | "||"                      { LOR }
  | "&&"                      { LAND }
  | "=="                      { EQ }
  | "!="                      { NEQ }
  | "<="                      { LE }
  | ">="                      { GE }
  | '<'                       { LT }
  | '>'                       { GT }
  | '+'                       { PLUS }
  | '-'                       { MINUS }
  | '!'                       { NOT }
  | '*'                       { STAR }
  | '/'                       { SLASH }
  | '%'                       { PERCENT }
  | '='                       { ASSIGN }
  | ';'                       { SEMI }
  | ','                       { COMMA }
  | '('                       { LPAREN }
  | ')'                       { RPAREN }
  | '{'                       { LBRACE }
  | '}'                       { RBRACE }
  | id as s ->
      (match Hashtbl.find_opt kw_table s with
       | Some t -> t
       | None -> ID s)
  | number as s ->
      (try let n = int_of_string s in NUMBER n
       with _ -> raise (Lexing_error ("bad integer: "^s)))
  | eof                       { EOF }
  | _ as c                    { raise (Lexing_error (Printf.sprintf "unexpected char '%c'" c)) }

and comment = parse
  | "*/" { () }
  | eof  { raise (Lexing_error "unterminated comment") }
  | _    { comment lexbuf }
