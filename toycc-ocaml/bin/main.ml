open Toycc

let read_stdin () =
  let buf = Buffer.create 4096 in
  (try
     while true do
       Buffer.add_channel buf stdin 4096
     done
   with End_of_file -> ());
  Buffer.contents buf

let () =
  (* 解析命令行参数 *)
  let enable_opt = ref false in
  let args = ref [] in
  Array.iteri (fun i arg ->
    if i > 0 then
      if arg = "-opt" then enable_opt := true
      else args := !args @ [arg]
  ) Sys.argv;

  (* 从 stdin 读取源代码 *)
  let src = read_stdin () in
  let lexbuf = Lexing.from_string src in
  try
    let ast = Parser.compunit Lexer.token lexbuf in
    let sem = Semantic.check_compunit ast in
    let ir = Ir.gen_compunit sem in
    let ir' = if !enable_opt then Optimize.run ir else ir in
    let asm = Codegen_rv32.emit_program ir' in
    (* 输出到 stdout *)
    print_string asm;
    flush stdout
  with
  | Lexer.Lexing_error msg ->
      let pos = lexbuf.lex_curr_p in
      Printf.eprintf "Lex error at %d:%d: %s\n"
        pos.pos_lnum (pos.pos_cnum - pos.pos_bol) msg;
      exit 2
  | Parser.Error ->
      let pos = lexbuf.lex_curr_p in
      Printf.eprintf "Parse error at %d:%d\n"
        pos.pos_lnum (pos.pos_cnum - pos.pos_bol);
      exit 3
  | Semantic.Semantic_error ((l,c), msg) ->
      Printf.eprintf "Semantic error at %d:%d: %s\n" l c msg;
      exit 4
