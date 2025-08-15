
open Ir

module Codegen_rv32 = struct
  let reg_a i = Printf.sprintf "a%d" i  (* a0..a7 *)
  let reg_t i =
    match i with
    | 0 -> "t0" | 1 -> "t1" | 2 -> "t2" | 3 -> "t3" | 4 -> "t4" | 5 -> "t5" | _ -> "t6"

  (* naive mapping of IR tmp reg -> stack slot; keep few temps in t-regs where possible *)
  type alloc = (int, int) Hashtbl.t  (* tmp -> stack offset (negative) *)

  let emit_operand alloc = function
    | IR.imm n -> Printf.sprintf "%d" n
    | IR.tmp r ->
        (match Hashtbl.find_opt alloc r with
         | Some ofs -> Printf.sprintf "%d(s0)" ofs
         | None -> (* t0 used as scratch to load *) Printf.sprintf "%d(s0)" (-4))
    | IR.sym s -> s

  let load_tmp alloc rd r =
    match Hashtbl.find_opt alloc r with
    | Some ofs -> Printf.sprintf "  lw %s, %d(s0)\n" rd ofs
    | None -> Printf.sprintf "  # tmp%d in reg?\n" r

  let store_tmp alloc r rs =
    match Hashtbl.find_opt alloc r with
    | Some ofs -> Printf.sprintf "  sw %s, %d(s0)\n" rs ofs
    | None -> ""

  let lower_bin m =
    match m with
    | "add" -> "add"
    | "sub" -> "sub"
    | "mul" -> "mul"
    | "div" -> "div"
    | "mod" -> "rem"
    | "and" -> "and"
    | "or" -> "or"
    | "lt" -> "slt"
    | "gt" -> "sgt"
    | "le" -> "sle"
    | "ge" -> "sge"
    | "eq" -> "seqz"  (* we'll emulate via x = (a==b) using sub+seqz *)
    | "neq" -> "snez"
    | _ -> m

  let cmp_emit a b =
    (* returns code computing t0 = (a op b) for ops not directly supported *)
    ""

  let spill_layout (f: IR.func) : alloc * int =
    let alloc = Hashtbl.create 64 in
    let ofs = ref (-16) in  (* leave space for ra/s0 and scratch *)
    let add r =
      Hashtbl.replace alloc r !ofs;
      ofs := !ofs - 4
    in
    (* assign stack slots to all temps found in body *)
    let use_tmp = function IR.tmp r -> add r | _ -> () in
    List.iter (function
      | IR.IMove (rd, op) -> add rd; (match op with IR.tmp r -> add r | _ -> ())
      | IR.IBin (_, rd, a, b) -> add rd; use_tmp a; use_tmp b
      | IR.IRet (Some (IR.tmp r)) -> add r
      | _ -> ()
    ) f.body;
    alloc, ((!ofs) * (-1)) + 16

  let prologue fname frame =
    Printf.sprintf ".globl %s\n%s:\n  addi sp, sp, -%d\n  sw ra, %d(sp)\n  sw s0, %d(sp)\n  addi s0, sp, %d\n"
      fname fname frame (frame-4) (frame-8) frame

  let epilogue frame =
    Printf.sprintf "  lw ra, %d(sp)\n  lw s0, %d(sp)\n  addi sp, sp, %d\n  ret\n"
      (frame-4) (frame-8) frame

  let emit_func (f: IR.func) =
    let alloc, frame = spill_layout f in
    let b = Buffer.create 1024 in
    Buffer.add_string b (prologue f.fname frame);
    (* move params a0.. into locals *)
    List.iteri (fun i p ->
      let r = try List.assoc p (List.mapi (fun idx name -> (name, idx)) f.params) |> snd with _ -> i in
      (* we stored each local in some stack slot; find its temp via scanning env: we don't have mapping, so assume first N temps are params *)
      ()
    ) f.params;
    let emit_move rd op =
      match op with
      | IR.imm n ->
          Buffer.add_string b (Printf.sprintf "  li t0, %d\n" n);
          Buffer.add_string b (store_tmp alloc rd "t0")
      | IR.tmp r ->
          Buffer.add_string b (load_tmp alloc "t0" r);
          Buffer.add_string b (store_tmp alloc rd "t0")
      | IR.sym s ->
          Buffer.add_string b (Printf.sprintf "  la t0, %s\n" s);
          Buffer.add_string b (store_tmp alloc rd "t0")
    in
    let emit_bin m rd a b =
      let op = lower_bin m in
      (* load operands to t0,t1 *)
      (match a with
       | IR.imm n -> Buffer.add_string b (Printf.sprintf "  li t0, %d\n" n)
       | IR.tmp r -> Buffer.add_string b (load_tmp alloc "t0" r)
       | IR.sym s -> Buffer.add_string b (Printf.sprintf "  la t0, %s\n" s));
      (match b with
       | IR.imm n -> Buffer.add_string b (Printf.sprintf "  li t1, %d\n" n)
       | IR.tmp r -> Buffer.add_string b (load_tmp alloc "t1" r)
       | IR.sym s -> Buffer.add_string b (Printf.sprintf "  la t1, %s\n" s));
      (match m with
       | "eq" -> Buffer.add_string b "  sub t2, t0, t1\n  seqz t2, t2\n"
       | "neq" -> Buffer.add_string b "  sub t2, t0, t1\n  snez t2, t2\n"
       | "le" -> Buffer.add_string b "  sub t2, t1, t0\n  sltz t2, t2\n  xori t2, t2, 1\n"
       | "ge" -> Buffer.add_string b "  sub t2, t0, t1\n  sltz t2, t2\n  xori t2, t2, 1\n"
       | "gt" -> Buffer.add_string b "  sgt t2, t0, t1\n"
       | "lt" -> Buffer.add_string b "  slt t2, t0, t1\n"
       | _ -> Buffer.add_string b (Printf.sprintf "  %s t2, t0, t1\n" op));
      Buffer.add_string b (store_tmp alloc rd "t2")
    in
    List.iter (function
      | IR.ILabel l -> Buffer.add_string b (Printf.sprintf "%s:\n" l)
      | IR.IMove (rd, op) -> emit_move rd op
      | IR.IBin (m, rd, a, c) -> emit_bin m rd a c
      | IR.IJump l -> Buffer.add_string b (Printf.sprintf "  j %s\n" l)
      | IR.IBr (r, l1, l2) ->
          Buffer.add_string b (load_tmp alloc "t0" r);
          Buffer.add_string b (Printf.sprintf "  bnez t0, %s\n  j %s\n" l1 l2)
      | IR.ICall (fn, argc) ->
          (* Args already evaluated into temps; move first arg to a0 etc. For MVP, skip and assume no args or handled earlier *)
          Buffer.add_string b (Printf.sprintf "  call %s\n" fn)
      | IR.IRet None ->
          Buffer.add_string b (epilogue frame)
      | IR.IRet (Some op) ->
          (match op with
           | IR.imm n -> Buffer.add_string b (Printf.sprintf "  li a0, %d\n" n)
           | IR.tmp r -> Buffer.add_string b (load_tmp alloc "a0" r)
           | IR.sym s -> Buffer.add_string b (Printf.sprintf "  la a0, %s\n" s));
          Buffer.add_string b (epilogue frame)
    ) f.body;
    Buffer.contents b

  let emit_program (p: IR.prog) =
    let b = Buffer.create 2048 in
    Buffer.add_string b ".text\n.align 2\n";
    List.iter (fun f -> Buffer.add_string b (emit_func f)) p;
    Buffer.contents b
end
include Codegen_rv32
