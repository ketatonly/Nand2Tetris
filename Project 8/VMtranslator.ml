type command =
| Push of string * int
| Pop of string * int
| Add
| Sub
| Neg
| EQ
| GT
| LT
| And
| Or
| Not
(* Project 8: branching *)
| Label of string
| Goto of string
| IfGoto of string
(* Project 8: functions *)
| Function of string * int
| Call of string * int
| Return

(* ---------- global state ---------- *)
let label_count = ref 0            (* unique labels for eq/gt/lt and return addresses *)
let current_file = ref ""          (* name of the .vm file being translated (for statics) *)
let current_function = ref ""      (* name of the function being translated (for labels) *)

(* ---------- parsing ---------- *)
let clean (line: string) : string option =
  let rec comment i =
    if i + 1 >= String.length line then String.length line
    else if line.[i] = '/' && line.[i+1] = '/' then i
    else comment (i + 1)
  in
  let index = comment 0 in
  let cleaned = String.sub line 0 index |> String.trim in
  if cleaned = "" then None else Some cleaned

let parse (s : string) : command =
  (* split on spaces/tabs and drop empty pieces, so extra whitespace is harmless *)
  let parts =
    String.split_on_char ' ' (String.map (fun c -> if c = '\t' then ' ' else c) s)
    |> List.filter (fun p -> p <> "")
  in
  match parts with
  | ["push"; segment; str] -> Push (segment, int_of_string str)
  | ["pop"; segment; str] -> Pop (segment, int_of_string str)
  | ["add"] -> Add
  | ["sub"] -> Sub
  | ["neg"] -> Neg
  | ["eq"] -> EQ
  | ["gt"] -> GT
  | ["lt"] -> LT
  | ["and"] -> And
  | ["or"] -> Or
  | ["not"] -> Not
  | ["label"; l] -> Label l
  | ["goto"; l] -> Goto l
  | ["if-goto"; l] -> IfGoto l
  | ["function"; f; n] -> Function (f, int_of_string n)
  | ["call"; f; n] -> Call (f, int_of_string n)
  | ["return"] -> Return
  | _ -> failwith ("Unknown command: " ^ s)

(* ---------- code generation ---------- *)
let asm (lines : string list) : string = String.concat "\n" lines ^ "\n"

let push_segment base index =
  Printf.sprintf
    "@%d\n\
     D=A\n\
     @%s\n\
     A=D+M\n\
     D=M\n\
     @SP\n\
     A=M\n\
     M=D\n\
     @SP\n\
     M=M+1\n" index base

let pop_segment base index =
  Printf.sprintf
    "@%d\n\
     D=A\n\
     @%s\n\
     A=D+M\n\
     D=A\n\
     @R13\n\
     M=D\n\
     @SP\n\
     M=M-1\n\
     A=M\n\
     D=M\n\
     @R13\n\
     A=M\n\
     M=D\n" index base

(* push the value currently in D onto the stack *)
let push_d =
  "@SP\n\
   A=M\n\
   M=D\n\
   @SP\n\
   M=M+1\n"

(* labels declared inside a function are scoped as  function$label *)
let scoped l =
  if !current_function = "" then l else !current_function ^ "$" ^ l

let compare_code name jump =
  incr label_count;
  let true_label = Printf.sprintf "%s_TRUE_%d" name !label_count in
  let end_label = Printf.sprintf "%s_END_%d" name !label_count in
  Printf.sprintf
    "@SP\n\
     M=M-1\n\
     A=M\n\
     D=M\n\
     A=A-1\n\
     D=M-D\n\
     @%s\n\
     D;%s\n\
     @SP\n\
     A=M-1\n\
     M=0\n\
     @%s\n\
     0;JMP\n\
     (%s)\n\
     @SP\n\
     A=M-1\n\
     M=-1\n\
     (%s)\n"
    true_label jump end_label true_label end_label

let call_code f n =
  incr label_count;
  let ret = Printf.sprintf "%s$ret.%d" f !label_count in
  let push_reg r = Printf.sprintf "@%s\nD=M\n%s" r push_d in
  Printf.sprintf "@%s\nD=A\n%s" ret push_d   (* push return address *)
  ^ push_reg "LCL"
  ^ push_reg "ARG"
  ^ push_reg "THIS"
  ^ push_reg "THAT"
  ^ asm [
      "@SP"; "D=M"; "@5"; "D=D-A"; "@" ^ string_of_int n; "D=D-A";
      "@ARG"; "M=D";                       (* ARG = SP - n - 5 *)
      "@SP"; "D=M"; "@LCL"; "M=D";         (* LCL = SP *)
      "@" ^ f; "0;JMP";                    (* goto f *)
      "(" ^ ret ^ ")" ]                    (* return address label *)

let function_code f k =
  current_function := f;
  let init = "@SP\nA=M\nM=0\n@SP\nM=M+1\n" in
  "(" ^ f ^ ")\n" ^ String.concat "" (List.init k (fun _ -> init))

let return_code =
  asm [
    "@LCL"; "D=M"; "@R13"; "M=D";            (* FRAME = LCL *)
    "@5"; "A=D-A"; "D=M"; "@R14"; "M=D";     (* RET = *(FRAME-5) *)
    "@SP"; "M=M-1"; "A=M"; "D=M";
    "@ARG"; "A=M"; "M=D";                    (* *ARG = pop() *)
    "@ARG"; "D=M+1"; "@SP"; "M=D";           (* SP = ARG + 1 *)
    "@R13"; "AM=M-1"; "D=M"; "@THAT"; "M=D"; (* THAT = *(FRAME-1) *)
    "@R13"; "AM=M-1"; "D=M"; "@THIS"; "M=D"; (* THIS = *(FRAME-2) *)
    "@R13"; "AM=M-1"; "D=M"; "@ARG"; "M=D";  (* ARG  = *(FRAME-3) *)
    "@R13"; "AM=M-1"; "D=M"; "@LCL"; "M=D";  (* LCL  = *(FRAME-4) *)
    "@R14"; "A=M"; "0;JMP" ]                 (* goto RET *)

let translate (cmd: command) : string =
  match cmd with
  | Push (segment, index) ->
      (match segment with
       | "constant" -> Printf.sprintf "@%d\nD=A\n%s" index push_d
       | "local" -> push_segment "LCL" index
       | "argument" -> push_segment "ARG" index
       | "this" -> push_segment "THIS" index
       | "that" -> push_segment "THAT" index
       | "temp" -> Printf.sprintf "@%d\nD=M\n%s" (5 + index) push_d
       | "pointer" ->
           let base = if index = 0 then "THIS" else "THAT" in
           Printf.sprintf "@%s\nD=M\n%s" base push_d
       | "static" -> Printf.sprintf "@%s.%d\nD=M\n%s" !current_file index push_d
       | _ -> failwith "Unknown segment")
  | Pop (segment, index) ->
      let pop_to addr =
        Printf.sprintf "@SP\nM=M-1\nA=M\nD=M\n@%s\nM=D\n" addr in
      (match segment with
       | "local" -> pop_segment "LCL" index
       | "argument" -> pop_segment "ARG" index
       | "this" -> pop_segment "THIS" index
       | "that" -> pop_segment "THAT" index
       | "temp" -> pop_to (string_of_int (5 + index))
       | "pointer" -> pop_to (if index = 0 then "THIS" else "THAT")
       | "static" -> pop_to (Printf.sprintf "%s.%d" !current_file index)
       | _ -> failwith "Unknown segment")
  | Add -> asm ["@SP"; "M=M-1"; "A=M"; "D=M"; "A=A-1"; "M=D+M"]
  | Sub -> asm ["@SP"; "M=M-1"; "A=M"; "D=M"; "A=A-1"; "M=M-D"]
  | Neg -> asm ["@SP"; "A=M-1"; "M=-M"]
  | EQ -> compare_code "EQ" "JEQ"
  | GT -> compare_code "GT" "JGT"
  | LT -> compare_code "LT" "JLT"
  | And -> asm ["@SP"; "M=M-1"; "A=M"; "D=M"; "A=A-1"; "M=D&M"]
  | Or -> asm ["@SP"; "M=M-1"; "A=M"; "D=M"; "A=A-1"; "M=D|M"]
  | Not -> asm ["@SP"; "A=M-1"; "M=!M"]
  | Label l -> "(" ^ scoped l ^ ")\n"
  | Goto l -> asm ["@" ^ scoped l; "0;JMP"]
  | IfGoto l -> asm ["@SP"; "M=M-1"; "A=M"; "D=M"; "@" ^ scoped l; "D;JNE"]
  | Function (f, k) -> function_code f k
  | Call (f, n) -> call_code f n
  | Return -> return_code

let bootstrap () =
  "@256\nD=A\n@SP\nM=D\n" ^ translate (Call ("Sys.init", 0))

(* ---------- file handling ---------- *)
let translate_file (buf : Buffer.t) (src : string) : unit =
  current_file := Filename.remove_extension (Filename.basename src);
  current_function := "";
  let ic = open_in src in
  let rec loop () =
    match input_line ic with
    | line ->
        (match clean line with
         | None -> ()
         | Some s -> Buffer.add_string buf (translate (parse s)));
        loop ()
    | exception End_of_file -> ()
  in
  loop ();
  close_in ic

let strip_trailing_slash p =
  let n = String.length p in
  if n > 1 && (p.[n-1] = '/' || p.[n-1] = '\\') then String.sub p 0 (n - 1) else p

let () =
  if Array.length Sys.argv < 2 then begin
    Printf.eprintf "usage: %s <Prog.vm | ProgDir>\n" Sys.argv.(0);
    exit 1
  end;
  let path = strip_trailing_slash Sys.argv.(1) in
  let buf = Buffer.create 65536 in
  let dst =
    if Sys.is_directory path then begin
      (* directory: translate every .vm file, with bootstrap code *)
      let files =
        Sys.readdir path |> Array.to_list
        |> List.filter (fun f -> Filename.check_suffix f ".vm")
        |> List.sort compare
      in
      Buffer.add_string buf (bootstrap ());
      List.iter (fun f -> translate_file buf (Filename.concat path f)) files;
      Filename.concat path (Filename.basename path ^ ".asm")
    end else begin
      (* single file: no bootstrap code *)
      translate_file buf path;
      Filename.remove_extension path ^ ".asm"
    end
  in
  let oc = open_out dst in
  output_string oc (Buffer.contents buf);
  close_out oc