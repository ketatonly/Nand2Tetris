(* Project 10: Jack syntax analyzer
   Author: Keti Shavelashvili

   Usage: jackanalyzer <Xxx.jack | folder>
   For every Xxx.jack it writes
     XxxT.xml : the tokenizer's marked-up token list   (stage 0)
     Xxx.xml  : the parse tree written as XML          (stages 1-2)
   Both files are written next to the source file. *)

(* ===================== JackTokenizer ===================== *)

type token =
  | Keyword of string
  | Symbol of char
  | Identifier of string
  | IntConst of int
  | StringConst of string

let keywords =
  [ "class"; "constructor"; "function"; "method"; "field"; "static"; "var";
    "int"; "char"; "boolean"; "void"; "true"; "false"; "null"; "this";
    "let"; "do"; "if"; "else"; "while"; "return" ]

let symbols = "{}()[].,;+-*/&|<>=~"

let is_letter c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_'
let is_digit c = c >= '0' && c <= '9'

let read_file path =
  let ic = open_in_bin path in
  let n = in_channel_length ic in
  let s = really_input_string ic n in
  close_in ic;
  s

(* Turns the whole source text into a list of tokens, skipping white space,
   // line comments and /* block */ comments (including /** doc */). *)
let tokenize (s : string) : token array =
  let n = String.length s in
  let toks = ref [] in
  let add t = toks := t :: !toks in
  let rec go i =
    if i >= n then ()
    else
      let c = s.[i] in
      if c = ' ' || c = '\t' || c = '\n' || c = '\r' then go (i + 1)
      else if c = '/' && i + 1 < n && s.[i + 1] = '/' then begin
        (* line comment: skip to end of line *)
        let j = ref i in
        while !j < n && s.[!j] <> '\n' do incr j done;
        go !j
      end
      else if c = '/' && i + 1 < n && s.[i + 1] = '*' then begin
        (* block comment: skip to the closing star-slash *)
        let j = ref (i + 2) in
        while !j + 1 < n && not (s.[!j] = '*' && s.[!j + 1] = '/') do incr j done;
        go (!j + 2)
      end
      else if String.contains symbols c then (add (Symbol c); go (i + 1))
      else if c = '"' then begin
        let j = ref (i + 1) in
        while !j < n && s.[!j] <> '"' do incr j done;
        add (StringConst (String.sub s (i + 1) (!j - i - 1)));
        go (!j + 1)
      end
      else if is_digit c then begin
        let j = ref i in
        while !j < n && is_digit s.[!j] do incr j done;
        add (IntConst (int_of_string (String.sub s i (!j - i))));
        go !j
      end
      else if is_letter c then begin
        let j = ref i in
        while !j < n && (is_letter s.[!j] || is_digit s.[!j]) do incr j done;
        let w = String.sub s i (!j - i) in
        add (if List.mem w keywords then Keyword w else Identifier w);
        go !j
      end
      else go (i + 1)   (* unknown character: ignore (input is assumed valid) *)
  in
  go 0;
  Array.of_list (List.rev !toks)

(* XML escaping for the four special characters *)
let escape (s : string) : string =
  let b = Buffer.create (String.length s) in
  String.iter
    (function
      | '<' -> Buffer.add_string b "&lt;"
      | '>' -> Buffer.add_string b "&gt;"
      | '"' -> Buffer.add_string b "&quot;"
      | '&' -> Buffer.add_string b "&amp;"
      | c -> Buffer.add_char b c)
    s;
  Buffer.contents b

(* (xml tag, text) of a terminal *)
let tag_and_text = function
  | Keyword k -> ("keyword", k)
  | Symbol c -> ("symbol", escape (String.make 1 c))
  | Identifier i -> ("identifier", i)
  | IntConst v -> ("integerConstant", string_of_int v)
  | StringConst s -> ("stringConstant", escape s)

(* Stage 0 output: <tokens> ... </tokens> *)
let tokens_xml (toks : token array) : string =
  let b = Buffer.create 4096 in
  Buffer.add_string b "<tokens>\n";
  Array.iter
    (fun t ->
      let tag, text = tag_and_text t in
      Buffer.add_string b (Printf.sprintf "<%s> %s </%s>\n" tag text tag))
    toks;
  Buffer.add_string b "</tokens>\n";
  Buffer.contents b

(* ===================== CompilationEngine ===================== *)

type engine = {
  toks : token array;
  mutable pos : int;
  out : Buffer.t;
  mutable depth : int;
}

let make_engine toks = { toks; pos = 0; out = Buffer.create 65536; depth = 0 }

let cur e = e.toks.(e.pos)
let peek e = if e.pos + 1 < Array.length e.toks then Some e.toks.(e.pos + 1) else None

let write_line e s =
  Buffer.add_string e.out (String.make (2 * e.depth) ' ');
  Buffer.add_string e.out s;
  Buffer.add_char e.out '\n'

let open_tag e name = write_line e ("<" ^ name ^ ">"); e.depth <- e.depth + 1
let close_tag e name = e.depth <- e.depth - 1; write_line e ("</" ^ name ^ ">")

(* Writes the current token as a terminal element and advances the input. *)
let emit e =
  let tag, text = tag_and_text (cur e) in
  write_line e (Printf.sprintf "<%s> %s </%s>" tag text tag);
  e.pos <- e.pos + 1

let is_sym e c = (match cur e with Symbol x -> x = c | _ -> false)
let is_kw e k = (match cur e with Keyword x -> x = k | _ -> false)
let is_kw_in e ks = (match cur e with Keyword x -> List.mem x ks | _ -> false)

(* process(str) of the lecture: expects the given symbol, writes it, advances *)
let eat_sym e c =
  if is_sym e c then emit e
  else failwith (Printf.sprintf "syntax error: expected '%c' at token %d" c e.pos)

let eat_kw e k =
  if is_kw e k then emit e
  else failwith (Printf.sprintf "syntax error: expected '%s' at token %d" k e.pos)

(* type / className / varName / subroutineName have no compileXxx method:
   they are a single terminal, so emit handles them directly. *)

let ops = "+-*/&|<>="
let is_op e = (match cur e with Symbol c -> String.contains ops c | _ -> false)

(* ---- expressions ---- *)

let rec compile_expression e =
  open_tag e "expression";
  compile_term e;
  while is_op e do
    emit e;            (* the operator *)
    compile_term e
  done;
  close_tag e "expression"

and compile_term e =
  open_tag e "term";
  (match cur e with
   | IntConst _ | StringConst _ | Keyword _ -> emit e
   | Symbol '(' ->
       emit e; compile_expression e; eat_sym e ')'
   | Symbol ('-' | '~') ->
       emit e; compile_term e                       (* unaryOp term *)
   | Identifier _ ->
       (* LL(2): one lookahead token decides which kind of term this is *)
       (match peek e with
        | Some (Symbol '[') ->                      (* arr[expr] *)
            emit e; emit e; compile_expression e; eat_sym e ']'
        | Some (Symbol '(') ->                      (* f(args) *)
            emit e; emit e; ignore (compile_expression_list e); eat_sym e ')'
        | Some (Symbol '.') ->                      (* Obj.f(args) *)
            emit e; emit e; emit e; eat_sym e '(';
            ignore (compile_expression_list e); eat_sym e ')'
        | _ -> emit e)                              (* plain variable *)
   | Symbol c -> failwith (Printf.sprintf "syntax error: unexpected '%c'" c));
  close_tag e "term"

(* returns the number of expressions in the list *)
and compile_expression_list e : int =
  open_tag e "expressionList";
  let count = ref 0 in
  if not (is_sym e ')') then begin
    compile_expression e; incr count;
    while is_sym e ',' do
      emit e; compile_expression e; incr count
    done
  end;
  close_tag e "expressionList";
  !count

(* ---- statements ---- *)

let rec compile_statements e =
  open_tag e "statements";
  let continue = ref true in
  while !continue do
    if is_kw e "let" then compile_let e
    else if is_kw e "if" then compile_if e
    else if is_kw e "while" then compile_while e
    else if is_kw e "do" then compile_do e
    else if is_kw e "return" then compile_return e
    else continue := false
  done;
  close_tag e "statements"

and compile_let e =
  open_tag e "letStatement";
  eat_kw e "let";
  emit e;                                   (* varName *)
  if is_sym e '[' then begin
    emit e; compile_expression e; eat_sym e ']'
  end;
  eat_sym e '=';
  compile_expression e;
  eat_sym e ';';
  close_tag e "letStatement"

and compile_if e =
  open_tag e "ifStatement";
  eat_kw e "if";
  eat_sym e '('; compile_expression e; eat_sym e ')';
  eat_sym e '{'; compile_statements e; eat_sym e '}';
  if is_kw e "else" then begin
    emit e;
    eat_sym e '{'; compile_statements e; eat_sym e '}'
  end;
  close_tag e "ifStatement"

and compile_while e =
  open_tag e "whileStatement";
  eat_kw e "while";
  eat_sym e '('; compile_expression e; eat_sym e ')';
  eat_sym e '{'; compile_statements e; eat_sym e '}';
  close_tag e "whileStatement"

and compile_do e =
  open_tag e "doStatement";
  eat_kw e "do";
  (* subroutineCall: name '(' list ')'  |  name '.' name '(' list ')' *)
  emit e;
  if is_sym e '.' then begin emit e; emit e end;
  eat_sym e '(';
  ignore (compile_expression_list e);
  eat_sym e ')';
  eat_sym e ';';
  close_tag e "doStatement"

and compile_return e =
  open_tag e "returnStatement";
  eat_kw e "return";
  if not (is_sym e ';') then compile_expression e;
  eat_sym e ';';
  close_tag e "returnStatement"

(* ---- program structure ---- *)

(* shared by classVarDec / varDec / parameter lists: ',' separated names *)
let compile_var_names e =
  emit e;                                   (* first varName *)
  while is_sym e ',' do emit e; emit e done

let compile_var_dec e =
  open_tag e "varDec";
  eat_kw e "var";
  emit e;                                   (* type *)
  compile_var_names e;
  eat_sym e ';';
  close_tag e "varDec"

let compile_class_var_dec e =
  open_tag e "classVarDec";
  emit e;                                   (* static | field *)
  emit e;                                   (* type *)
  compile_var_names e;
  eat_sym e ';';
  close_tag e "classVarDec"

let compile_parameter_list e =
  open_tag e "parameterList";
  if not (is_sym e ')') then begin
    emit e; emit e;                         (* type varName *)
    while is_sym e ',' do emit e; emit e; emit e done
  end;
  close_tag e "parameterList"

let compile_subroutine_body e =
  open_tag e "subroutineBody";
  eat_sym e '{';
  while is_kw e "var" do compile_var_dec e done;
  compile_statements e;
  eat_sym e '}';
  close_tag e "subroutineBody"

let compile_subroutine e =
  open_tag e "subroutineDec";
  emit e;                                   (* constructor | function | method *)
  emit e;                                   (* void | type *)
  emit e;                                   (* subroutineName *)
  eat_sym e '(';
  compile_parameter_list e;
  eat_sym e ')';
  compile_subroutine_body e;
  close_tag e "subroutineDec"

let compile_class e =
  open_tag e "class";
  eat_kw e "class";
  emit e;                                   (* className *)
  eat_sym e '{';
  while is_kw_in e [ "static"; "field" ] do compile_class_var_dec e done;
  while is_kw_in e [ "constructor"; "function"; "method" ] do compile_subroutine e done;
  eat_sym e '}';
  close_tag e "class"

(* ===================== JackAnalyzer (driver) ===================== *)

let write_file path text =
  let oc = open_out_bin path in
  output_string oc text;
  close_out oc

let analyze_file (src : string) : unit =
  let base = Filename.chop_suffix src ".jack" in
  let toks = tokenize (read_file src) in
  write_file (base ^ "T.xml") (tokens_xml toks);
  let e = make_engine toks in
  compile_class e;
  write_file (base ^ ".xml") (Buffer.contents e.out);
  Printf.printf "%s -> %sT.xml, %s.xml\n" src base base

let () =
  if Array.length Sys.argv < 2 then begin
    Printf.eprintf "usage: %s <Xxx.jack | folder>\n" Sys.argv.(0);
    exit 1
  end;
  let path = Sys.argv.(1) in
  if Sys.is_directory path then
    Sys.readdir path |> Array.to_list
    |> List.filter (fun f -> Filename.check_suffix f ".jack")
    |> List.sort compare
    |> List.iter (fun f -> analyze_file (Filename.concat path f))
  else analyze_file path
