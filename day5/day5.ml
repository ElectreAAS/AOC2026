type instr =
  | Add of int
  | Mult of int
  | Div of int
  | Transmute of char * char
  | Octal
  | Backspace

let parse_instr token =
  let parse_add token = Scanf.sscanf_opt token "[%d]" (fun n -> Add n) in
  let parse_mult token = Scanf.sscanf_opt token "[*%d]" (fun n -> Mult n) in
  let parse_div token = Scanf.sscanf_opt token "[/%d]" (fun n -> Div n) in

  let parse_trans token =
    Scanf.sscanf_opt token "[%c->%c]" (fun l r -> Transmute (l, r))
  in
  let parse_oct = function "[oct]" -> Some Octal | _ -> None in
  let parse_bksp = function "[bksp]" -> Some Backspace | _ -> None in
  let parsers =
    [ parse_add; parse_mult; parse_div; parse_trans; parse_oct; parse_bksp ]
  in
  Option.get @@ List.find_map (fun f -> f token) parsers

let parse_all line =
  let tokens = String.split_on_char ' ' line in
  List.map parse_instr tokens |> Array.of_list

let exec_one instr state =
  match instr with
  | Add n -> (state * 10) + n
  | Mult n -> state * n
  | Div n -> state / n
  | Transmute (from_, to_) ->
      let string_rep = string_of_int state in
      let transmuted =
        String.map (fun c -> if c = from_ then to_ else c) string_rep
      in
      int_of_string transmuted
  | Octal -> int_of_string (Printf.sprintf "%o" state)
  | Backspace -> state / 10

module IntSet = Set.Make (struct
  type t = int

  let compare = compare
end)

let try_all instrs =
  let nb_instrs = Array.length instrs in
  let rec layer ~prev ~acc i =
    if i = nb_instrs then acc
    else
      let acc' =
        IntSet.fold
          (fun state a -> IntSet.add (exec_one instrs.(i) state) a)
          prev acc
      in
      layer ~prev ~acc:acc' (i + 1)
  in
  let l0 = IntSet.singleton 0 in
  let l1 = layer ~prev:l0 ~acc:IntSet.empty 0 in
  let l2 = layer ~prev:l1 ~acc:IntSet.empty 0 in
  let l3 = layer ~prev:l2 ~acc:IntSet.empty 0 in
  IntSet.fold ( + ) l3 0

let day _display _pool input_buffer =
  let line = Eio.Buf_read.line input_buffer in
  let instrs = parse_all line in
  try_all instrs
