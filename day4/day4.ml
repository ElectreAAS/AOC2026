type colour = Red | Orange | Yellow | Green | Violet | Blue

let parse_colour = function
  | '?' -> None
  | c ->
      let colour =
        match c with
        | 'r' -> Red
        | 'o' -> Orange
        | 'y' -> Yellow
        | 'g' -> Green
        | 'v' -> Violet
        | 'b' -> Blue
        | c -> invalid_arg (Char.escaped c)
      in
      Some colour

let parse_line line =
  Array.init (String.length line) (fun i -> parse_colour line.[i])

let colcount line =
  let len = Array.length line in
  let rec aux r o y g b v i =
    if i = len then r + o + y + g + b + v
    else
      match line.(i) with
      | None -> aux r o y g b v (i + 1)
      | Some Red -> aux 1 o y g b v (i + 1)
      | Some Orange -> aux r 1 y g b v (i + 1)
      | Some Yellow -> aux r o 1 g b v (i + 1)
      | Some Green -> aux r o y 1 b v (i + 1)
      | Some Blue -> aux r o y g 1 v (i + 1)
      | Some Violet -> aux r o y g b 1 (i + 1)
  in
  aux 0 0 0 0 0 0 0

let barcode line =
  let lower_bound = max 1 (colcount line) in
  let len = Array.length line in
  let rec check_period ~period =
    let rec can_unify ~offset =
      let rec can_unify_one colour reps =
        let index = offset + (period * reps) in
        index >= len
        ||
        let scrutinee = line.(index) in
        match colour with
        | None -> can_unify_one scrutinee (reps + 1)
        | Some c ->
            Option.for_all (( = ) c) scrutinee && can_unify_one colour (reps + 1)
      in
      offset = period || (can_unify_one None 0 && can_unify ~offset:(offset + 1))
    in
    if period = len || can_unify ~offset:0 then period
    else check_period ~period:(period + 1)
  in
  check_period ~period:lower_bound

let day _display _pool input_buffer =
  let seq = Eio.Buf_read.lines input_buffer in
  let full_line = String.concat "" (List.of_seq seq) in
  string_of_int (barcode (parse_line full_line))
