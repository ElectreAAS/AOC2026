let parse_int = function
  | 'r' -> 0
  | 'o' -> 1
  | 'y' -> 2
  | 'g' -> 3
  | 'b' -> 4
  | 'v' -> 5
  | c -> invalid_arg (Char.escaped c)

let distance current target =
  match (6 + target - current) mod 6 with 0 -> 6 | n -> n

let one_step current program =
  let rec aux i =
    if i = 6 then (current, 0)
    else
      let index = (6 + current - i) mod 6 in
      let get = program.(index) in
      if get > 0 then (
        program.(index) <- get - 1;
        (index, distance current index))
      else aux (i + 1)
  in
  aux 0

let all_steps program =
  let rec aux current steps =
    let next, step = one_step current program in
    if step = 0 then steps else aux next (steps + step)
  in
  aux 0 0

let day _display _pool input_buffer =
  let line = Eio.Buf_read.line input_buffer in
  let program = Array.make 6 0 in
  String.iter
    (fun c ->
      let n = parse_int c in
      program.(n) <- program.(n) + 1)
    line;
  string_of_int (all_steps program)
