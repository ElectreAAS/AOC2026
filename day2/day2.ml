type colour = Red | Orange | Yellow | Green | Blue | Violet

let colour_to_char = function
  | Red -> 'r'
  | Orange -> 'o'
  | Yellow -> 'y'
  | Green -> 'g'
  | Blue -> 'b'
  | Violet -> 'v'

let colour_to_int = function
  | Red -> 0
  | Orange -> 1
  | Yellow -> 2
  | Green -> 3
  | Blue -> 4
  | Violet -> 5

let parse_colour = function
  | 'r' -> Red
  | 'o' -> Orange
  | 'y' -> Yellow
  | 'g' -> Green
  | 'b' -> Blue
  | 'v' -> Violet
  | c -> invalid_arg (Char.escaped c)

let parse_int = function
  | 'r' -> 0
  | 'o' -> 1
  | 'y' -> 2
  | 'g' -> 3
  | 'b' -> 4
  | 'v' -> 5
  | c -> invalid_arg (Char.escaped c)

let field =
  let one = List.to_seq [ Red; Orange; Yellow; Green; Blue; Violet ] in
  Seq.cycle one

let step current target =
  match (6 + target - current) mod 6 with 0 -> 6 | n -> n

let day _display _pool input_buffer =
  let line = Eio.Buf_read.line input_buffer in
  let program = Array.init (String.length line) (fun i -> parse_int line.[i]) in
  let _final, steps =
    Array.fold_left
      (fun (current, steps) e ->
        let s = step current e in
        (e, steps + s))
      (0, 0) program
  in
  steps
