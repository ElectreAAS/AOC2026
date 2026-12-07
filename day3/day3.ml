type square = { top_left : int * int; right_top : int * int }
(** [top_left] is the top-most, then left-most.

    [right_top] is the right-most first, then top-most. *)

(** Given a [square], derive the other 2 vertices. *)
let vertices_of { top_left; right_top } =
  let x1, y1 = top_left and x2, y2 = right_top in
  let dx = x2 - x1 in
  let dy = y2 - y1 in
  ((x2 - dy, y2 + dx), (x1 - dy, y1 + dx))

(** All the squares where [x, y] is the [top_left]. *)
let possible_squares (x, y) size : square list =
  let rec aux acc dx dy =
    if
      (* too far right *)
      x + dx >= size
      (* too far bottom *) || y + dx + dy >= size
      ||
      (* too far left *)
      x - dy < 0
    then if dx = 1 then acc else aux acc 1 (dy + 1)
    else
      aux
        ({ top_left = (x, y); right_top = (x + dx, y + dy) } :: acc)
        (dx + 1) dy
  in
  aux [] 1 0

let parse input_buffer =
  let first_line = Eio.Buf_read.line input_buffer in
  let size = String.length first_line in
  let bin = Array.make_matrix size size false in
  let lines () = Seq.Cons (first_line, Eio.Buf_read.lines input_buffer) in
  Seq.iteri
    (fun y line ->
      String.iteri (fun x c -> if c = '#' then bin.(x).(y) <- true) line)
    lines;
  bin

(** Check if all the vertices of [sq] are present in [bin].

    Assumes [sq] is possible = not out of bounds. *)
let check sq bin =
  (* no need to check top_left, we are only here if it is true. *)
  let { top_left = _; right_top = x1, y1 } = sq in
  let (x2, y2), (x3, y3) = vertices_of sq in
  bin.(x1).(y1) && bin.(x2).(y2) && bin.(x3).(y3)

let count_squares bin =
  let size = Array.length bin in
  let rec aux count (x, y) =
    if x = size - 1 then aux count (0, y + 1)
    else if y = size - 1 then count
    else
      let squares =
        if bin.(x).(y) then
          let possibles = possible_squares (x, y) size in
          List.fold_left
            (fun acc sq -> if check sq bin then acc + 1 else acc)
            0 possibles
        else 0
      in
      aux (count + squares) (x + 1, y)
  in
  aux 0 (0, 0)

let day _display _pool input_buffer =
  let bin = parse input_buffer in
  string_of_int (count_squares bin)
