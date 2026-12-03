type square = (int * int) * int
(** (x,y) coordinates of the top-left vertex + size. *)

type data = square list array array
(** For each cell, a list of squares it can belong to. *)

let possibles (x, y) size : square list =
  let rec aux l len =
    if len = size then l
    else
      let top_left =
        if x - len > 0 && y - len > 0 then Some ((x - len - 1, y - len - 1), len)
        else None
      in
      let top_right =
        if x + len + 1 < size && y - len > 0 then Some ((x, y - len - 1), len)
        else None
      in
      let bot_left =
        if x - len > 0 && y + len + 1 < size then Some ((x - len - 1, y), len)
        else None
      in
      let bot_right =
        if x + len + 1 < size && y + len + 1 < size then Some ((x, y), len)
        else None
      in
      let this =
        List.filter_map Fun.id [ top_left; top_right; bot_left; bot_right ]
      in
      aux (this @ l) (len + 1)
  in
  aux [] 0

let vertices_of ((x, y), size) =
  [ (x, y); (x + size + 1, y); (x, y + size + 1); (x + size + 1, y + size + 1) ]

let sweep data bin =
  let size = Array.length data in
  let rec aux x y =
    if x = size then aux 0 (y + 1)
    else if y = size then ()
    else if bin.(x).(y) then aux (x + 1) y
    else
      let squares = data.(x).(y) in
      data.(x).(y) <- [];
      List.iter
        (fun sq ->
          let vertices = vertices_of sq in
          List.iter
            (fun (a, b) ->
              let get = data.(a).(b) in
              data.(a).(b) <- List.filter (fun sq' -> sq <> sq') get)
            vertices)
        squares;
      aux (x + 1) y
  in
  aux 0 0

let init size : data =
  Array.init_matrix size size (fun x y -> possibles (x, y) size)

let parse input_buffer =
  let first_line = Eio.Buf_read.line input_buffer in
  let size = String.length first_line in
  let bin = Array.make_matrix size size false in
  let lines () = Seq.Cons (first_line, Eio.Buf_read.lines input_buffer) in
  Seq.iteri
    (fun y line ->
      String.iteri (fun x c -> if c = '#' then bin.(x).(y) <- true) line)
    lines;
  (init size, bin)

let count data =
  let count =
    Array.fold_left
      (fun acc arr ->
        Array.fold_left (fun acc' cell -> acc' + List.length cell) acc arr)
      0 data
  in
  count / 4

let day _display _pool input_buffer =
  let data, bin = parse input_buffer in
  sweep data bin;
  count data
