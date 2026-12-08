open Extensions

let parse_line line =
  let source, targets = Scanf.sscanf line "%d-%s" (fun l r -> (l, r)) in
  (source, List.map int_of_string (String.split_on_char ',' targets))

let parse_all input_buffer =
  let seq = Eio.Buf_read.lines input_buffer in
  Seq.fold_left
    (fun set line ->
      let source, targets = parse_line line in
      List.fold_left
        (fun s target ->
          let s' =
            IntMap.update source
              (function
                | None -> Some (IntSet.singleton target)
                | Some neighs -> Some (IntSet.add target neighs))
              s
          in
          IntMap.update target
            (function
              | None -> Some (IntSet.singleton source)
              | Some neighs -> Some (IntSet.add source neighs))
            s')
        set targets)
    IntMap.empty seq

(** Fill the grid row by row, until nodes 1, 2, 3, and [final] are found. We'll
    flip it later. *)
let fill_grid grid map final =
  let size = Array.length grid in
  let seen = Array.make 4 None in
  let add_to_grid n (x, y) =
    grid.(x).(y) <- n;
    match n with
    | _ when n = final -> seen.(0) <- Some (x, y)
    | 1 | 2 | 3 -> seen.(n) <- Some (x, y)
    | _ -> ()
  in
  let corners = IntMap.filter (fun _ v -> IntSet.cardinal v = 2) map in
  let corner, _ = IntMap.choose corners in
  add_to_grid corner (0, 0);
  let rec first_row x =
    if x < size then (
      let left = grid.(x - 1).(0) in
      let n_left = IntMap.find left map in
      let self =
        if x = 1 then
          (* Pick 1 out of 2 at random. *)
          IntSet.choose n_left
        else
          let filtered =
            IntSet.filter
              (fun n ->
                n <> grid.(x - 2).(0) && IntSet.cardinal (IntMap.find n map) < 4)
              n_left
          in
          IntSet.choose filtered
      in
      add_to_grid self (x, 0);
      first_row (x + 1))
  in
  let rec rows x y =
    if y = size || Array.for_all Option.is_some seen then ()
    else if x = size then rows 0 (y + 1)
    else
      let self =
        if x = 0 then
          let top = grid.(x).(y - 1) in
          let n_top = IntMap.find top map in
          if y = 1 then
            IntSet.choose (IntSet.filter (fun n -> n <> grid.(1).(0)) n_top)
          else
            let filtered =
              IntSet.filter
                (fun n ->
                  n <> grid.(0).(y - 2)
                  && IntSet.cardinal (IntMap.find n map) < 4)
                n_top
            in
            IntSet.choose filtered
        else
          let top = grid.(x).(y - 1) and left = grid.(x - 1).(y) in
          let n_top = IntMap.find top map and n_left = IntMap.find left map in
          let filtered =
            IntSet.filter
              (fun n -> n <> grid.(x - 1).(y - 1))
              (IntSet.inter n_top n_left)
          in
          IntSet.choose filtered
      in
      add_to_grid self (x, y);
      rows (x + 1) y
  in
  first_row 1;
  rows 0 1;
  let seen' = Array.map Option.get seen in
  seen'

let turnflip ~t1 ~t2 ~t3 grid seen =
  let size = Array.length grid in
  (* Orientations: normal (up), then clockwise: right, bot, left.
     Each orientation can also be flipped once. *)
  let orientations =
    [|
      Fun.id;
      (fun (x, y) -> (size - y, x));
      (fun (x, y) -> (size - x, size - y));
      (fun (x, y) -> (y, size - x));
    |]
  in
  let flips = [| Fun.id; (fun (x, y) -> (y, x)) |] in
  let (x1, y1), (x2, y2), (x3, y3) = (t1, t2, t3) in
  let rec aux o f =
    if o = 4 then failwith "Didn't find a correct turnflip :(";
    if f = 2 then aux (o + 1) 0
    else
      let turnflipped =
        Array.map (fun s -> flips.(f) (orientations.(o) s)) seen
      in
      let xt, yt =
        let tfx1, tfy1 = turnflipped.(1) in
        (x1 - tfx1, y1 - tfy1)
      in
      let tfx2, tfy2 = turnflipped.(2) in
      let tfx3, tfy3 = turnflipped.(3) in
      if tfx2 + xt = x2 && tfy2 + yt = y2 && tfx3 + xt = x3 && tfy3 + yt = y3
      then
        let tfxf, tfyf = turnflipped.(0) in
        (tfxf + xt, tfyf + yt)
      else aux o (f + 1)
  in
  aux 0 0

let day _display _pool input_buffer =
  let map = parse_all input_buffer in
  let grid_size = int_of_float (sqrt (float (IntMap.cardinal map))) in
  let t1, t2, t3, final =
    if grid_size = 3 then ((11, 20), (10, 22), (12, 20), 7)
    else ((47, 30), (29, 59), (56, 35), 2026)
  in
  let grid = Array.make_matrix grid_size grid_size 0 in
  let seen = fill_grid grid map final in
  let xfinal, yfinal = turnflip ~t1 ~t2 ~t3 grid seen in
  Format.sprintf "%d, %d" xfinal yfinal
