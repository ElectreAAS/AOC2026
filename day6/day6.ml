module IntMap = Map.Make (struct
  type t = int

  let compare = compare
end)

module IntSet = struct
  include Set.Make (struct
    type t = int

    let compare = compare
  end)

  let pp t =
    let contents = to_list t |> List.map string_of_int |> String.concat "; " in
    "#{" ^ contents ^ "}"
end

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

let day display _pool input_buffer =
  let map = parse_all input_buffer in
  let grid_size = (int_of_float (sqrt (float (IntMap.cardinal map))) / 2) + 1 in
  if display then
    Printf.printf "Map of size %d, grid_size is %d\n%!" (IntMap.cardinal map)
      grid_size;
  let t1, t2, t3, final =
    if grid_size = 2 then ((11, 20), (10, 22), (12, 20), 7)
    else ((47, 30), (29, 59), (56, 35), 2026)
  in
  if display then
    Printf.printf "Targets are (%d,%d), (%d,%d), (%d,%d) and %d\n%!" (fst t1)
      (snd t1) (fst t2) (snd t2) (fst t3) (snd t3) final;
  let grid = Array.make_matrix grid_size grid_size 0 in
  let corners = IntMap.filter (fun _ v -> IntSet.cardinal v = 2) map in
  let corner, _ = IntMap.choose corners in
  if display then Printf.printf "Found corner %d\n%!" corner;
  grid.(0).(0) <- corner;
  let rec go_diag xy =
    let up_left = grid.(xy - 1).(xy - 1) in
    if xy = grid_size then (up_left, up_left)
    else (
      if display then Printf.printf "Going diagonally at position %d\n%!" xy;
      let n_upleft = IntMap.find up_left map in
      let n_upleft' =
        if IntSet.cardinal n_upleft = 2 then n_upleft
        else
          IntSet.filter
            (fun n ->
              n <> grid.(xy - 2).(xy - 1) && n <> grid.(xy - 1).(xy - 2))
            n_upleft
      in
      match n_upleft' |> IntSet.to_list with
      | [ up; left ] ->
          grid.(xy).(xy - 1) <- up;
          grid.(xy - 1).(xy) <- left;
          let n_up = IntMap.find up map and n_left = IntMap.find left map in
          if display then
            Printf.printf
              "Found up:%d (with neighs %s) and left:%d (with neighs %s)\n%!" up
              (IntSet.pp n_up) left (IntSet.pp n_left);
          let intersection = IntSet.inter n_up n_left in
          assert (IntSet.cardinal intersection = 2);
          let self =
            IntSet.choose (IntSet.filter (fun n -> n <> up_left) intersection)
          in
          grid.(xy).(xy) <- self;
          go_diag (xy + 1)
      | _ ->
          failwith
            (Printf.sprintf
               "%d should have 2 filtered neighbours, instead has %s\n%!"
               up_left (IntSet.pp n_upleft')))
  in
  let l, r = go_diag 1 in
  Printf.sprintf "%d, %d" l r
