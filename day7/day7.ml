open Extensions

type equation =
  | Relative of string * string * float * float
  | Between of string * (string * string)

let parse_line line =
  let parse_at line =
    Scanf.sscanf_opt line "%s is at %f,%f" (fun name x y ->
        Either.Left (name, (x, y)))
  in
  let parse_rel line =
    Scanf.sscanf_opt line "%s is %f,%f from %s" (fun name x y rel ->
        Either.Right (Relative (name, rel, x, y)))
  in
  let parse_tween line =
    Scanf.sscanf_opt line "%s is between %s and %s" (fun name l r ->
        Either.Right (Between (name, (l, r))))
  in
  let parsers = [ parse_at; parse_rel; parse_tween ] in
  Option.get @@ List.find_map (fun f -> f line) parsers

let pp_eq fmt = function
  | Relative (name, friend, dx, dy) ->
      Format.fprintf fmt "%s = %s ± (%f, %f)" name friend dx dy
  | Between (name, (l, r)) -> Format.fprintf fmt "%s = (%s + %s) / 2" name l r

module EqSet = Set.Make (struct
  type t = equation

  let compare l r =
    match (l, r) with
    | Relative _, Between _ -> -1
    | Between _, Relative _ -> 1
    | Relative _, Relative _ | Between _, Between _ -> Repr.compare l r
end)

let parse_all lines =
  Seq.fold_left
    (fun (map, set) line ->
      match parse_line line with
      | Either.Left (name, (x, y)) -> (StringMap.add name (x, y) map, set)
      | Either.Right eq -> (map, EqSet.add eq set))
    (StringMap.empty, EqSet.empty)
    lines

let between (lx, ly) (rx, ry) = ((lx + rx) / 2, (ly + ry) / 2)

let clique_of target eqs =
  let find_refs target =
    EqSet.fold
      (fun eq (seen, eqs) ->
        match eq with
        | Relative (from_, to_, _, _) ->
            if from_ = target || to_ = target then
              (StringSet.add from_ (StringSet.add to_ seen), EqSet.add eq eqs)
            else (seen, eqs)
        | Between (from_, (l, r)) ->
            if from_ = target || l = target || r = target then
              ( StringSet.add from_ (StringSet.add l (StringSet.add r seen)),
                EqSet.add eq eqs )
            else (seen, eqs))
      eqs
      (StringSet.empty, EqSet.empty)
  in
  let rec aux eqs seen = function
    | [] -> (seen, eqs)
    | t :: ts ->
        let t_neighs, t_eqs = find_refs t in
        let new_neighs = StringSet.diff t_neighs seen in
        aux (EqSet.union eqs t_eqs)
          (StringSet.union seen new_neighs)
          (ts @ StringSet.elements new_neighs)
  in
  aux EqSet.empty (StringSet.singleton target) [ target ]

let to_matrix target map eqs =
  let neighs, clique = clique_of target eqs in
  let vars_indexed =
    StringSet.to_seq neighs
    |> Seq.mapi (fun i name -> (name, i))
    |> StringMap.of_seq
  in
  let filtered_map =
    StringMap.filter (fun name _ -> StringSet.mem name neighs) map
  in
  Printf.printf "Before shrinking, we had %d knowns and %d equations.\n"
    (StringMap.cardinal map) (EqSet.cardinal eqs);
  Printf.printf "After shrinking, we have %d knowns and %d equations.\n"
    (StringMap.cardinal filtered_map)
    (EqSet.cardinal clique);
  let nb_variables = StringSet.cardinal neighs in
  Printf.printf "Number of useful variables: %d\n%!" nb_variables;
  let width = (nb_variables * 2) + 1 in
  let height = (EqSet.cardinal eqs + StringMap.cardinal filtered_map) * 2 in
  let matrix = Array.make_matrix width height 0.0 in
  let index_of name = StringMap.find name vars_indexed * 2 in
  let rec pop_eqs y eqs =
    match eqs () with
    | Seq.Nil -> ()
    | Seq.Cons (eq, rest) ->
        begin match eq with
        | Relative (name, from, dx, dy) ->
            let index = index_of name in
            let from_index = index_of from in
            (* Ax = Bx + dx -> Ax - Bx = dx *)
            matrix.(index).(y) <- 1.0;
            matrix.(from_index).(y) <- -1.0;
            matrix.(width - 1).(y) <- dx;
            (* Ay = By + dy -> Ay - By = dy *)
            matrix.(index + 1).(y + 1) <- 1.0;
            matrix.(from_index + 1).(y + 1) <- -1.0;
            matrix.(width - 1).(y + 1) <- dy
        | Between (name, (l, r)) ->
            let index = index_of name in
            let l_index = index_of l and r_index = index_of r in
            (* Ax = (Lx + Rx) / 2 -> Ax - Lx/2 - Rx/2 = 0 *)
            matrix.(index).(y) <- 1.0;
            matrix.(l_index).(y) <- -0.5;
            matrix.(r_index).(y) <- -0.5;
            (* Ay = (Ly + Ry) / 2 -> Ay - Ly/2 - Ry/2 = 0 *)
            matrix.(index + 1).(y) <- 1.0;
            matrix.(l_index + 1).(y) <- -0.5;
            matrix.(r_index + 1).(y) <- -0.5
        end;
        pop_eqs (y + 2) rest
  in
  let rec pop_knowns y knowns =
    match knowns () with
    | Seq.Nil -> ()
    | Seq.Cons ((name, (nx, ny)), rest) ->
        let index = index_of name in
        matrix.(index).(y) <- 1.0;
        matrix.(width - 1).(y) <- nx;
        matrix.(index + 1).(y + 1) <- 1.0;
        matrix.(width - 1).(y + 1) <- ny;
        pop_knowns (y + 2) rest
  in
  pop_eqs 0 (EqSet.to_seq eqs);
  pop_knowns (EqSet.cardinal eqs * 2) (StringMap.to_seq filtered_map);
  (index_of target, matrix)

let solve matrix =
  let width = Array.length matrix and height = Array.length matrix.(0) in
  let swap y1 y2 =
    for x = 0 to width - 1 do
      let tmp = matrix.(x).(y1) in
      matrix.(x).(y1) <- matrix.(x).(y2);
      matrix.(x).(y2) <- tmp
    done
  in
  let mult_by y factor =
    for x = 0 to width - 1 do
      matrix.(x).(y) <- matrix.(x).(y) *. factor
    done
  in
  let add_scaled_row src factor dst =
    for x = 0 to width - 1 do
      matrix.(x).(dst) <- matrix.(x).(dst) +. (matrix.(x).(src) *. factor)
    done
  in
  let rec find_pivot x y =
    if y = height then None
    else if matrix.(x).(y) <> 0.0 then Some y
    else find_pivot x (y + 1)
  in
  let eliminate pivot_x pivot_y =
    let pivot_value = matrix.(pivot_x).(pivot_y) in
    for y = pivot_y + 1 to height - 1 do
      match matrix.(pivot_x).(y) with
      | 0.0 -> ()
      | f -> add_scaled_row pivot_y (f /. pivot_value *. -1.0) y
    done
  in
  let rec forward_elim x y_so_far =
    if x = width - 1 then ()
    else
      (* Find pivot: first row [>= y_so_far] that has x set to non-zero. *)
      match find_pivot x y_so_far with
      | None -> forward_elim (x + 1) y_so_far
      | Some pivot_y ->
          swap y_so_far pivot_y;
          eliminate x pivot_y;
          forward_elim (x + 1) (y_so_far + 1)
  in
  let rec find_leading_entry x y =
    if x = width - 1 then None
    else if matrix.(x).(y) <> 0.0 then Some x
    else find_leading_entry (x + 1) y
  in
  let back_elim lead_x lead_y =
    for y = lead_y - 1 downto 0 do
      match matrix.(lead_x).(y) with
      | 0.0 -> ()
      | f -> add_scaled_row lead_y (f *. -1.0) y
    done
  in
  let rec back_subst y =
    if y >= 0 then
      match find_leading_entry 0 y with
      | None -> back_subst (y - 1)
      | Some lead_x ->
          let lead_value = matrix.(lead_x).(y) in
          if lead_value <> 1.0 then mult_by y (1.0 /. lead_value);
          back_elim lead_x y;
          back_subst (y - 1)
  in
  forward_elim 0 0;
  back_subst (height - 1)

let value_of_solved target matrix =
  let width = Array.length matrix and height = Array.length matrix.(0) in
  let rec aux y =
    if y = height then failwith "Couldn't find a row with target non-zero";
    match matrix.(target).(y) with
    | 0.0 -> aux (y + 1)
    | 1.0 ->
        assert (matrix.(target + 1).(y + 1) = 1.0);
        (matrix.(width - 1).(y), matrix.(width - 1).(y + 1))
    | f -> failwith (Printf.sprintf "Found non-one value %f" f)
  in
  aux 0

let print_map map = StringMap.pp Format.std_formatter map

let day _display _pool input_buffer =
  let knowns, eqs = parse_all (Eio.Buf_read.lines input_buffer) in
  let target = if EqSet.cardinal eqs < 10 then "SHOVEL" else "X" in
  let target_index, matrix = to_matrix target knowns eqs in
  Printf.printf "wow big matrix: %d x %d\n" (Array.length matrix)
    (Array.length matrix.(0));
  solve matrix;
  let x, y = value_of_solved target_index matrix in
  Printf.sprintf "%f, %f" x y
