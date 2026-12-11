open Extensions

type equation =
  | At of string * float * float
  | Relative of string * string * float * float
  | Between of string * (string * string)

let parse_line line =
  let parse_at line =
    Scanf.sscanf_opt line "%s is at %f,%f" (fun name x y -> At (name, x, y))
  in
  let parse_rel line =
    Scanf.sscanf_opt line "%s is %f,%f from %s" (fun name x y rel ->
        Relative (name, rel, x, y))
  in
  let parse_tween line =
    Scanf.sscanf_opt line "%s is between %s and %s" (fun name l r ->
        Between (name, (l, r)))
  in
  let parsers = [ parse_at; parse_rel; parse_tween ] in
  Option.get @@ List.find_map (fun f -> f line) parsers

let pp_eq fmt = function
  | At (name, x, y) -> Format.fprintf fmt "%s is at %f,%f" name x y
  | Relative (name, friend, dx, dy) ->
      Format.fprintf fmt "%s is %f,%f from %s" name dx dy friend
  | Between (name, (l, r)) ->
      Format.fprintf fmt "%s is between %s and %s" name l r

module EqSet = Set.Make (struct
  type t = equation

  let compare l r =
    match (l, r) with
    | At _, (Relative _ | Between _) -> -1
    | (Relative _ | Between _), At _ -> 1
    | Relative _, Between _ -> -1
    | Between _, Relative _ -> 1
    | At _, At _ | Relative _, Relative _ | Between _, Between _ ->
        Repr.compare l r
end)

let parse_all lines =
  let nb_vars, nb_eqs, indices, eqs =
    Seq.fold_left
      (fun (nb_vars, nb_eqs, indices, eqs) line ->
        let eq = parse_line line in
        let nb_eqs = nb_eqs + 1 in
        let eqs = EqSet.add eq eqs in
        match eq with
        | At (name, _, _) ->
            begin match StringMap.find_opt name indices with
            | None ->
                (nb_vars + 1, nb_eqs, StringMap.add name nb_vars indices, eqs)
            | Some _ -> (nb_vars, nb_eqs, indices, eqs)
            end
        | Relative (name, friend, _, _) -> begin
            let nb_vars, indices =
              match StringMap.find_opt name indices with
              | None -> (nb_vars + 1, StringMap.add name nb_vars indices)
              | Some _ -> (nb_vars, indices)
            in
            let nb_vars, indices =
              match StringMap.find_opt friend indices with
              | None -> (nb_vars + 1, StringMap.add friend nb_vars indices)
              | Some _ -> (nb_vars, indices)
            in
            (nb_vars, nb_eqs, indices, eqs)
          end
        | Between (name, (l, r)) -> begin
            let nb_vars, indices =
              match StringMap.find_opt name indices with
              | None -> (nb_vars + 1, StringMap.add name nb_vars indices)
              | Some _ -> (nb_vars, indices)
            in
            let nb_vars, indices =
              match StringMap.find_opt l indices with
              | None -> (nb_vars + 1, StringMap.add l nb_vars indices)
              | Some _ -> (nb_vars, indices)
            in
            let nb_vars, indices =
              match StringMap.find_opt r indices with
              | None -> (nb_vars + 1, StringMap.add r nb_vars indices)
              | Some _ -> (nb_vars, indices)
            in
            (nb_vars, nb_eqs, indices, eqs)
          end)
      (0, 0, StringMap.empty, EqSet.empty)
      lines
  in
  (nb_vars, nb_eqs, indices, eqs)

let to_matrix ~nb_vars ~nb_eqs indices eqs =
  let width = (nb_vars * 2) + 1 in
  let height = nb_eqs * 2 in
  let matrix = Array.make_matrix width height 0.0 in
  let index_of name =
    let i = StringMap.find name indices in
    (i * 2, (i * 2) + 1)
  in
  let rec populate y eqs =
    match eqs () with
    | Seq.Nil -> ()
    | Seq.Cons (eq, rest) ->
        begin match eq with
        | At (name, at_x, at_y) ->
            let nx, ny = index_of name in
            (* Nx = at_y *)
            matrix.(nx).(y) <- 1.0;
            matrix.(width - 1).(y) <- at_x;
            (* Ny = at_y *)
            matrix.(ny).(y + 1) <- 1.0;
            matrix.(width - 1).(y + 1) <- at_y
        | Relative (name, friend, dx, dy) ->
            let nx, ny = index_of name in
            let fx, fy = index_of friend in
            (* Nx = Fx + dx -> Nx - Fx = dx *)
            matrix.(nx).(y) <- 1.0;
            matrix.(fx).(y) <- -1.0;
            matrix.(width - 1).(y) <- dx;
            (* Ny = Fy + dy -> Ny - Fy = dy *)
            matrix.(ny).(y + 1) <- 1.0;
            matrix.(fy).(y + 1) <- -1.0;
            matrix.(width - 1).(y + 1) <- dy
        | Between (name, (l, r)) ->
            let nx, ny = index_of name in
            let lx, ly = index_of l and rx, ry = index_of r in
            (* Nx = (Lx + Rx) / 2 -> Nx - Lx/2 - Rx/2 = 0 *)
            matrix.(nx).(y) <- 1.0;
            matrix.(lx).(y) <- -0.5;
            matrix.(rx).(y) <- -0.5;
            (* Ny = (Ly + Ry) / 2 -> Ny - Ly/2 - Ry/2 = 0 *)
            matrix.(ny).(y + 1) <- 1.0;
            matrix.(ly).(y + 1) <- -0.5;
            matrix.(ry).(y + 1) <- -0.5
        end;
        populate (y + 2) rest
  in
  populate 0 (EqSet.to_seq eqs);
  matrix

let pp_grid matrix =
  let width = Array.length matrix and height = Array.length matrix.(0) in
  for y = 0 to height - 1 do
    Printf.printf "% 5.3f" matrix.(0).(y);
    for x = 1 to width - 1 do
      Printf.printf ", % 5.3f" matrix.(x).(y)
    done;
    Printf.printf "\n"
  done

let is_zero f = Float.abs f <= Float.epsilon
let is_non_zero f = Float.abs f > Float.epsilon
let is_one f = Float.abs (1.0 -. f) <= Float.epsilon
let is_non_one f = Float.abs (1.0 -. f) > Float.epsilon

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
  let rec find_pivot_y x y =
    if y = height then None
    else if is_non_zero matrix.(x).(y) then Some y
    else find_pivot_y x (y + 1)
  in
  let eliminate pivot_x pivot_y =
    let pivot_value = matrix.(pivot_x).(pivot_y) in
    for y = pivot_y + 1 to height - 1 do
      let f = matrix.(pivot_x).(y) in
      if is_non_zero f then
        add_scaled_row pivot_y (-1.0 *. (f /. pivot_value)) y
    done
  in
  let rec forward_elim x y =
    if x = width - 1 then ()
    else
      (* Find pivot: first row [>= y] that has x set to non-zero. *)
      match find_pivot_y x y with
      | None -> forward_elim (x + 1) y
      | Some pivot_y ->
          swap y pivot_y;
          eliminate x y;
          forward_elim (x + 1) (y + 1)
  in
  let rec find_leading_entry x y =
    if x = width - 1 then None
    else if is_non_zero matrix.(x).(y) then Some x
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
          if is_non_one lead_value then mult_by y (1.0 /. lead_value);
          back_elim lead_x y;
          back_subst (y - 1)
  in
  forward_elim 0 0;
  back_subst (height - 1);
  ()

let value_of_solved matrix =
  let width = Array.length matrix and height = Array.length matrix.(0) in
  let rec find y =
    if y = 0 then failwith "Couldn't find a pair of rows with solutions";
    let vy = matrix.(width - 2).(y) in
    if is_zero vy then find (y - 1)
    else
      let v1 = matrix.(width - 1).(y - 1) in
      let v2 = matrix.(width - 1).(y) in
      (v1, v2)
  in
  find (height - 1)

let day _display _pool input_buffer =
  let nb_vars, nb_eqs, indices, eqs =
    parse_all (Eio.Buf_read.lines input_buffer)
  in
  let target = if nb_eqs < 10 then "SHOVEL" else "X" in
  let indices =
    let tmp_name, tmp_idx =
      StringMap.filter (fun _ v -> v = nb_vars - 1) indices |> StringMap.choose
    in
    let target_idx = StringMap.find target indices in
    StringMap.add tmp_name target_idx (StringMap.add target tmp_idx indices)
  in
  let matrix = to_matrix ~nb_vars ~nb_eqs indices eqs in
  solve matrix;
  let xf, yf = value_of_solved matrix in
  let x, y = (int_of_float xf, int_of_float yf) in
  Printf.sprintf "%d,%d" x y
