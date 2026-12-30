open Extensions

type parsed_eq =
  | At of string * float * float
  | Relative of string * string * float * float
  | Between of string * (string * string)

type matrix_eq = { coefs : float IntMap.t; result : float }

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

let pp_eq fmt eq =
  let { coefs; result } = eq in
  IntMap.pp fmt (fun fmt f -> Format.fprintf fmt "% 5.3f" f) coefs;
  Format.fprintf fmt " = % 5.3f@." result

module ParsedEqSet = Set.Make (struct
  type t = parsed_eq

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
        let eqs = ParsedEqSet.add eq eqs in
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
      (0, 0, StringMap.empty, ParsedEqSet.empty)
      lines
  in
  (nb_vars, nb_eqs, indices, eqs)

let to_matrix ~nb_eqs indices eqs =
  let height = nb_eqs * 2 in
  let matrix = Array.make height { coefs = IntMap.empty; result = 0.0 } in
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
            matrix.(y) <- { coefs = IntMap.singleton nx 1.0; result = at_x };
            (* Ny = at_y *)
            matrix.(y + 1) <- { coefs = IntMap.singleton ny 1.0; result = at_y }
        | Relative (name, friend, dx, dy) ->
            let nx, ny = index_of name in
            let fx, fy = index_of friend in
            (* Nx = Fx + dx -> Nx - Fx = dx *)
            matrix.(y) <-
              {
                coefs = IntMap.add nx 1.0 (IntMap.singleton fx (-1.0));
                result = dx;
              };
            (* Ny = Fy + dy -> Ny - Fy = dy *)
            matrix.(y + 1) <-
              {
                coefs = IntMap.add ny 1.0 (IntMap.singleton fy (-1.0));
                result = dy;
              }
        | Between (name, (l, r)) ->
            let nx, ny = index_of name in
            let lx, ly = index_of l and rx, ry = index_of r in
            (* Nx = (Lx + Rx) / 2 -> Nx - Lx/2 - Rx/2 = 0 *)
            matrix.(y) <-
              {
                coefs =
                  IntMap.add nx 1.0
                    (IntMap.add lx (-0.5) (IntMap.singleton rx (-0.5)));
                result = 0.0;
              };
            (* Ny = (Ly + Ry) / 2 -> Ny - Ly/2 - Ry/2 = 0 *)
            matrix.(y + 1) <-
              {
                coefs =
                  IntMap.add ny 1.0
                    (IntMap.add ly (-0.5) (IntMap.singleton ry (-0.5)));
                result = 0.0;
              }
        end;
        populate (y + 2) rest
  in
  populate 0 (ParsedEqSet.to_seq eqs);
  matrix

let pp_grid matrix =
  let height = Array.length matrix in
  for y = 0 to height - 1 do
    pp_eq Format.std_formatter matrix.(y)
  done

let is_zero f = Float.abs f <= Float.epsilon
let is_non_zero f = Float.abs f > Float.epsilon
let is_one f = Float.abs (1.0 -. f) <= Float.epsilon
let is_non_one f = Float.abs (1.0 -. f) > Float.epsilon

let solve ~nb_vars matrix =
  let height = Array.length matrix in
  let swap y1 y2 =
    let tmp = matrix.(y1) in
    matrix.(y1) <- matrix.(y2);
    matrix.(y2) <- tmp
  in
  let mult_by y factor =
    let { coefs; result } = matrix.(y) in
    let new_coefs = IntMap.map (fun v -> v *. factor) coefs in
    let new_result = result *. factor in
    matrix.(y) <- { coefs = new_coefs; result = new_result }
  in
  let add_scaled_row src factor dst =
    let src_eq = matrix.(src) in
    let dst_eq = matrix.(dst) in
    let new_coefs =
      IntMap.fold
        (fun k v res ->
          IntMap.update k
            (fun binding ->
              let v' =
                match binding with
                | None -> v *. factor
                | Some prev -> prev +. (v *. factor)
              in
              if is_zero v' then None else Some v')
            res)
        src_eq.coefs dst_eq.coefs
    in
    let new_res = dst_eq.result +. (src_eq.result *. factor) in
    let new_eq = { coefs = new_coefs; result = new_res } in
    matrix.(dst) <- new_eq
  in
  let rec find_pivot_y x y =
    if y = height then None
    else
      let eq = matrix.(y) in
      if IntMap.mem x eq.coefs then Some y else find_pivot_y x (y + 1)
  in
  let eliminate pivot_x pivot_y =
    let pivot_eq = matrix.(pivot_y) in
    let pivot_value = IntMap.find pivot_x pivot_eq.coefs in
    for y = pivot_y + 1 to height - 1 do
      match IntMap.find_opt pivot_x matrix.(y).coefs with
      | None -> ()
      | Some f -> add_scaled_row pivot_y (-1.0 *. (f /. pivot_value)) y
    done
  in
  let rec forward_elim x y =
    if x = nb_vars * 2 then ()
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
    if x = nb_vars * 2 then None
    else if IntMap.mem x matrix.(y).coefs then Some x
    else find_leading_entry (x + 1) y
  in
  let back_elim lead_x lead_y =
    for y = lead_y - 1 downto 0 do
      match IntMap.find_opt lead_x matrix.(y).coefs with
      | None -> ()
      | Some f -> add_scaled_row lead_y (f *. -1.0) y
    done
  in
  let rec back_subst y =
    if y >= 0 then
      match find_leading_entry 0 y with
      | None -> back_subst (y - 1)
      | Some lead_x ->
          let lead_value = IntMap.find lead_x matrix.(y).coefs in
          if is_non_one lead_value then mult_by y (1.0 /. lead_value);
          back_elim lead_x y;
          back_subst (y - 1)
  in
  forward_elim 0 0;
  back_subst (height - 1)

let value_of_solved ~nb_vars matrix =
  let height = Array.length matrix in
  let x = (nb_vars * 2) - 1 in
  let rec find y =
    if y = 0 then failwith "Couldn't find a pair of rows with solutions";
    if IntMap.mem x matrix.(y).coefs then
      let v1 = matrix.(y - 1).result in
      let v2 = matrix.(y).result in
      (v1, v2)
    else find (y - 1)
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
  let matrix = to_matrix ~nb_eqs indices eqs in
  solve ~nb_vars matrix;
  let xf, yf = value_of_solved ~nb_vars matrix in
  let x, y = (int_of_float xf, int_of_float yf) in
  Printf.sprintf "%d,%d" x y
