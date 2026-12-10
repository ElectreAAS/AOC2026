open Extensions

type direction =
  | At of int * int
  | Relative of string * int * int
  | Between of string * string

let parse_dir line =
  let parse_at line =
    Scanf.sscanf_opt line "%s is at %d,%d" (fun name x y -> (name, At (x, y)))
  in
  let parse_rel line =
    Scanf.sscanf_opt line "%s is %d,%d from %s" (fun name x y rel ->
        (name, Relative (rel, x, y)))
  in
  let parse_tween line =
    Scanf.sscanf_opt line "%s is between %s and %s" (fun name l r ->
        (name, Between (l, r)))
  in
  let parsers = [ parse_at; parse_rel; parse_tween ] in
  Option.get @@ List.find_map (fun f -> f line) parsers

let pp_dir fmt = function
  | At (x, y) -> Format.fprintf fmt "%d, %d" x y
  | Relative (friend, dx, dy) ->
      Format.fprintf fmt "[%d, %d from %s]" dx dy friend
  | Between (l, r) -> Format.fprintf fmt "[between %s and %s]" l r

let parse_all lines =
  Seq.fold_left
    (fun map line ->
      let name, dir = parse_dir line in
      StringMap.add name dir map)
    StringMap.empty lines

let between (lx, ly) (rx, ry) = ((lx + rx) / 2, (ly + ry) / 2)

let rec explore_one name map =
  match StringMap.find_opt name map with
  | None -> (None, map)
  | Some (At (x, y)) -> (Some (x, y), map)
  | Some (Relative (friend, dx, dy)) ->
      begin match explore_one friend map with
      | None, map' -> (None, StringMap.remove name map')
      | Some (fx, fy), map' ->
          let x' = dx + fx and y' = dy + fy in
          (Some (x', y'), StringMap.add name (At (x', y')) map')
      end
  | Some (Between (l, r)) ->
      begin match explore_one l map with
      | None, map' -> (None, StringMap.remove name map')
      | Some coord_l, map' ->
          begin match explore_one r map' with
          | None, map'' -> (None, StringMap.remove name map'')
          | Some coord_r, map'' ->
              let x, y = between coord_l coord_r in
              (Some (x, y), StringMap.add name (At (x, y)) map'')
          end
      end

let find_shovel map =
  match explore_one "SHOVEL" map with
  | None, _ -> failwith "Shovel should be found after simple exploration."
  | Some (x, y), _ -> (x, y)

let explore_all map =
  let rec aux name map =
    let _, map' = explore_one name map in
    let filtered =
      StringMap.filter (fun _ -> function At _ -> false | _ -> true) map'
    in
    match StringMap.choose_opt filtered with
    | None -> map'
    | Some (name, _) -> aux name map'
  in
  aux "SHOVEL" map

let print_map map = StringMap.pp Format.std_formatter map

let day _display _pool input_buffer =
  let initial_map = parse_all (Eio.Buf_read.lines input_buffer) in
  let x, y = find_shovel initial_map in
  Printf.sprintf "%d, %d" x y
