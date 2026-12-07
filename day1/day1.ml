module IntMap = Map.Make (struct
  type t = int

  let compare = Int.compare
end)

let day _display _pool input_buffer =
  let lines = Eio.Buf_read.lines input_buffer in
  let occurences =
    Seq.fold_left
      (fun occ line ->
        let t = int_of_string line in
        IntMap.update t (function None -> Some 1 | Some x -> Some (x + 1)) occ)
      IntMap.empty lines
  in
  match
    IntMap.bindings occurences
    |> List.sort (fun (_, n1) (_, n2) -> Int.compare n1 n2)
  with
  | (t1, _) :: (t2, _) :: (t3, _) :: _ -> string_of_int (t1 * t2 * t3)
  | _ -> failwith "There should be at least three IDs in the list."
