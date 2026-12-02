module IntMap = Map.Make (struct
  type t = int

  let compare = Int.compare
end)

let day _display _pool input_buffer =
  let lines = Eio.Buf_read.lines input_buffer in
  let occ = IntMap.empty in
  let _, (top1, _), (top2, _), (top3, _) =
    Seq.fold_left
      (fun (occ, (t1, n1), (t2, n2), (t3, n3)) line ->
        let t = int_of_string line in
        let occ' =
          IntMap.update t
            (function None -> Some 1 | Some x -> Some (x + 1))
            occ
        in
        let n = IntMap.find t occ' in
        let a, b, c =
          if t = t1 then ((t, n), (t2, n2), (t3, n3))
          else if t = t2 then
            if n > n1 then ((t, n), (t1, n1), (t3, n3))
            else ((t1, n1), (t, n), (t3, n3))
          else if t = t3 then
            if n > n1 then ((t, n), (t1, n1), (t2, n2))
            else if n > n2 then ((t1, n1), (t, n), (t2, n2))
            else ((t1, n1), (t2, n2), (t, n))
          else if n > n1 then ((t, n), (t1, n1), (t2, n2))
          else if n > n2 then ((t1, n1), (t, n), (t2, n2))
          else if n > n3 then ((t1, n1), (t2, n2), (t, n))
          else ((t1, n1), (t2, n2), (t3, n3))
        in
        (occ', a, b, c))
      (occ, (1, 0), (1, 0), (1, 0))
      lines
  in
  top1 * top2 * top3
