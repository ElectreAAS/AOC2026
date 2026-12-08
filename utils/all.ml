module P = Eio.Executor_pool

module type DAY = sig
  val day : bool -> P.t -> Eio.Buf_read.t -> string
end

let days : (module DAY) array =
  [|
    (module Day0);
    (module Day1);
    (module Day2);
    (module Day3);
    (module Day4);
    (module Day5);
    (module Day6);
    (module Day7);
  |]

let expected =
  [ "0"; "193050"; "103"; "5"; "16"; "35332647"; "12, 22"; "10185, 13797" ]
