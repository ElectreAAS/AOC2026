module P = Eio.Executor_pool

module type DAY = sig
  val day : bool -> P.t -> Eio.Buf_read.t -> int
end

let days : (module DAY) array =
  [|
    (module Day0);
    (module Day1);
  |]

let expected =
  [ 0;    "";
  ]
