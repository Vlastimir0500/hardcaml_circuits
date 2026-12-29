open! Import

(* The expected values follow from 2 = -1 (mod 3) and from small dividends. *)
let%expect_test "modulo by 3 for wide inputs" =
  List.iter [ 8; 61; 62; 63; 64; 100 ] ~f:(fun width ->
    let modulo x = Modulo.unsigned_by_constant (module Bits) x 3 |> Bits.to_int_trunc in
    let small =
      List.init 12 ~f:(fun i -> modulo (Bits.of_int_trunc ~width (100 + i)))
    in
    let expected = List.init 12 ~f:(fun i -> (100 + i) % 3) in
    let all_ones = modulo (Bits.ones width) in
    let correct =
      [%equal: int list] small expected && all_ones = if width % 2 = 0 then 0 else 1
    in
    Stdio.printf "%d %b\n" width correct);
  [%expect
    {|
    8 true
    61 true
    62 true
    63 true
    64 true
    100 true
    |}]
;;
