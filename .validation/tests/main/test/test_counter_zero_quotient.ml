open! Import

(* With [max_quotient = 0] the quotient must stay 0. *)
let%expect_test "max_quotient = 0" =
  List.iter [ 2; 3; 4; 8 ] ~f:(fun divisor ->
    let module Counter =
      Counter_div_mod.Make (struct
        let max_quotient = 0
        let max_remainder = divisor - 1
        let divisor = divisor
      end)
    in
    let module Sim = Cyclesim.With_interface (Counter.I) (Counter.O) in
    let sim = Sim.create (Counter.create (Scope.create ~flatten_design:true ())) in
    (Cyclesim.inputs sim).increment := Bits.vdd;
    let outputs = Cyclesim.outputs ~clock_edge:Before sim in
    let values =
      (* [List.init] does not run in order. *)
      List.map
        (List.range 0 (2 * divisor))
        ~f:(fun _ ->
          Cyclesim.cycle sim;
          Bits.to_int_trunc !(outputs.quotient), Bits.to_int_trunc !(outputs.remainder))
    in
    let expected = List.init (2 * divisor) ~f:(fun i -> 0, i % divisor) in
    Stdio.printf "divisor %d: %b\n" divisor ([%equal: (int * int) list] values expected);
    if divisor = 4 then print_s [%sexp (List.map values ~f:fst : int list)]);
  [%expect
    {|
    divisor 2: true
    divisor 3: true
    divisor 4: true
    (0 0 0 0 0 0 0 0)
    divisor 8: true
    |}]
;;
