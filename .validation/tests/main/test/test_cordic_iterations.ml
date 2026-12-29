open! Import

(* The iterative architecture must compute the same bits as the combinational one for any
   number of iterations. *)

module Spec = struct
  let width = 32
  let fractional_width = 16
end

module Cordic = Hardcaml_circuits.Cordic
module Fixnum = Hardcaml_circuits.Fixnum.Make (Spec)
module Dut = Cordic.Make (Spec)
module Sim = Cyclesim.With_interface (Dut.I) (Dut.O)

let run (architecture : Cordic.Architecture.t) ~iterations ~system ~mode (x, y, z) =
  let sim = Sim.create (Dut.create { architecture; iterations }) in
  let i = Cyclesim.inputs sim in
  i.enable := Bits.vdd;
  i.system := Bits.of_constant (Signal.to_constant (Cordic.System.to_signal system));
  i.mode := Bits.of_constant (Signal.to_constant (Cordic.Mode.to_signal mode));
  i.x := Fixnum.bits_constf x;
  i.y := Fixnum.bits_constf y;
  i.z := Fixnum.bits_constf z;
  i.c := Fixnum.bits_constf 0.25;
  (match architecture with
   | Combinational | Pipelined -> Cyclesim.cycle sim
   | Iterative ->
     i.ld := Bits.vdd;
     Cyclesim.cycle sim;
     i.ld := Bits.gnd;
     Cyclesim.cycle ~n:iterations sim);
  Dut.O.map (Cyclesim.outputs sim) ~f:(fun o -> Bits.to_signed_int !o)
;;

let%expect_test "iterative and combinational architectures agree" =
  for iterations = 1 to 16 do
    List.iter Cordic.System.all ~f:(fun system ->
      let mismatches =
        List.cartesian_product
          Cordic.Mode.all
          [ 1., 0., 0.5; 1.2, 0.3, -0.25; 0.9, -0.4, 0.75 ]
        |> List.count ~f:(fun (mode, args) ->
          let run architecture = run architecture ~iterations ~system ~mode args in
          not ([%equal: int Dut.O.t] (run Combinational) (run Iterative)))
      in
      if mismatches > 0
      then
        print_s
          [%message "" (iterations : int) (system : Cordic.System.t) (mismatches : int)])
  done;
  [%expect {| |}]
;;
