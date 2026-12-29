open Base
open Hardcaml
module Dut = Hardcaml_circuits.Cordic.Make (struct
    let width = 32
    let fractional_width = 16
  end)
module C = Circuit.With_interface (Dut.I) (Dut.O)
let () =
  for iterations = 1 to 16 do
    let c = C.create_exn ~name:"c" (Dut.create { architecture = Iterative; iterations }) in
    let v = Rtl.create Verilog [ c ] |> Rtl.full_hierarchy |> Rope.to_string in
    Stdio.printf "%d %s\n" iterations (Stdlib.Digest.to_hex (Stdlib.Digest.string v))
  done
