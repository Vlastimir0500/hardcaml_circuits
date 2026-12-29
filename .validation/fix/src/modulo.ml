open! Base
open! Hardcaml

(* We calculate the max bits the result could be (based on the subtraction of y) and
   resize the result to this. *)
let unsigned_by_constant' (type a) (module S : Comb.S with type t = a) (x : a) (y : int) =
  assert (y > 0);
  let log2_y = Int.floor_log2 y in
  (* Subtract [y * 2^shift]. It may not fit in an [int], so it is built as a constant. *)
  let rec build shift =
    if log2_y + shift >= S.width x
    then x
    else (
      let x = build (shift + 1) in
      let y =
        Bits.sll (Bits.of_unsigned_int ~width:(S.width x) y) ~by:shift
        |> Bits.to_constant
        |> S.of_constant
      in
      let res = S.mux2 S.(x >=: y) S.(x -: y) x in
      S.uresize res ~width:(log2_y + shift + 1))
  in
  build 0
;;

let unsigned_by_constant (type a) (module S : Comb.S with type t = a) (x : a) (y : int) =
  if y = 0
  then raise_s [%message "Cannot perform mod 0"]
  else if y = 1
  then S.zero (S.width x)
  else if Int.is_pow2 y
  then x.S.:[Int.ceil_log2 y - 1, 0]
  else unsigned_by_constant' (module S) x y
;;
