(* first we need to emulate the RNG of Java *)
module Java_lcg : sig
  type t
  val make : int -> t
  val next : t -> int -> int
  val next_int : t -> int -> int
  val advance2 : t -> unit

end = struct
  type t = int ref

  let multiplier = 0x5DEECE66D
  let addend = 0xB
  let mask = (1 lsl 48) - 1

  let make seed =
    ref ((seed lxor multiplier) land mask)

  let next random bits =
    random := (!random * multiplier + addend) land mask;
    !random lsr (48 - bits)

  let next_int_nonpow random bound =
    let max_sample = 0x7fff_ffff in
    let max_offset = bound - 1 in
    let rec reroll () =
      let sample = next random 31 in
      let remainder = sample mod bound in
      let bucket_end = sample - remainder + max_offset in
      if bucket_end > max_sample then
        reroll ()
      else
        remainder
    in
    reroll ()

  let is_pow_2 x = x land (x - 1) = 0

  let next_int random bound =
    if is_pow_2 bound then
      (bound * next random 31) lsr 31
    else
      next_int_nonpow random bound

  let next_double random =
    let high = (next random 26) lsl 27 in
    let low = next random 27 in
    float_of_int (high + low) /. float_of_int (1 lsl 53)

  let advance2 random =
    random := (!random * 0xBB20B4600A69 + 0x40942DE6BA) land mask
end

(*
  based on the reconstruction, we have three sample chunks.
  in the CUDA code for efficiency, we don't check the entire chunk for match,
  rather we check the crop section. I honor it here.
*)
type block = Dirt | Sand | Other
module Dirt_height_2D = struct
  let s = Sand
  let d = Dirt
  let x = Other
  let one = [|
    [| d; x; x; x; d; x; s; x; x; x |];
    [| x; d; x; x; x; d; x; d; x; x |];
    [| x; x; d; d; x; x; d; d; d; s |];
  |]
  let two = [|
    [| s; x; x; x; x; x; x; x; x; x |];
    [| x; s; s; x; x; x; x; x; x; x |];
    [| s; x; x; s; x; x; x; x; x; x |];
    [| x; d; x; x; s; x; x; x; x; x |];
    [| x; x; s; x; x; s; x; x; x; x |];
    [| x; x; x; s; x; s; x; x; x; x |];
    [| x; x; x; x; s; x; s; x; x; x |];
    [| s; x; x; x; x; s; s; x; x; x |];
    [| s; s; x; x; x; x; s; s; s; x |];
    [| x; x; s; s; x; x; x; s; x; s |];
  |]
  let three = [|
    [| d; d; x; x; x; x; x; x; x; x; s; x |];
    [| x; x; x; x; x; x; x; x; x; x; s; x |];
    [| x; x; x; x; x; x; x; x; x; x; x; s |];
    [| x; x; x; s; x; x; x; x; x; x; x; s |];
    [| x; x; x; d; x; x; x; x; x; x; x; x |];
    [| x; x; x; s; x; x; x; x; x; x; x; s |];
    [| x; x; x; x; x; x; x; x; x; x; x; x |];
    [| x; x; s; x; x; x; x; x; x; x; x; x |];
    [| x; x; d; x; x; x; x; x; x; x; x; x |];
    [| x; x; x; d; x; x; x; x; x; x; x; x |];
    [| x; x; x; s; x; x; x; x; x; x; x; x |];
  |]
end

(* each axis, we have a tuple of (start, end) *)
type crop = { x: int * int; z: int * int }

type chunk = { x: int; z: int; inner: crop; data: block array array}

let dirt_heights = [
  {x = 6; z = -1; inner = {x = (4, 13); z = (0, 2)}; data = Dirt_height_2D.one};
  {x = 6; z = -2; inner = {x = (0, 6); z = (9, 15)}; data = Dirt_height_2D.two};
  {x = 6; z = -1; inner = {x = (4, 15); z = (0, 10)}; data = Dirt_height_2D.three};
]
