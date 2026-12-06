module Java_lcg : sig
  type t
  val make : int -> t
  val next : t -> int -> int
  val next_int : t -> int -> int
  val next_double : t -> float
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

  (*
    in CUDA code, the dice is rerolled when it is "biased",
    where u is the seed, r is u % bound, m is the highest possible value:
        u - (r = u % bound) + m < 0;
    which is actually a fast implementation of:
        bits - val + m > INT32_MAX
        bits - (bits % n) + (n - 1) > 2^31 - 1
    and is equivilent to
        bits >= 2^31 - (2^31 % n)
    This rewrite make the ocaml code much easier to understand
  *)
  let next_int_nonpow random bound =
    let max_int32 = 1 lsl 31 in
    let limit = max_int32 - (max_int32 mod bound) in
    let rec reroll () =
      let sample = next random 31 in
      if sample >= limit then
        reroll ()
      else
        sample mod bound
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

  (*
    advance2 is basically random with next applied 2 times.
    bits in next doesn't matter since it does not affect random.

    &mask is just %2^48 so we have normal ring operations and `x->a*x+b` applied twice is `x->a*a*x+a*b+b`
    or you can use Lean's grind [step, advance2] to prove it
  *)
  let advance2 random =
    random := (!random * 0xBB20B4600A69 + 0x40942DE6BA) land mask
end

(* in CUDA, instead of array of structs, it uses struct of arrays for speed *)
type vec3 = {
  x : float;
  y : float;
  z : float;
}
type noise_config = {
  size : int * int * int;
  noise_factor : float * float * float;
  octave_size : float;
}
type axis = {
  coord : float;  (* fractional offset in [0.0, 1.0) *)
  bottom : int;   (* wrapped permutation index in 0..255 *)
  fade : float;   (* fade curve evaluated on fractional coord *)
}

let make_axis raw =
  let floor_val = floor raw in
  let frac = raw -. floor_val in
  let bottom = int_of_float floor_val land 0xff in
  let fade = frac *. frac *. frac *. (frac *. (frac *. 6.0 -. 15.0) +. 10.0) in
  { coord = frac; bottom; fade }


module Noise : sig
end = struct
  let lerp x a b = a +. x *. (b -. a)

  let grad hash x y z =
    match hash land 0xF with
    | 0x0 -> x +. y
    | 0x1 -> -.x +. y
    | 0x2 -> x -. y
    | 0x3 -> -.x -. y
    | 0x4 -> x +. z
    | 0x5 -> -.x +. z
    | 0x6 -> x -. z
    | 0x7 -> -.x -. z
    | 0x8 -> y +. z
    | 0x9 -> -.y +. z
    | 0xA -> y -. z
    | 0xB -> -.y -. z
    | 0xC -> y +. x
    | 0xD -> -.y +. z
    | 0xE -> y -. x
    | 0xF -> -.y -. z
    | _ -> 0.0 (* never happens *)

  let swap arr i j =
    let tmp = arr.(i) in
    arr.(i) <- arr.(j);
    arr.(j) <- tmp

  let permutation
    ~chunk:(x, y, z)
    ~config:{ size = (size_x, size_y, size_z);
              noise_factor = (noise_x, noise_y, noise_z);
              octave_size }
    random =

    let open Java_lcg in
    let xo = next_double random *. 256.0 in
    let yo = next_double random *. 256.0 in
    let zo = next_double random *. 256.0 in
    let permutations = Array.init 256 (fun w -> w) in

    for index = 0 to 255 do
      let random_index = (next_int random (256 - index)) + index in
      swap permutations index random_index
    done;

    let octave_width = 1.0 /. octave_size in
    let column_index = ref 0 in

    for sx = 0 to size_x - 1 do
      let x_axis = make_axis ((x +. float_of_int sx) *. noise_x +. xo) in
      for _ = 0 to size_z - 1 do
        let z_axis = make_axis zo in
        for sy = 0 to size_y - 1 do
          let y_axis = make_axis ((y +. float_of_int sy) *. noise_y +. yo) in



        done
      done
    done


end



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
