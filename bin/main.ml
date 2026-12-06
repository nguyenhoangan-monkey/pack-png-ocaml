module Random : sig
  type t
  val get : int -> t
  val next : t -> int -> int
  val next_int : t -> int -> int

end = struct
  type t = int ref

  let multiplier = 0x5DEECE66D
  let addend = 0xB
  let mask = (1 lsl 48) - 1

  let get seed =
    ref ((seed lxor multiplier) land mask)

  let next random bits =
    random := (!random * multiplier + addend) land mask;
    !random lsr (48 - bits)

  let is_pow_2 x = x land (x - 1) = 0

  let next_int random bound =
    if is_pow_2 bound then
      (bound * next random 31) lsr 31
    else
      let int32_limit = 0x7fff_ffff in
      let rec reroll () =
        let sample = next random 31 in
        let remainder = sample mod bound in
        if sample - remainder + (bound - 1) > int32_limit then
          reroll ()
        else
          remainder
      in
      reroll ()


end
