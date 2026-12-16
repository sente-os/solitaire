type number = int

let largest = (1 lsl 31) - 1
let number n = if n >= 1 && n <= largest then Some n else None

(* Microsoft's C runtime rand(), which FreeCell's deals are numbered by: a
   linear congruential generator whose state is 31 bits and whose result is the
   state's bits 16 to 30. *)
let shuffle number cards =
  let state = ref number in
  let next () =
    state := ((!state * 214013) + 2531011) land largest;
    !state lsr 16
  in
  let left = Array.of_list cards in
  let rec deal n dealt =
    if n = 0 then List.rev dealt
    else
      let i = next () mod n in
      let card = left.(i) in
      left.(i) <- left.(n - 1);
      deal (n - 1) (card :: dealt)
  in
  deal (Array.length left) []
