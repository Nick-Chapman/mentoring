
val adc : (u8,u8,u1) -> (u8,u1)
val put : u8 -> unit
val get : unit -> u8
val is_zero : u8 -> u1

val dec : u8 -> u8

let add : (u8 -> u8) = fun (x,y) ->
  let (res,_) = adc (x,y,false) in
  res

let triple : (u8 -> u8) = fun x ->
  add (x, add (x,x))

let main () =
  let rec loop x =
    let () = put x in
    if (is_zero(x)) then () else loop (dec(x))
  in
  loop (get ())
