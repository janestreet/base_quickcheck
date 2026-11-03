open! Base

type 'a thunk = unit -> 'a
type 'a t = 'a thunk -> size:int -> hash:Hash.state -> Hash.state

module Via_thunk = struct
  let check_size ~size =
    if size < 0
    then raise_s [%message "Base_quickcheck.Observer.observe: size < 0" (size : int)]
  ;;

  let create f : _ t = f

  let observe t thunk ~size ~hash =
    check_size ~size;
    t thunk ~size ~hash
  ;;
end

let create f = Via_thunk.create (fun thunk ~size ~hash -> f (thunk ()) ~size ~hash)
let observe t x ~size ~hash = Via_thunk.observe t (fun () -> x) ~size ~hash
let opaque _ ~size:_ ~hash = hash
