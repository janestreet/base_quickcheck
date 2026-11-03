module Ppx_template_interop = struct
  type 'a t = { box : 'a }

  let quickcheck_generator g =
    Base_quickcheck.Generator.Via_thunk.map g ~f:(fun a () -> { box = a () })
  ;;
end
