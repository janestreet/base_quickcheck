module Ppx_template_interop : sig
  type 'a t [@@deriving quickcheck ~generator]
end
