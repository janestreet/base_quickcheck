open! Base
open Base_quickcheck

module type%template [@mode m = (global, local)] Value = sig
  type t : value_or_null [@@deriving (compare [@mode.explicit m]), sexp_of]
end

module type%template [@mode m = (global, local)] With_examples = sig
  type t : value_or_null [@@deriving (compare [@mode.explicit m]), sexp_of]

  val examples : t list
end

module type Base_quickcheck_test_helpers = sig
  module type%template [@mode m = (global, local)] With_examples = With_examples [@mode m]

  (** This module provides rough sanity tests of generators, observers, and shrinkers
      based on a handful of example values for the relevant type. *)

  (** Tests whether the generator's distribution produces all the example values. Prints a
      cr if the result is inconsistent with the [~mode] argument. *)
  val%template test_generator
    :  ?config:Test.Config.t
    -> ?mode:[ `exhaustive | `inexhaustive ] (** default: [`exhaustive] *)
    -> ?cr:Expect_test_helpers_core.CR.t
    -> 'a Generator.t
    -> ((module With_examples with type t = 'a)[@mode m])
    -> unit
  [@@mode m = (global, local)]

  (** Tests whether the observer can distinguish all examples from each other. Prints a cr
      if the result is inconsistent with the [~mode] argument. *)
  val%template test_observer
    :  ?config:Test.Config.t
    -> ?mode:[ `transparent | `opaque ] (** default: [`transparent] *)
    -> ?cr:Expect_test_helpers_core.CR.t
    -> 'a Observer.t
    -> ((module With_examples with type t = 'a)[@mode m])
    -> unit
  [@@mode m = (global, local)]

  (** Tests whether the shrinker can produce smaller versions of any of the example
      values. Prints a cr if the result is inconsistent with the [~mode] argument. *)
  val%template test_shrinker
    : ('a : value_or_null mod separable).
    ?config:Test.Config.t
    -> ?mode:[ `compound | `atomic ] (** default: [`compound] *)
    -> ?cr:Expect_test_helpers_core.CR.t
    -> 'a Shrinker.t
    -> ((module With_examples with type t = 'a)[@mode m])
    -> unit
  [@@mode m = (global, local)]

  (** Shows the approximate distribution of output values for a generator based on
      [config.test_count] trials. *)
  val%template show_distribution
    :  ?config:Test.Config.t
    -> ?show:int
    -> 'a Generator.t
    -> ((module Value with type t = 'a)[@mode m])
    -> unit
  [@@mode m = (global, local)]

  (** These first-class modules provide examples for use in the above tests. *)

  val%template m_int
    :  (module Int.S with type t = 'a)
    -> ((module With_examples with type t = 'a)[@mode m])
  [@@mode m = (global, local)]

  val%template m_nat : up_to:int -> ((module With_examples with type t = int)[@mode m])
  [@@mode m = (global, local)]

  val%template m_nat'
    :  up_to:int
    -> (module Int.S with type t = 'a)
    -> ((module With_examples with type t = 'a)[@mode m])
  [@@mode m = (global, local)]

  val%template m_unit : ((module With_examples with type t = unit)[@mode m])
  [@@mode m = (global, local)]

  val%template m_bool : ((module With_examples with type t = bool)[@mode m])
  [@@mode m = (global, local)]

  val%template m_char : ((module With_examples with type t = char)[@mode m])
  [@@mode m = (global, local)]

  val%template m_float : ((module With_examples with type t = float)[@mode m])
  [@@mode m = (global, local)]

  val%template m_string : ((module With_examples with type t = string)[@mode m])
  [@@mode m = (global, local)]

  val m_bytes : (module With_examples with type t = bytes)

  val%template m_sexp : ((module With_examples with type t = Sexp.t)[@mode m])
  [@@mode m = (global, local)]

  val%template m_option
    : ('a : value_or_null).
    ((module With_examples with type t = 'a)[@mode m])
    -> ((module With_examples with type t = 'a option)[@mode m])
  [@@mode m = (global, local)]

  val%template m_or_null
    :  ((module With_examples with type t = 'a)[@mode m])
    -> ((module With_examples with type t = 'a or_null)[@mode m])
  [@@mode m = (global, local)]

  val%template m_list
    : ('a : value_or_null).
    ((module With_examples with type t = 'a)[@mode m])
    -> ((module With_examples with type t = 'a list)[@mode m])
  [@@mode m = (global, local)]

  val m_array
    :  (module With_examples with type t = 'a)
    -> (module With_examples with type t = 'a array)

  val m_iarray
    :  (module With_examples with type t = 'a)
    -> (module With_examples with type t = 'a iarray)

  val m_ref
    :  (module With_examples with type t = 'a)
    -> (module With_examples with type t = 'a ref)

  val m_lazy_t
    :  (module With_examples with type t = 'a)
    -> (module With_examples with type t = 'a lazy_t)

  val%template m_either
    : ('a : value_or_null) ('b : value_or_null).
    ((module With_examples with type t = 'a)[@mode m])
    -> ((module With_examples with type t = 'b)[@mode m])
    -> ((module With_examples with type t = ('a, 'b) Either.t)[@mode m])
  [@@mode m = (global, local)]

  val%template m_result
    : ('a : value_or_null) ('b : value_or_null).
    ((module With_examples with type t = 'a)[@mode m])
    -> ((module With_examples with type t = 'b)[@mode m])
    -> ((module With_examples with type t = ('a, 'b) Result.t)[@mode m])
  [@@mode m = (global, local)]

  val%template m_pair
    : ('a : value_or_null) ('b : value_or_null).
    ((module With_examples with type t = 'a)[@mode m])
    -> ((module With_examples with type t = 'b)[@mode m])
    -> ((module With_examples with type t = 'a * 'b)[@mode m])
  [@@mode m = (global, local)]

  val%template m_triple
    : ('a : value_or_null) ('b : value_or_null) ('c : value_or_null).
    ((module With_examples with type t = 'a)[@mode m])
    -> ((module With_examples with type t = 'b)[@mode m])
    -> ((module With_examples with type t = 'c)[@mode m])
    -> ((module With_examples with type t = 'a * 'b * 'c)[@mode m])
  [@@mode m = (global, local)]

  val%template m_arrow
    :  ((module With_examples with type t = 'a)[@mode m])
    -> ((module With_examples with type t = 'b)[@mode m])
    -> ((module With_examples with type t = 'a -> 'b)[@mode m])
  [@@mode m = (global, local)]

  val m_arrow_named
    :  (module With_examples with type t = 'a)
    -> (module With_examples with type t = 'b)
    -> (module With_examples with type t = x:'a -> 'b)

  val m_arrow_optional
    :  (module With_examples with type t = 'a)
    -> (module With_examples with type t = 'b)
    -> (module With_examples with type t = ?x:'a -> unit -> 'b)

  val m_set
    :  (module Comparator.S with type t = 'a and type comparator_witness = 'c)
    -> (module With_examples with type t = 'a)
    -> (module With_examples with type t = ('a, 'c) Set.t)

  val%template m_map
    :  (module Comparator.S with type t = 'a and type comparator_witness = 'c)
    -> ((module With_examples with type t = 'a)[@mode m])
    -> ((module With_examples with type t = 'b)[@mode m])
    -> ((module With_examples with type t = ('a, 'b, 'c) Map.t)[@mode m])
  [@@mode m = (global, local)]

  val m_biject
    :  (module With_examples with type t = 'a)
    -> f:('a -> 'b)
    -> f_inverse:('b -> 'a)
    -> (module With_examples with type t = 'b)
end
