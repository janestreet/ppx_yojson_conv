@@ portable

module Fields : sig
  type ty =
    { x : int
    ; y : int
    ; z : int
    }
end

module Option : sig
  type ty =
    { x : int option option
    ; y : int option option
    }
  [@@deriving yojson]
end

module Default_omit : sig
  type ty =
    { x : int option
    ; y : int option
    ; z : int
    ; b : int
    }
  [@@deriving yojson]
end

module Tuple : sig
  type poly = int * float * string [@@deriving yojson]
end

module Types : sig
  type t = int * int32 * int64 * bool * int ref * nativeint * bytes * char * unit * float
  [@@deriving yojson]

  type lt = int lazy_t [@@deriving yojson]
  type opt = int option [@@deriving yojson]
end

module Sum_and_polymorphic_variants : sig
  type poly =
    [ `No_arg
    | `No_arg_with_renaming
    | `One_arg of int
    | `One_arg_with_renaming of int
    | `One_tuple of int * string
    | `Two_args of int * string
    ]
  [@@deriving yojson]

  type nominal =
    | No_arg
    | One_arg of int
    | One_tuple of (int * string)
    | Two_args of int * string
  [@@deriving yojson]
end

module Name : sig
  type nominal =
    | Con_1
    | Con_2 of int
    | Con_3 of (int * string)
    | Con_4 of int * string
    | Con_5 of { a : int }
    | Con_6 of { b : int }
  [@@deriving yojson]
end

module Capitalize_variants : sig
  type nominal =
    | Con_1
    | Con_2 of int
    | Con_3 of (int * string)
    | Con_4 of int * string
    | Con_5 of { a : int }
    | Con_6 of { b : int }
  [@@deriving yojson]
end

module Records : sig
  type t =
    { a : int
    ; b : (float * string) list option
    }
  [@@deriving yojson]
end

module Keys : sig
  type t =
    { name_a : int
    ; name_b : int option
    ; name_c : int option
    ; name_d : int option
    ; name_e : int
    }
  [@@deriving yojson]
end

module Capitalize_arg : sig
  type t =
    { name_a : int
    ; name_b : int option
    }
  [@@deriving yojson]
end

module Inline_records : sig
  type t =
    | A of
        { a : int
        ; b : (float * string) list option
        }
    | B of int
  [@@deriving yojson]
end

module User_specified_conversion : sig
  type my_float = float [@@deriving yojson]
end

module Abstract_types_are_allowed_in_structures : sig
  type t [@@deriving yojson]
end

module Manifest_types : sig
  type a = { t : int }
  type b = a = { t : int } [@@deriving yojson]
end

module Function_types : sig
  type t1 = int -> unit [@@deriving yojson]
  type t2 = label:int -> ?optional:int -> unit -> unit [@@deriving yojson]
end

module No_unused_rec : sig
  type r = { r : int } [@@deriving yojson]
end

module Field_name_should_not_be_rewritten : sig
  type nonrec r = { r : No_unused_rec.r }
end

module Polymorphic_variant_inclusion : sig
  type sub1 =
    [ `C1
    | `C2
    ]
  [@@deriving yojson]

  type 'b sub2 =
    [ `C4
    | `C5 of 'b
    ]
  [@@deriving yojson]

  type ('a, 'b) t =
    [ `C1 | `C2 | `C3 of [ `Nested of 'a ] | `C4 | `C5 of 'b | `C6 ] option
  [@@deriving yojson]

  type sub1_alias = sub1 [@@deriving yojson]

  type u =
    [ `A
    | `C1
    | `C2
    | `D
    ]
  [@@deriving yojson]
end

module Polymorphic_record_field : sig
  type 'x t =
    { poly : 'a. 'a list
    ; maybe_x : 'x option
    }
  [@@deriving yojson]
end

module No_unused_value_warnings : sig end

module Default : sig
  type t = { a : int } [@@deriving yojson]
end

module Type_alias : sig
  module B : sig
    type a = [ `A ]
    type t = a [@@deriving yojson]
  end

  module B2 : sig
    type t =
      [ `A
      | `B
      ]
    [@@deriving yojson]
  end

  module C : sig
    type t = int [@@deriving yojson]
  end

  module D : sig
    type t = int [@@deriving yojson]
  end
end

module Tricky_variants : sig
  type t = [ `a ] [@@deriving yojson]
  type 'a u = [ `a | `b of 'a ] * int [@@deriving yojson]
end

module Drop_default : sig
  type t = { a : int }
  type my_int = int [@@deriving yojson]

  module Poly : sig
    type nonrec t = t = { a : my_int } [@@deriving yojson]
  end

  module Equal : sig
    type nonrec t = t = { a : my_int } [@@deriving yojson]
  end

  module Compare : sig
    type nonrec t = t = { a : my_int } [@@deriving yojson]
  end

  module Equal_local : sig
    type nonrec t = t = { a : my_int } [@@deriving yojson]
  end

  module Compare_local : sig
    type nonrec t = t = { a : my_int } [@@deriving yojson]
  end

  module Yojson : sig
    type nonrec t = t = { a : my_int } [@@deriving yojson]
  end
end

module Drop_if : sig
  type t = { a : int } [@@deriving yojson]
  type u = { a : int } [@@deriving yojson]
end

module Omit_nil : sig
  type natural_option = int [@@deriving yojson]
  type t = { a : natural_option } [@@deriving yojson]
  type t2 = A of { a : natural_option option } [@@deriving yojson]
end

module No_unused_rec_warning : sig
  type r = { field : r -> unit } [@@deriving yojson_of]
end

module True_and_false : sig
  type t =
    | True
    | False
  [@@deriving yojson]

  type u =
    | True of int
    | False of int
  [@@deriving yojson]

  type v =
    [ `False of int
    | `True
    ]
  [@@deriving yojson]
end

module Gadt : sig
  type 'a s = Packed : 'a s [@@deriving yojson_of]
  type 'a t = Packed : 'a * 'c * 'b -> 'a t [@@deriving yojson_of]
  type 'a u = A : 'a -> 'a u [@@deriving yojson_of]
  type v = A : v option -> v [@@deriving yojson_of]
  type w = A : 'a * int * ('a -> string) -> w [@@deriving yojson_of]
  type 'a x = A : 'a -> 'b x [@@deriving yojson_of]
  type _ x2 = A : { x : 'c } -> 'c x2 [@@deriving yojson_of]
  type (_, _) y = A : ('a, 'a) y [@@deriving yojson_of]
  type (_, _) z = A : ('a * 'b) -> ('a, 'b) z [@@deriving yojson_of]
  type _ z2 = A : { x : 'c0. 'c0 option } -> 'c z2 [@@deriving yojson_of]
end

module Anonymous_variable : sig
  type _ t = int [@@deriving yojson]

  module M : sig
    type _ t [@@deriving yojson]
  end
end

module Record_field_disambiguation : sig
  type a =
    { fl : float
    ; b : b
    }

  and b = { fl : int } [@@deriving yojson]
end

module Private : sig
  type t = private int [@@deriving yojson_of]
  type ('a, 'b) u = private t [@@deriving yojson_of]
  type ('a, 'b, 'c) v = private ('a, 'b) u [@@deriving yojson_of]
end

module Nonregular_types : sig
  type 'a nonregular =
    | Leaf of 'a
    | Branch of ('a * 'a) nonregular
  [@@deriving yojson]

  type 'a variant = [ `A of 'a ] [@@deriving yojson]

  type ('a, 'b) nonregular_with_variant =
    | Branch of ('a list variant, 'b) nonregular_with_variant
  [@@deriving yojson]
end

module Opaque : sig
  type t = int list [@@deriving yojson]
  type u = [ `A of int ] [@@deriving yojson]
end

module Optional : sig
  type t = { optional : int option } [@@deriving yojson]
end

module Variance : sig
  type (+'a, -'b, 'c, +_, -_, _) t [@@deriving yojson]
end

module Clash : sig
  type 'hey hey = Hey of 'hey [@@deriving yojson]
  type 'hey rigid_hey = Hey of 'hey [@@deriving yojson]
  type ('foo, 'rigid_foo) foo = Foo of 'foo [@@deriving yojson]
  type 'rigid_bar rigid_rigid_bar = Bar [@@deriving yojson]
end

module Applicative_functor_types : sig
  module Bidirectional_map : sig
    type ('k1, 'k2) t

    module S : functor
        (K1 : sig
           type t
         end)
        (K2 : sig
           type t
         end)
        -> sig
      type nonrec t = (K1.t, K2.t) t
    end

    module type Of_yojsonable = sig
      type t [@@deriving of_yojson]
    end
  end

  module Int : sig
    type t = int [@@deriving of_yojson]
  end

  module String : sig
    type t = string [@@deriving of_yojson]
  end

  module M : sig
    type t = Bidirectional_map.S(String)(Int).t [@@deriving of_yojson]
  end
end

module Type_extensions : sig end

module Allow_extra_fields : sig
  module M1 : sig
    type t1 = { a : int } [@@deriving yojson]
    type t2 = t1 = { a : int } [@@deriving yojson]
  end

  module M2 : sig
    type t1 = A of { a : int list } [@@deriving yojson]
    type t2 = t1 = A of { a : int list } [@@deriving yojson]
  end
end

module Exceptions : sig
  module Variant : sig
    type t =
      | A
      | B of int
      | C of { a : int }
      | D of int * string
    [@@deriving yojson]
  end

  module Sum : sig
    type t =
      [ `A
      | `B of int
      | `D of int * string
      ]
    [@@deriving yojson]
  end

  module Record : sig
    type t =
      { a : int
      ; b : string
      ; c : float
      ; d : int option
      ; e : int option
      ; f : int
      }
    [@@deriving yojson]
  end
end
