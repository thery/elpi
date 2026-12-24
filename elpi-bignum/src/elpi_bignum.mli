(* elpi-bignum: exact numbers of any size for Elpi (Zarith), the plugin of
   the findlib package elpi-bignum *)

(** the Elpi type [num]: a rational in lowest terms (an integer has
    denominator 1) *)
val num : Q.t Elpi.API.Conversion.t

(** the decimal form of a num, ["-12"] or ["3/4"], and back (an error if the
    string is not one) *)
val to_string : Q.t -> string
val of_string : string -> Q.t

(** the builtins of the plugin, registered as ["elpi-bignum"] *)
val builtins : Elpi.API.Setup.builtins
