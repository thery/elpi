(* elpi-bignum: exact numbers of any size for Elpi, on Zarith, the plugin of
   the findlib package elpi-bignum (accumulate "+elpi-bignum").

   One type, num, for the integers and the rationals together, as OCaml's
   Num: a value is a Zarith rational in lowest terms with a positive
   denominator, an integer being a rational of denominator 1. The
   operations are overloaded variants of the operators of is (+, div, abs,
   ...) and a few new ones (num, gcd, numerator, ...). The infinities and
   the undefined value of Zarith never appear: an operation that would make
   one (a division by 0) is an error. *)
open Elpi.API
open RawData

let error s = Error.error ~component:"elpi-bignum" s

(* the decimal form, as Num's string_of_num: "-12", "3/4" *)
let to_string q =
  if Z.equal (Q.den q) Z.one then Z.to_string (Q.num q)
  else Z.to_string (Q.num q) ^ "/" ^ Z.to_string (Q.den q)

(* the inverse of to_string: an optional sign, digits, and optionally a
   slash and digits (a denominator, not 0). The characters are checked here,
   since Z.of_string also reads other forms (0x..., _) *)
let of_string s =
  let n = String.length s in
  let digits i j = j > i && String.for_all (fun c -> c >= '0' && c <= '9') (String.sub s i (j - i)) in
  let bad () = error ("not a number: " ^ String.escaped s) in
  let start = if n > 0 && (s.[0] = '-' || s.[0] = '+') then 1 else 0 in
  let z i j = Z.of_string (String.sub s i (j - i)) in
  let sign q = if start = 1 && s.[0] = '-' then Q.neg q else q in
  match String.index_opt s '/' with
  | None -> if digits start n then sign (Q.of_bigint (z start n)) else bad ()
  | Some k ->
      if not (digits start k && digits (k + 1) n) then bad ();
      let d = z (k + 1) n in
      if Z.equal d Z.zero then error ("denominator 0: " ^ s);
      sign (Q.make (z start k) d)

(* a num prints as an expression of is that gives it back: (num "3/4") *)
let cd, num = RawOpaqueData.declare {
  RawOpaqueData.name = "num";
  doc = "exact numbers of any size, integers and rationals (Zarith's Q, in lowest terms)";
  pp = (fun fmt q -> Format.fprintf fmt "(num \"%s\")" (to_string q));
  compare = Q.compare;
  hash = (fun q -> Hashtbl.hash (Z.hash (Q.num q), Z.hash (Q.den q)));
  hconsed = false;
  constants = [];
}

let is_int q = Z.equal (Q.den q) Z.one

(* the integer of q, for the operations on integers only *)
let int_part name q =
  if is_int q then Q.num q else error (name ^ ": not an integer: " ^ to_string q)

let nonzero name q = if Q.sign q = 0 then error (name ^ ": division by 0") else q

(* Euclidean division, as Num's quo_num and mod_num: Q * B + R = A with Q
   an integer and 0 =< R < |B|, also for rationals *)
let quo a b =
  let b = nonzero "div" b in
  if is_int a && is_int b then Q.of_bigint (Z.ediv (Q.num a) (Q.num b))
  else
    let f x = Q.of_bigint (Z.fdiv (Q.num x) (Q.den x)) in
    if Q.sign b > 0 then f (Q.div a b) else Q.neg (f (Q.div a (Q.neg b)))

let rem a b =
  let b = nonzero "mod" b in
  if is_int a && is_int b then Q.of_bigint (Z.erem (Q.num a) (Q.num b))
  else Q.sub a (Q.mul b (quo a b))

(* the integer parts of a rational: rounded down, up, towards 0, and to
   the nearest (half away from 0, as Num's round_num) *)
let floor q = Q.of_bigint (Z.fdiv (Q.num q) (Q.den q))
let ceil q = Q.of_bigint (Z.cdiv (Q.num q) (Q.den q))
let truncate q = Q.of_bigint (Z.div (Q.num q) (Q.den q))
let round q =
  let a = Q.add (Q.abs q) (Q.make Z.one (Z.of_int 2)) in
  let r = Q.of_bigint (Z.fdiv (Q.num a) (Q.den a)) in
  if Q.sign q < 0 then Q.neg r else r

(* the other divisions, also for rationals: the quotient rounded down
   (fdiv), up (cdiv), towards 0 (tdiv, as div on int) and the remainder of
   tdiv (rem, as mod on int: the sign of the dividend) *)
let rounded name f a b = f (Q.div a (nonzero name b))
let tdiv a b =
  if is_int a && is_int b then Q.of_bigint (Z.div (Q.num a) (Q.num (nonzero "tdiv" b)))
  else rounded "tdiv" truncate a b
let trem a b =
  if is_int a && is_int b then Q.of_bigint (Z.rem (Q.num a) (Q.num (nonzero "rem" b)))
  else Q.sub a (Q.mul b (rounded "rem" truncate a b))

(* the integer square root (rounded down) of a non negative integer *)
let isqrt q =
  let n = int_part "sqrt" q in
  if Z.sign n < 0 then error ("sqrt: negative: " ^ to_string q) else Q.of_bigint (Z.sqrt n)

(* the exact value of a finite float, and the float nearest to a num *)
let of_float f =
  if Float.is_finite f then Q.of_float f else error ("float_to_num: not a finite float: " ^ string_of_float f)

(* X^N, N an int (negative: the inverse, X not 0) *)
let pow q n =
  if n >= 0 then Q.make (Z.pow (Q.num q) n) (Z.pow (Q.den q) n)
  else
    let q = Q.inv (nonzero "pow" q) in
    Q.make (Z.pow (Q.num q) (-n)) (Z.pow (Q.den q) (-n))

let to_int q =
  if is_int q && Z.fits_int (Q.num q) then Z.to_int (Q.num q)
  else error ("num_to_int: not an int: " ^ to_string q)

(* the arguments of the operations *)
let get name t = match look ~depth:0 t with
  | CData d when cd.RawOpaqueData.isc d -> cd.RawOpaqueData.cout d
  | _ -> error (name ^ ": a num expected")
let get_int name t = match look ~depth:0 t with
  | CData d when RawOpaqueData.is_int d -> RawOpaqueData.to_int d
  | _ -> error (name ^ ": an int expected")
let get_string name t = match look ~depth:0 t with
  | CData d when RawOpaqueData.is_string d -> RawOpaqueData.to_string d
  | _ -> error (name ^ ": a string expected")
let out q = cd.RawOpaqueData.cin q

(* every operation is the variant "num" of its symbol (num itself has two
   variants, on int and on string) *)
let op ?(infix = false) ?(variant = "num") symbol args code =
  Calc.{ symbol; infix; variant; args; code = (fun l -> code symbol l) }
let bad symbol = error ("wrong number of arguments to " ^ symbol)

let op2 ?infix symbol f = op ?infix symbol ["num"; "num"; "num"] (fun s -> function
  | [x; y] -> out (f (get s x) (get s y)) | _ -> bad s)
let op1 symbol f = op symbol ["num"; "num"] (fun s -> function
  | [x] -> out (f (get s x)) | _ -> bad s)
let on_ints name f a b = Q.of_bigint (f (int_part name a) (int_part name b))

let operations = [
  op2 ~infix:true "+" Q.add;
  op2 ~infix:true "-" Q.sub;
  op2 ~infix:true "*" Q.mul;
  op2 ~infix:true "/" (fun a b -> Q.div a (nonzero "/" b));
  op2 ~infix:true "div" quo;
  op2 ~infix:true "mod" rem;
  op ~infix:true "~" ["num"; "num"] (fun s -> function [x] -> out (Q.neg (get s x)) | _ -> bad s);
  op1 "abs" Q.abs;
  op2 "min" Q.min;
  op2 "max" Q.max;
  op "pow" ["num"; "int"; "num"] (fun s -> function
    | [x; n] -> out (pow (get s x) (get_int s n)) | _ -> bad s);
  op2 "gcd" (on_ints "gcd" Z.gcd);
  op2 "lcm" (on_ints "lcm" Z.lcm);
  op2 "fdiv" (rounded "fdiv" floor);
  op2 "cdiv" (rounded "cdiv" ceil);
  op2 "tdiv" tdiv;
  op2 "rem" trem;
  op1 "floor" floor;
  op1 "ceil" ceil;
  op1 "truncate" truncate;
  op1 "round" round;
  op1 "sqrt" isqrt;
  op1 "numerator" (fun q -> Q.of_bigint (Q.num q));
  op1 "denominator" (fun q -> Q.of_bigint (Q.den q));
  op "sign" ["num"; "int"] (fun s -> function
    | [x] -> RawOpaqueData.of_int (Q.sign (get s x)) | _ -> bad s);
  op ~variant:"num.int" "num" ["int"; "num"] (fun s -> function
    | [n] -> out (Q.of_int (get_int s n)) | _ -> bad s);
  op ~variant:"num.string" "num" ["string"; "num"] (fun s -> function
    | [x] -> out (of_string (get_string s x)) | _ -> bad s);
  op ~variant:"" "num_to_int" ["num"; "int"] (fun s -> function
    | [x] -> RawOpaqueData.of_int (to_int (get s x)) | _ -> bad s);
  op ~variant:"" "num_to_string" ["num"; "string"] (fun s -> function
    | [x] -> RawOpaqueData.of_string (to_string (get s x)) | _ -> bad s);
  op ~variant:"" "num_to_float" ["num"; "float"] (fun s -> function
    | [x] -> RawOpaqueData.of_float (Q.to_float (get s x)) | _ -> bad s);
  op ~variant:"" "float_to_num" ["float"; "num"] (fun s -> function
    | [x] -> (match look ~depth:0 x with
      | CData d when RawOpaqueData.is_float d -> out (of_float (RawOpaqueData.to_float d))
      | _ -> error (s ^ ": a float expected")) | _ -> bad s);
]

let builtins : Setup.builtins = Plugin.register ~name:"elpi-bignum" BuiltIn.[
  LPDoc {|Exact numbers of any size (Zarith): the plugin of the findlib package elpi-bignum|};
  LPDoc {|license: GNU Lesser General Public License Version 2.1 or later|};
  LPDoc {|------------------------------------------------------------------------|};
  LPDoc {|A num is an integer or a rational of any size, in lowest terms (an integer is a rational of denominator 1), as OCaml's Num. In is: num 3 and num "-22/7" are nums; num_to_string gives the decimal form of a num ("-22/7") and num_to_int its int (an error if it is not an integer that fits in an int); num_to_float gives the nearest float and float_to_num the exact value of a finite float.|};
  LPDoc {|The operators + - * / div mod ~ abs min max pow floor ceil truncate sqrt have a variant on num. / is the exact division; div and mod are the Euclidean division, as Num's quo_num and mod_num, also for rationals: A = B * (A div B) + A mod B, A div B an integer, 0 =< A mod B < |B|. The other quotients (prefix: fdiv A B): fdiv (rounded down), cdiv (rounded up), tdiv (towards 0, as div on int) and rem, the remainder of tdiv (as mod on int). A division by 0 is an error.|};
  LPDoc {|floor, ceil, truncate and round (half away from 0) give the integer parts of a num; sqrt is the integer square root (rounded down) of a non negative integer. gcd and lcm take integers and give a non negative integer; numerator and denominator give integers (the denominator is positive), sign gives -1, 0 or 1.|};
  LPDoc {|< > =< >= compare nums and = is their equality. A num prints as (num "3/4"), which, evaluated by is, gives back the same num.|};
  MLData num;
  MLCalc (Calc.operations operations);
  MLCode(Pred("num.integer", In(num, "X", Easy "X is an integer"),
    (fun q ~depth:_ -> if is_int q then () else raise BuiltInPredicate.No_clause)), DocAbove);
  MLCode(Pred("num.even", In(num, "X", Easy "X is an even integer"),
    (fun q ~depth:_ -> if is_int q && Z.is_even (Q.num q) then () else raise BuiltInPredicate.No_clause)), DocAbove);
  MLCode(Pred("num.odd", In(num, "X", Easy "X is an odd integer"),
    (fun q ~depth:_ -> if is_int q && Z.is_odd (Q.num q) then () else raise BuiltInPredicate.No_clause)), DocAbove);
]
