(* An operation of is that overloads the polymorphic (-) of the builtins
   (symb (-) : A -> A -> A) on the type word of a plugin: when the arguments
   have known types, the only monomorphic type that matches wins *)
open Elpi.API
open RawData
open Sepcomp.Sepcomp_template

let cd, word = RawOpaqueData.declare {
  RawOpaqueData.name = "word"; doc = "a word";
  pp = (fun fmt s -> Format.fprintf fmt "%S" s);
  compare = String.compare; hash = Hashtbl.hash; hconsed = false; constants = [] }

let get t = match look ~depth:0 t with
  | CData d when cd.RawOpaqueData.isc d -> cd.RawOpaqueData.cout d
  | _ -> Error.error "not a word"

(* A - B: A without its suffix B *)
let minus = Calc.{ symbol = "-"; infix = true; variant = "word"; args = ["word"; "word"; "word"];
  code = (function
    | [a; b] ->
        let a = get a and b = get b in
        cd.RawOpaqueData.cin (if String.ends_with ~suffix:b a then String.sub a 0 (String.length a - String.length b) else a)
    | _ -> Error.error "-: two arguments") }

let builtins =
  let open BuiltIn in let open BuiltInPredicate in
  declare ~file_name:"word.elpi" [
    MLData word;
    MLCalc (Calc.operations [minus]);
    MLCode(Pred("word", In(BuiltInData.string, "S", Out(word, "W", Easy "W is the word S")),
      (fun s _ ~depth:_ -> Notation.(!:) s)), DocAbove) ]

let () =
  let elpi = Setup.init ~builtins:[Elpi.Builtin.std_builtins; builtins]
    ~file_resolver:(Parse.std_resolver ~paths:[] ()) () in
  let flags = Compile.default_flags in
  let base = Compile.empty_base ~elpi in
  let base, _ = cc ~elpi ~flags ~base 1 {|
func sub A, A -> A.
sub X Y Z :- Z is X - Y.
main :-
  word "football" A, word "ball" B, W is A - B, word "foot" W,
  3 is 5 - 2, 0.5 is 1.5 - 1.0, sub 5 2 3,
  print "overload ok".
|} in
  exec (query ~elpi base)
