(* < > =< >= on two opaque data of the same type: the compare of their
   declaration orders them. Here "word" orders strings by length first *)
open Elpi.API
open Sepcomp.Sepcomp_template

let compare_words a b =
  match Int.compare (String.length a) (String.length b) with 0 -> String.compare a b | c -> c

let cd, word = RawOpaqueData.declare {
  RawOpaqueData.name = "word"; doc = "strings ordered by length first";
  pp = (fun fmt s -> Format.fprintf fmt "%S" s);
  compare = compare_words; hash = Hashtbl.hash; hconsed = false; constants = [] }

let builtins =
  let open BuiltIn in let open BuiltInPredicate in
  declare ~file_name:"word.elpi" [
    MLData word;
    MLCode(Pred("word", In(BuiltInData.string, "S", Out(word, "W", Easy "W is the word S")),
      (fun s _ ~depth:_ -> Notation.(!:) s)), DocAbove) ]

let () =
  let elpi = Setup.init ~builtins:[Elpi.Builtin.std_builtins; builtins]
    ~file_resolver:(Parse.std_resolver ~paths:[] ()) () in
  let flags = Compile.default_flags in
  let base = Compile.empty_base ~elpi in
  let base, _ = cc ~elpi ~flags ~base 1 {|
main :-
  word "zz" A, word "aaa" B,
  A < B, B > A, A =< B, B >= A, A =< A, A >= A,
  not (B < A), not (A > B), not (A < A),
  print "cdata compare ok".
|} in
  exec (query ~elpi base)
