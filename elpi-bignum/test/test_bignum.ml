(* The tests of elpi-bignum, with the plugin linked statically (as in a web
   build): test_bignum.exe DIR FILE runs main in FILE, where DIR is the
   directory of the package; test_bignum.exe DIR -errors runs each goal of
   [errors] and prints its error. The output is the same on the native,
   JavaScript and WebAssembly builds *)
open Elpi.API

let errors = [
  {|X is num 1 / num 0|};
  {|X is num 1 div num 0|};
  {|X is num "1/2" mod num 0|};
  {|X is pow (num 0) -1|};
  {|X is num "12a"|};
  {|X is num "1/0"|};
  {|X is num "0x10"|};
  {|X is num ""|};
  {|X is gcd (num "1/2") (num 1)|};
  {|X is num_to_int (num "3/2")|};
  {|X is num_to_int (pow (num 2) 70)|};
  {|X is sqrt (num -4)|};
  {|X is sqrt (num "1/2")|};
  {|X is float_to_num (1.0 / 0.0)|};
  {|X is tdiv (num 1) (num 0)|};
  {|X is num 1 + 2|};
]

let () =
  ignore Elpi_bignum.builtins;
  let dir = Sys.argv.(1) in
  let packages = { Setup.dir = (fun ~pkg -> match pkg with "elpi-bignum" -> dir | p -> Error.error ("no package " ^ p)); load = None;
    root_of_dir = (fun ~dir:_ -> dir) } in
  let elpi = Setup.init ~builtins:[Elpi.Builtin.std_builtins] ~file_resolver:(Parse.std_resolver ~paths:[] ()) ~packages () in
  let run program goal =
    let ast, perrs, _ = Parse.program_from ~elpi ~loc:(Ast.Loc.initial "test.elpi") ~digest:(Digest.string program) (Lexing.from_string program) in
    let p, cerrs, _ = Compile.program ~elpi ast in
    match perrs @ cerrs with
    | e :: _ -> Format.printf "%a@." Error.pp_message e; false
    | [] ->
    let goal = match Parse.query ~elpi ~loc:(Ast.Loc.initial "g") ~text:goal with Ok g, _ -> g | Error e, _ -> Error.error (Error.show e) in
    match Compile.query p goal with
    | Error e, _ -> Format.printf "%a@." Error.pp_message e; false
    | Ok q, _ ->
        match Execute.once (Compile.optimize q) with
        | Execute.Success _ -> true
        | _ -> false
        | exception Error.ElpiError e -> Format.printf "%a@." Error.pp_message e; false in
  if Sys.argv.(2) = "-errors" then
    List.iter (fun g ->
      Printf.printf "%s --> %!" g;
      if run "accumulate \"+elpi-bignum\".\n" g then print_endline "no error") errors
  else
    let program = In_channel.with_open_bin Sys.argv.(2) In_channel.input_all in
    if not (run program "main") then (print_endline "main failed"; exit 1)
