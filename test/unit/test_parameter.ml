(* The tests go through [Eliom.Parameter_base], whose parameter types are
   concrete: [Eliom.Parameter.reconstruct_params] needs a request, while
   [reconstruct_params_] does the same decoding from explicit lists. *)

open Eliom.Parameter_base
module Common = Eliom.Common

let no_nl = Eliom.Lib.String.Table.empty
let params = Alcotest.(list (pair string string))
let sorted l = List.sort compare l

(* [encode typ v] is the URL suffix and the sorted parameters of [v]. *)
let encode typ v =
  let suffix, l = construct_params_list no_nl typ v in
  suffix, sorted l

let decode ?suffix ?(nosuffix = false) ?(files = []) typ l =
  reconstruct_params_ typ l files nosuffix suffix

let round_trip typ v =
  let suffix, l = construct_params_list no_nl typ v in
  decode ?suffix typ l

let check_params msg expected (typ, v) =
  Alcotest.check params msg (sorted expected) (snd (encode typ v))

let check_round_trip ty msg typ v = Alcotest.check ty msg v (round_trip typ v)

let check_wrong_parameter msg f =
  match f () with
  | _ -> Alcotest.failf "%s: expected Eliom_Wrong_parameter" msg
  | exception Common.Eliom_Wrong_parameter -> ()

(* [check_typing_error msg names f] checks that [f ()] fails on the
   parameters [names] (in any order). *)
let check_typing_error msg names f =
  match f () with
  | _ -> Alcotest.failf "%s: expected Eliom_Typing_Error" msg
  | exception Common.Eliom_Typing_Error errors ->
      Alcotest.(check (list string))
        msg (List.sort compare names)
        (List.sort compare (List.map fst errors))

let point =
  Alcotest.testable
    (fun fmt {abscissa; ordinate} ->
      Format.fprintf fmt "(%d, %d)" abscissa ordinate
    )
    ( = )

let binsum a b =
  Alcotest.testable
    (fun fmt -> function
      | Inj1 x -> Format.fprintf fmt "Inj1 %a" (Alcotest.pp a) x
      | Inj2 y -> Format.fprintf fmt "Inj2 %a" (Alcotest.pp b) y
    )
    (fun x y ->
      match x, y with
      | Inj1 x, Inj1 y -> Alcotest.equal a x y
      | Inj2 x, Inj2 y -> Alcotest.equal b x y
      | _ -> false
    )

(* Encoding *)

let test_encode_atoms () =
  check_params "int" ["i", "42"] (int "i", 42);
  check_params "negative int" ["i", "-3"] (int "i", -3);
  check_params "int32" ["i", "2147483647"] (int32 "i", Int32.max_int);
  check_params "int64" ["i", "9223372036854775807"] (int64 "i", Int64.max_int);
  check_params "string" ["s", "a b&c"] (string "s", "a b&c");
  check_params "true bool" ["b", "on"] (bool "b", true);
  check_params "false bool is absent" [] (bool "b", false);
  check_params "unit" [] (unit, ())

let test_encode_compound () =
  check_params "product" ["a", "1"; "b", "x"] (int "a" ** string "b", (1, "x"));
  check_params "missing option" [] (opt (int "i"), None);
  check_params "present option" ["i", "3"] (opt (int "i"), Some 3);
  check_params "set"
    ["i", "4"; "i", "22"; "i", "111"]
    (set int "i", [4; 22; 111]);
  check_params "empty set" [] (set int "i", []);
  check_params "list"
    ["l.x[0]", "1"; "l.y[0]", "a"; "l.x[1]", "2"; "l.y[1]", "b"]
    (list "l" (int "x" ** string "y"), [1, "a"; 2, "b"]);
  check_params "first case of a sum"
    ["a", "1"]
    (sum (int "a") (string "b"), Inj1 1);
  check_params "second case of a sum"
    ["b", "x"]
    (sum (int "a") (string "b"), Inj2 "x");
  check_params "coordinates"
    ["c.x", "3"; "c.y", "4"]
    (coordinates "c", {abscissa = 3; ordinate = 4});
  check_params "any" ["u", "1"; "v", "2"] (any, ["u", "1"; "v", "2"])

let test_encode_suffix () =
  let check msg expected typ v =
    Alcotest.(check (pair (option (list string)) params))
      msg expected (encode typ v)
  in
  check "suffix"
    (Some ["380"; "yo"], [])
    (suffix (int "i" ** string "s"))
    (380, "yo");
  check "suffix and parameters"
    (Some ["777"; "go"; "go"], ["i", "320"])
    (suffix_prod (int "suff" ** all_suffix "endsuff") (int "i"))
    ((777, ["go"; "go"]), 320);
  check "constant in suffix"
    (Some ["a"; "const"; "2"], [])
    (suffix (string "x" ** suffix_const "const" ** int "y"))
    ("a", ((), 2));
  check "no suffix" (None, ["i", "1"]) (int "i") 1

let test_encode_query_string () =
  (* Form encoding: spaces become [+]. *)
  Alcotest.(check (pair (option (list string)) string))
    "escaped query string" (None, "s=a+b%26c%3Dd%2B")
    (construct_params no_nl (string "s") "a b&c=d+")

(* Decoding *)

let test_round_trip () =
  check_round_trip Alcotest.int "int" (int "i") (-12);
  check_round_trip Alcotest.int32 "int32" (int32 "i") Int32.min_int;
  check_round_trip Alcotest.int64 "int64" (int64 "i") Int64.min_int;
  check_round_trip (Alcotest.float 0.) "float" (float "f") 3.25;
  check_round_trip Alcotest.string "string" (string "s") "a b&c=d/é?";
  check_round_trip Alcotest.bool "true" (bool "b") true;
  check_round_trip Alcotest.bool "false" (bool "b") false;
  check_round_trip
    Alcotest.(pair int (pair string bool))
    "product"
    (int "a" ** string "b" ** bool "c")
    (1, ("x", true));
  check_round_trip Alcotest.(option int) "missing option" (opt (int "i")) None;
  check_round_trip
    Alcotest.(option int)
    "present option"
    (opt (int "i"))
    (Some 5);
  check_round_trip
    Alcotest.(list (pair int string))
    "list"
    (list "l" (int "x" ** string "y"))
    [1, "a"; 2, "b"; 3, "c"];
  check_round_trip Alcotest.(list int) "empty list" (list "l" (int "x")) [];
  check_round_trip
    Alcotest.(list (list int))
    "nested lists"
    (list "l" (list "m" (int "x")))
    [[1; 2]; []; [3]];
  check_round_trip point "coordinates" (coordinates "c")
    {abscissa = -1; ordinate = 7};
  check_round_trip
    (binsum Alcotest.int Alcotest.string)
    "first case of a sum"
    (sum (int "a") (string "b"))
    (Inj1 1);
  check_round_trip
    (binsum Alcotest.int Alcotest.string)
    "second case of a sum"
    (sum (int "a") (string "b"))
    (Inj2 "x");
  check_round_trip
    Alcotest.(pair int string)
    "suffix"
    (suffix (int "i" ** string "s"))
    (380, "yo");
  check_round_trip
    Alcotest.(pair (pair int (list string)) int)
    "suffix and parameters"
    (suffix_prod (int "suff" ** all_suffix "endsuff") (int "i"))
    ((777, ["go"; "go"; "go"]), 320)

let test_decode_set () =
  (* The order of a set is unspecified. *)
  Alcotest.(check (list int))
    "set" [4; 22; 111]
    (List.sort compare (decode (set int "i") ["i", "111"; "i", "4"; "i", "22"]));
  Alcotest.(check (list int)) "empty set" [] (decode (set int "i") []);
  let opt_set = set (fun n -> opt (int n)) "i" in
  Alcotest.(check (list (option int)))
    "set of options" [Some 4; Some 22]
    (List.sort compare (decode opt_set ["i", "22"; "i", "4"]));
  Alcotest.(check (list (option int)))
    "empty set of options" [] (decode opt_set []);
  Alcotest.(check (pair (list (option int)) string))
    "set of options before another parameter" ([Some 4], "a")
    (decode (opt_set ** string "s") ["i", "4"; "s", "a"]);
  Alcotest.(check (list (option int)))
    "set of options with an empty value" [Some 4; None; Some 5]
    (decode opt_set ["i", "4"; "i", ""; "i", "5"])

let test_decode_list () =
  let boxes = list "l" (bool "b") in
  let check msg expected l =
    Alcotest.(check (list bool)) msg expected (decode boxes l)
  in
  check "no box" [] [];
  check "boxes not checked" [false; true; false; true]
    ["l.b[1]", "on"; "l.b[3]", "on"];
  Alcotest.(check (list (list int)))
    "empty lists" [[]; [1]; []; [2]]
    (decode
       (list "l" (list "m" (int "i")))
       ["l.m[1].i[0]", "1"; "l.m[3].i[0]", "2"]
    );
  Alcotest.(check int)
    "longest list" 10_001
    (List.length (decode boxes ["l.b[10000]", "on"]));
  (* Parameters that no element of the list takes *)
  List.iter
    (fun name ->
      check_wrong_parameter name (fun () -> decode boxes [name, "on"])
    )
    [ "l.x"
    ; "l.x[1]"
    ; "l.b[-1]"
    ; "l.b[0x1]"
    ; "l.b["
    ; "l."
    ; "l.b[10001]"
    ; "l.b[99999999999999999999]"
    ];
  check_wrong_parameter "options" (fun () ->
      decode (list "l" (opt (int "i"))) ["l.x", "1"]
  );
  check_wrong_parameter "nested lists" (fun () ->
      decode (list "l" (list "m" (int "i"))) ["l.x", "1"]
  );
  (* The names of the elements can contain brackets *)
  List.iter
    (fun name ->
      Alcotest.(check (list bool))
        name [false; false; true]
        (decode (list "l" (bool name)) ["l." ^ name ^ "[2]", "on"])
    )
    ["b[]"; "b[x]"; "b[7]"; "b["];
  check_wrong_parameter "too many boxes, other parameters expected" (fun () ->
      decode (boxes ** any) ["l.b[10001]", "on"]
  );
  (* The cost of the boxes not checked does not depend on the other
     parameters: this would take minutes *)
  let others = List.init 100_000 (fun _ -> "a", "") in
  Alcotest.(check int)
    "many other parameters" 10_001
    (let l, _ = decode (boxes ** any) (others @ ["l.b[10000]", "on"]) in
     List.length l
    );
  (* The parameters that belong to no element of the list do not add
     elements, and the list ends at the first one *)
  let foreign = List.init 10_000 (fun i -> Printf.sprintf "l.x[%d]" i, "1") in
  Alcotest.(check int)
    "many parameters that no element takes" 0
    (List.length (fst (decode (boxes ** any) (others @ foreign))));
  Alcotest.(check (pair (list bool) (list (pair string string))))
    "parameter that no element takes"
    ([], ["l.x[5]", "1"])
    (decode (boxes ** any) ["l.x[5]", "1"]);
  check_wrong_parameter "repeated box" (fun () ->
      decode boxes ["l.b[1]", "on"; "l.b[1]", "on"]
  );
  let uploaded name =
    { Ocsigen.Extensions.tmp_filename = name
    ; filesize = 0L
    ; raw_original_filename = name
    ; file_content_type = None
    }
  in
  Alcotest.(check (list string))
    "files" ["a"; "b"]
    (List.map
       (fun f -> f.Ocsigen.Extensions.tmp_filename)
       (reconstruct_params_
          (list "l" (file "f"))
          []
          ["l.f[1]", uploaded "b"; "l.f[0]", uploaded "a"]
          false None
       )
    );
  (* The number of boxes not checked is limited for all the lists *)
  let decode_nested index =
    decode
      (list "l" (list "m" (bool "b")))
      (List.init 2 (fun i -> Printf.sprintf "l.m[%d].b[%d]" i index, "on"))
  in
  Alcotest.(check (list int))
    "nested lists of boxes" [5001; 5001]
    (List.map List.length (decode_nested 5000));
  check_wrong_parameter "too many boxes in nested lists" (fun () ->
      decode_nested 5001
  )

let test_decode_order () =
  Alcotest.(check (pair int params))
    "any"
    (3, ["b", "1"; "a", "2"; "i", "4"; "b", "0"; "a", "1"])
    (decode
       (int "i" ** any)
       ["b", "1"; "i", "3"; "a", "2"; "i", "4"; "b", "0"; "a", "1"]
    );
  Alcotest.(check (pair (list int) params))
    "set, then any"
    ([2; 1; 2], ["j", "1"; "a", "3"])
    (decode
       (set int "i" ** any)
       ["i", "2"; "j", "1"; "i", "1"; "a", "3"; "i", "2"]
    )

(* One request must not keep the server busy: if the cost is quadratic, each
   case takes from 40 seconds to minutes. *)
let test_decode_cost () =
  let n = 50_000 in
  let check msg expected typ l =
    let start = Sys.time () in
    let elements, others = decode (typ ** any) l in
    let time = Sys.time () -. start in
    Alcotest.(check (pair int int))
      msg expected
      (List.length elements, List.length others);
    if time > 10. then Alcotest.failf "%s: decoded in %.1f s" msg time
  in
  let others = List.init n (fun _ -> "a", "") in
  check "set after other parameters" (n, n) (set int "i")
    (others @ List.init n (fun _ -> "i", "1"));
  check "set of equal values" (100_000, 0) (set int "i")
    (List.init 100_000 (fun _ -> "i", "1"));
  check "list in reverse order" (n, 0)
    (list "l" (int "x"))
    (List.init n (fun i -> Printf.sprintf "l.x[%d]" (n - 1 - i), "1"));
  check "list of sums" (n, 0)
    (list "l" (sum (bool "b") (int "x")))
    (List.init n (fun i -> Printf.sprintf "l.x[%d]" i, "1"));
  (* As many absent elements as allowed *)
  check "lists that start with an absent element" (10_000, n)
    (list "l" (list "m" (bool "b")))
    (others @ List.init 10_000 (fun i -> Printf.sprintf "l.m[%d].b[1]" i, "on"))

let test_decode_optional () =
  Alcotest.(check bool) "absent bool" false (decode (bool "b") []);
  Alcotest.(check bool) "bool with any value" true (decode (bool "b") ["b", "x"]);
  Alcotest.(check (option int))
    "empty int" None
    (decode (opt (int "i")) ["i", ""]);
  Alcotest.(check (option string))
    "empty string with opt" (Some "")
    (decode (opt (string "s")) ["s", ""]);
  Alcotest.(check (option string))
    "empty string with neopt" None
    (decode (neopt (string "s")) ["s", ""]);
  Alcotest.(check (option string))
    "non-empty string with neopt" (Some "x")
    (decode (neopt (string "s")) ["s", "x"])

let test_decode_errors () =
  check_wrong_parameter "missing parameter" (fun () -> decode (int "i") []);
  check_wrong_parameter "unexpected parameter" (fun () ->
      decode (int "i") ["i", "1"; "j", "2"]
  );
  check_wrong_parameter "unit with a parameter" (fun () ->
      decode unit ["i", "1"]
  );
  check_typing_error "not an int" ["i"] (fun () -> decode (int "i") ["i", "x"]);
  check_typing_error "not the JSON of an int" ["j"] (fun () ->
      decode (ocaml "j" [%json: int]) ["j", "x"]
  );
  check_typing_error "all the errors of a product" ["a"; "b"] (fun () ->
      decode (int "a" ** float "b") ["a", "x"; "b", "y"]
  );
  check_typing_error "error in a list" ["l.x[1]"] (fun () ->
      decode (list "l" (int "x")) ["l.x[0]", "1"; "l.x[1]", "z"]
  );
  let not_an_int name = name, Failure "int_of_string" in
  Alcotest.check_raises "all the errors of a set, in order"
    (Common.Eliom_Typing_Error [not_an_int "c.y"; not_an_int "c.x"])
    (fun () ->
      ignore
        (decode (set coordinates "c")
           [ "c.x", "1"
           ; "c.y", "a"
           ; "c.x", "b"
           ; "c.y", "2"
           ; "c.x", "3"
           ; "c.y", "4"
           ]
        )
    );
  check_typing_error "rejected by the type checker" ["<type_check>"] (fun () ->
      decode
        (type_checker (fun i -> if i < 0 then failwith "negative") (int "i"))
        ["i", "-1"]
  )

let test_decode_files () =
  let upload =
    { Ocsigen.Request.tmp_filename = "/tmp/upload"
    ; filesize = 3L
    ; raw_original_filename = "a.txt"
    ; file_content_type = None
    }
  in
  let name = Option.map (fun f -> f.Ocsigen.Request.raw_original_filename) in
  let check msg expected (f, x) =
    Alcotest.(check (pair (option string) string)) msg expected (name f, x)
  in
  let typ = opt (file "f") ** string "x" in
  check "optional file" (Some "a.txt", "1")
    (decode ~files:["f", upload] typ ["x", "1"]);
  check "missing optional file, then a field" (None, "1") (decode typ ["x", "1"]);
  Alcotest.(check (pair string (option string)))
    "field, then a missing optional file" ("1", None)
    (let x, f = decode (string "x" ** opt (file "f")) ["x", "1"] in
     x, name f
    );
  check_typing_error "missing file" ["f"] (fun () ->
      decode (file "f" ** string "x") ["x", "1"]
  );
  let set_typ = set file "f" ** string "x" in
  let check_set msg expected (files, x) =
    let names =
      List.map (fun f -> f.Ocsigen.Request.raw_original_filename) files
    in
    Alcotest.(check (pair (list string) string))
      msg expected
      (List.sort compare names, x)
  in
  check_set "set of files, none" ([], "1") (decode set_typ ["x", "1"]);
  check_set "set of files, one" (["a.txt"], "1")
    (decode ~files:["f", upload] set_typ ["x", "1"]);
  check_set "set of files, two"
    (["a.txt"; "b.txt"], "1")
    (decode
       ~files:["f", upload; "f", {upload with raw_original_filename = "b.txt"}]
       set_typ
       ["x", "1"]
    );
  Alcotest.(check (list (pair (option string) string)))
    "list with a missing optional file"
    [None, "a"; Some "a.txt", "b"]
    (List.map
       (fun (f, s) -> name f, s)
       (decode
          ~files:["l.f[1]", upload]
          (list "l" (opt (file "f") ** string "s"))
          ["l.s[0]", "a"; "l.s[1]", "b"]
       )
    );
  Alcotest.(check (pair (option string) (list (pair string string))))
    "missing optional file, then any"
    (None, ["u", "1"; "v", "2"])
    (let f, l = decode (opt (file "f") ** any) ["u", "1"; "v", "2"] in
     name f, List.sort compare l
    )

let test_decode_suffix () =
  let typ = suffix (int "i" ** string "s") in
  Alcotest.(check (pair int string))
    "from the URL" (3, "x")
    (decode ~suffix:["3"; "x"] typ []);
  check_wrong_parameter "suffix too short" (fun () ->
      decode ~suffix:["3"] typ []
  );
  check_wrong_parameter "suffix too long" (fun () ->
      decode ~suffix:["3"; "x"; "y"] typ []
  );
  check_typing_error "not an int" ["<suffix>"] (fun () ->
      decode ~suffix:["x"; "x"] typ []
  );
  check_wrong_parameter "wrong constant" (fun () ->
      decode ~suffix:["a"; "other"; "2"]
        (suffix (string "x" ** suffix_const "const" ** int "y"))
        []
  );
  Alcotest.(check (pair int string))
    "version without suffix" (3, "x")
    (decode ~nosuffix:true typ ["i", "3"; "s", "x"]);
  check_wrong_parameter "no suffix" (fun () -> decode typ ["i", "3"; "s", "x"])

let test_decode_suffix_slashes () =
  (* A value is one segment, even with a slash: Eliom writes it %2F. *)
  Alcotest.(check (pair int string))
    "slash in a value" (3, "x/y")
    (decode ~suffix:["3"; "x/y"] (suffix (int "i" ** string "s")) []);
  (* A whole suffix is split on slashes, without ".." segments. *)
  Alcotest.(check (list string))
    "whole suffix" ["a"; "b"; "c"; "d"; "e"]
    (decode ~suffix:["a"; "b/c"; ".."; "d/../e"] (suffix (all_suffix "p")) []);
  Alcotest.(check string)
    "whole suffix as a string" "a/b"
    (decode ~suffix:["a/.."; "b"] (suffix (all_suffix_string "p")) [])

let test_invalid_suffix () =
  (* A service taking these parameters in its suffix would fail at each
     request: they are rejected when the suffix is built. *)
  let rejected ?(fn = "suffix") name msg f =
    Alcotest.check_raises name
      (Invalid_argument ("Eliom.Parameter." ^ fn ^ ": " ^ msg))
      (fun () -> ignore (f ()))
  in
  let not_last = "a list or a set must end the path" in
  rejected ~fn:"suffix_prod" "any"
    "it cannot contain Parameter.any (use all_suffix)" (fun () ->
      suffix_prod any any
  );
  rejected "unit" "it cannot contain unit" (fun () -> suffix (int "i" ** unit));
  rejected "list not last" not_last (fun () ->
      suffix (list "l" (int "i") ** int "j")
  );
  rejected "list not last, in parentheses" not_last (fun () ->
      suffix ((int "i" ** list "l" (int "j")) ** int "k")
  );
  rejected "optional list not last" not_last (fun () ->
      suffix (opt (list "l" (int "i")) ** int "j")
  );
  rejected "list of lists" not_last (fun () ->
      suffix (list "l" (list "m" (int "i")))
  );
  rejected "optional file" "it cannot contain a file" (fun () ->
      suffix (opt (file "f"))
  );
  ignore (suffix (int "i" ** list "l" (int "j")) : _ params_type);
  ignore (suffix (int "i" ** opt (list "l" (int "j"))) : _ params_type);
  (* The parameters after the suffix are GET parameters, outside the path. *)
  ignore (suffix_prod (list "l" (int "i")) (int "j" ** any) : _ params_type)

let test_decode_whole_suffix_parameter () =
  (* In the version of a service without suffix, the whole suffix is a
     parameter, without ".." segments as well. *)
  Alcotest.(check (list string))
    "list" ["a"; "b"]
    (decode ~nosuffix:true (suffix (all_suffix "p")) ["p", "../a/../b"]);
  Alcotest.(check string)
    "string" "a/b"
    (decode ~nosuffix:true (suffix (all_suffix_string "p")) ["p", "../a/b"])

(* Names *)

let test_names () =
  Alcotest.(check (pair bool (pair string string)))
    "product"
    (false, ("a", "b"))
    (make_params_names (int "a" ** opt (string "b")));
  Alcotest.(check bool)
    "suffix" true
    (fst (make_params_names (suffix (int "i"))));
  let _, names = make_params_names (list "l" (int "x" ** string "y")) in
  Alcotest.(check (list (pair string string)))
    "list iterator"
    ["l.x[0]", "l.y[0]"; "l.x[1]", "l.y[1]"]
    (names.it (fun (x, y) () acc -> (x, y) :: acc) [(); ()] []);
  Alcotest.(check (pair string string))
    "prefix" ("p.a", "p.b")
    (snd (make_params_names (add_pref_params "p." (int "a" ** string "b"))))

(* Non-localised parameters *)

let test_non_localized () =
  let nl = make_non_localized_parameters ~prefix:"app" ~name:"n" (int "i") in
  let pnl =
    make_non_localized_parameters ~prefix:"app" ~name:"p" ~persistent:true
      (string "s")
  in
  Alcotest.(check string) "name" "__nl_n_app-n.i" (get_nl_params_names nl);
  Alcotest.(check string)
    "persistent name" "__nl_p_app-p.s" (get_nl_params_names pnl);
  let set =
    add_nl_parameter (add_nl_parameter empty_nl_params_set nl 1) pnl "x"
  in
  Alcotest.check params "set"
    ["__nl_n_app-n.i", "1"; "__nl_p_app-p.s", "x"]
    (sorted (list_of_nl_params_set set));
  Alcotest.check params "with service parameters"
    ["__nl_n_app-n.i", "2"; "a", "1"]
    (snd (encode (nl_prod (int "a") nl) (1, 2)));
  Alcotest.check_raises "dot in the name"
    (Failure "Non localized parameters names cannot contain dots.") (fun () ->
      ignore (make_non_localized_parameters ~prefix:"app" ~name:"a.b" (int "i"))
  )

let suite =
  ( "parameter"
  , [ Alcotest.test_case "encode atoms" `Quick test_encode_atoms
    ; Alcotest.test_case "encode compound" `Quick test_encode_compound
    ; Alcotest.test_case "encode suffix" `Quick test_encode_suffix
    ; Alcotest.test_case "encode query string" `Quick test_encode_query_string
    ; Alcotest.test_case "round trip" `Quick test_round_trip
    ; Alcotest.test_case "decode set" `Quick test_decode_set
    ; Alcotest.test_case "decode list" `Quick test_decode_list
    ; Alcotest.test_case "decode order" `Quick test_decode_order
    ; Alcotest.test_case "decode cost" `Quick test_decode_cost
    ; Alcotest.test_case "decode optional" `Quick test_decode_optional
    ; Alcotest.test_case "decode errors" `Quick test_decode_errors
    ; Alcotest.test_case "decode files" `Quick test_decode_files
    ; Alcotest.test_case "decode suffix" `Quick test_decode_suffix
    ; Alcotest.test_case "decode suffix with slashes" `Quick
        test_decode_suffix_slashes
    ; Alcotest.test_case "invalid suffix" `Quick test_invalid_suffix
    ; Alcotest.test_case "decode whole suffix parameter" `Quick
        test_decode_whole_suffix_parameter
    ; Alcotest.test_case "names" `Quick test_names
    ; Alcotest.test_case "non-localized" `Quick test_non_localized
    ] )
