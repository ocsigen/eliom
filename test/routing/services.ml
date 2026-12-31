(* The services of the test. Compiled for the server and for the client, each
   one with its own module [Tier]. Each directory is a case. *)

module P = Eliom.Parameter

let service ?priority path params answer =
  let service =
    Tier.create ?priority ~path:(Eliom.Service.Path path)
      ~meth:(Eliom.Service.Get params) ()
  in
  Tier.register service (fun params () -> answer params);
  service

let get ?priority path params answer =
  ignore (service ?priority path params answer)

let path name l = name ^ " " ^ String.concat "|" l

(* The same path and compatible parameters: the first one *)
let () =
  get ["order"] P.(string "x") (fun x -> "first " ^ x);
  get ["order"] P.(int "x") (Printf.sprintf "second %d")

(* The highest priority, for any order of registration *)
let () =
  get ["priority"; "last"] P.(string "x") (fun x -> "default " ^ x);
  get ~priority:1 ["priority"; "last"] P.(int "x") (Printf.sprintf "high %d");
  get ~priority:1 ["priority"; "first"] P.(int "x") (Printf.sprintf "high %d");
  get ["priority"; "first"] P.(string "x") (fun x -> "default " ^ x);
  get ~priority:(-1) ["priority"; "low"] P.(int "x") (Printf.sprintf "low %d");
  get ["priority"; "low"] P.(string "x") (fun x -> "default " ^ x)

(* An exact path wins over a suffix *)
let () =
  get ["suffix"; "page"] P.unit (fun () -> "page");
  get ["suffix"; "dir"; ""] P.unit (fun () -> "dir");
  get ["suffix"; "dir"; "page"] P.unit (fun () -> "page of dir");
  get ["suffix"; ""] P.(suffix (all_suffix "path")) (path "suffix")

(* The priority wins over an exact path *)
let () =
  get ["high"; "page"] P.unit (fun () -> "page");
  get ["high"; "dir"; ""] P.unit (fun () -> "dir");
  get ~priority:1 ["high"; ""] P.(suffix (all_suffix "path")) (path "suffix")

let () =
  get ["low"; "page"] P.unit (fun () -> "page");
  get ["low"; "dir"; ""] P.unit (fun () -> "dir");
  get ~priority:(-1) ["low"; ""] P.(suffix (all_suffix "path")) (path "suffix")

(* A page and a directory on the same path: the highest priority *)
let () =
  get ["both"; "dir"] P.unit (fun () -> "page");
  get ~priority:1 ["both"; "dir"; "x"] P.unit (fun () -> "x");
  get ~priority:1 ["both"; "page"] P.unit (fun () -> "page");
  get ["both"; "page"; "x"] P.unit (fun () -> "x")

(* Attached services, on a path where another service takes any parameter *)
let () =
  get ["attached"] P.any (fun l ->
      "any " ^ String.concat " " (List.map (fun (n, v) -> n ^ "=" ^ v) l)
  );
  let fallback = service ["attached"] P.unit (fun () -> "fallback") in
  let attached name =
    let service =
      Tier.create_attached_get ~name ~fallback ~get_params:(P.string "x") ()
    in
    Tier.register service (fun x () -> name ^ " " ^ x)
  in
  attached "a";
  attached "b";
  let service =
    Tier.create_attached_post ~name:"post" ~fallback ~post_params:(P.string "x")
      ()
  in
  Tier.register service (fun () x -> "post " ^ x)

(* Services without path *)
let () =
  let service =
    Tier.create ~name:"pathless" ~path:Eliom.Service.No_path
      ~meth:(Eliom.Service.Get (P.string "x"))
      ()
  in
  Tier.register service (fun x () -> "pathless " ^ x);
  let service =
    Tier.create ~name:"pathless_post" ~path:Eliom.Service.No_path
      ~meth:(Eliom.Service.Post (P.unit, P.string "x"))
      ()
  in
  Tier.register service (fun () x -> "pathless post " ^ x)
