(* Services created on the client in standalone mode: their URLs. Then the
   program gets a remote server, and cannot create services anymore. *)

module Service = Eliom.Standalone.Service

let print_url name url = Printf.printf "%s: %s\n" name url

let main =
  Service.create ~path:(Eliom.Service.Path [""])
    ~meth:(Eliom.Service.Get Eliom.Parameter.unit) ()

let item =
  Service.create
    ~path:(Eliom.Service.Path ["shop"; "item"])
    ~meth:(Eliom.Service.Get (Eliom.Parameter.int "id"))
    ()

let pathless =
  Service.create ~name:"pathless" ~path:Eliom.Service.No_path
    ~meth:(Eliom.Service.Get (Eliom.Parameter.string "text"))
    ()

let attached_get =
  Service.create_attached_get ~name:"attached" ~fallback:main
    ~get_params:(Eliom.Parameter.string "text")
    ()

let attached_post =
  Service.create_attached_post ~name:"post" ~fallback:item
    ~post_params:(Eliom.Parameter.string "text")
    ()

let register service =
  Eliom.Registration.Unit.register ~service (fun _ _ -> Lwt.return_unit)

(* Once registered, a service has relative URLs *)
let () =
  let absolute = Eliom.Eliom_uri.make_string_uri ~service:item 1 in
  register main;
  register item;
  register pathless;
  register attached_get;
  register attached_post;
  print_url "not registered" absolute;
  print_url "main" (Eliom.Eliom_uri.make_string_uri ~service:main ());
  print_url "item" (Eliom.Eliom_uri.make_string_uri ~service:item 1);
  print_url "pathless" (Eliom.Eliom_uri.make_string_uri ~service:pathless "a&b");
  print_url "attached GET"
    (Eliom.Eliom_uri.make_string_uri ~service:attached_get "a&b")

(* A service without name gets a random one *)
let () =
  let name () = Eliom.Lib.make_cryptographic_safe_string ~len:12 () in
  let a = name () and b = name () in
  Printf.printf "random names: %d characters, different: %b\n" (String.length a)
    (a <> b)

let () =
  Eliom.Client.init_client_app ~app_name:"remote_app" ~hostname:"remote.example"
    ~site_dir:[] ();
  let check name create =
    Printf.printf "%s with a server: %s\n" name
      ( match create () with
      | _ -> "created"
      | exception Eliom.Standalone.Not_standalone -> "Not_standalone"
      )
  in
  check "start" (fun () -> Eliom.Standalone.start ~default:main);
  check "create" (fun () ->
      ignore
        (Service.create ~path:(Eliom.Service.Path ["new"])
           ~meth:(Eliom.Service.Get Eliom.Parameter.unit) ()
        )
  );
  check "create_attached_get" (fun () ->
      ignore
        (Service.create_attached_get ~fallback:main
           ~get_params:(Eliom.Parameter.string "text")
           ()
        )
  );
  check "create_attached_post" (fun () ->
      ignore
        (Service.create_attached_post ~fallback:main
           ~post_params:(Eliom.Parameter.string "text")
           ()
        )
  )
