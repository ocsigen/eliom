(* Standalone mode with an application name and a site directory, then a
   remote server given by Eliom.Client.init_client_app. *)

let () = Show.mode (); Show.page (); Show.session ()

let () =
  Eliom.Client.init_client_app ~app_name:"remote_app" ~ssl:true
    ~hostname:"remote.example" ~port:8443 ~site_dir:["site"] ();
  print_endline "-- init_client_app";
  Show.mode ();
  Show.page ();
  Show.session ()
