(* Without Eliom server, requests to other servers have no Eliom header, even
   if they are on the host of the page. With a server, they have.
   All the 2xx status codes are successes. *)

let print name request =
  Printf.printf "-- %s\n%!" name;
  Lwt.async (fun () ->
      Lwt.catch
        (fun () -> Lwt.map (Printf.printf "%S\n%!") (request ()))
        (function
          | Eliom.Request.Failed_request code ->
              Printf.printf "failed: %d\n%!" code;
              Lwt.return_unit
          | exn -> Lwt.reraise exn
          )
  )

let call ?(path = ["api"]) name prefix =
  let service =
    Eliom.Service.extern ~prefix ~path
      ~meth:(Eliom.Service.Get Eliom.Parameter.unit) ()
  in
  print name (fun () -> Eliom.Client.call_service ~service () ())

(* A service of the Eliom server, once there is one *)
let service =
  Eliom.Standalone.Service.create ~path:(Eliom.Service.Path ["empty"])
    ~meth:(Eliom.Service.Get Eliom.Parameter.unit) ()

let () =
  call "same host, other port" "http://eliom-test:3000";
  call "other host" "http://api.example";
  call "created" ~path:["created"] "http://api.example";
  call "missing" ~path:["missing"] "http://api.example";
  call "no content" ~path:["empty"] "http://api.example";
  Eliom.Client.init_client_app ~app_name:"app" ~hostname:"eliom-test" ~port:8080
    ~site_dir:[] ();
  call "Eliom server" "http://eliom-test:8080";
  print "Eliom server, no content" (fun () ->
      Eliom.Client.call_service ~service () ()
  )
