(* Without Eliom server, requests to other servers have no Eliom header, even
   if they are on the host of the page. With a server, they have. *)

let call ?(path = ["api"]) name prefix =
  let service =
    Eliom.Service.extern ~prefix ~path
      ~meth:(Eliom.Service.Get Eliom.Parameter.unit) ()
  in
  Printf.printf "-- %s\n%!" name;
  Lwt.async (fun () ->
      Lwt.catch
        (fun () ->
          Lwt.map (Printf.printf "%s\n%!")
            (Eliom.Client.call_service ~service () ())
        )
        (function
          | Eliom.Request.Failed_request code ->
              Printf.printf "failed: %d\n%!" code;
              Lwt.return_unit
          | exn -> Lwt.fail exn
          )
  )

let () =
  call "same host, other port" "http://eliom-test:3000";
  call "other host" "http://api.example";
  call "no content" ~path:["empty"] "http://api.example";
  Eliom.Client.init_client_app ~app_name:"app" ~hostname:"eliom-test" ~port:8080
    ~site_dir:[] ();
  call "Eliom server" "http://eliom-test:8080";
  call "Eliom server, no content" ~path:["empty"] "http://eliom-test:8080"
