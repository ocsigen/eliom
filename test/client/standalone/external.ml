(* Without Eliom server, requests to other servers have no Eliom header, even
   if they are on the host of the page. With a server, they do if they are
   on its host.
   All the 2xx status codes are successes.
   The body of a request can be a form, or raw data with its content type.
   The headers given to a call are for this call only, and a redirection by
   Eliom to another origin does not get them. *)

let print name request =
  Printf.printf "-- %s\n%!" name;
  Lwt.async (fun () ->
      Lwt.catch
        (fun () -> Lwt.map (Printf.printf "%S\n%!") (request ()))
        (function
          | Eliom.Request.Failed_request code ->
              Printf.printf "failed: %d\n%!" code;
              Lwt.return_unit
          | Invalid_argument message ->
              Printf.printf "invalid: %s\n%!" message;
              Lwt.return_unit
          | exn -> Lwt.reraise exn
          )
  )

let call ?(path = ["api"]) ?headers name prefix =
  let service =
    Eliom.Service.extern ~prefix ~path
      ~meth:(Eliom.Service.Get Eliom.Parameter.unit) ()
  in
  print name (fun () -> Eliom.Client.call_service ~service ?headers () ())

(* A service of the Eliom server, once there is one *)
let service =
  Eliom.Standalone.Service.create ~path:(Eliom.Service.Path ["empty"])
    ~meth:(Eliom.Service.Get Eliom.Parameter.unit) ()

let send name meth data =
  let service =
    Eliom.Service.extern ~prefix:"http://api.example" ~path:["items"] ~meth ()
  in
  print name (fun () -> Eliom.Client.call_service ~service 1 data)

let () =
  let open Eliom.Service in
  let id = Eliom.Parameter.int "id" in
  let json = Some ("application/json", {|{"name":"café"}|}) in
  send "form" (Post (id, Eliom.Parameter.string "name")) "a b";
  send "raw POST data" (Post (id, Eliom.Parameter.raw_post_data)) json;
  send "PUT" (Put id) json;
  send "DELETE" (Delete id) json;
  send "DELETE without body" (Delete id) None;
  send "POST without body" (Post (id, Eliom.Parameter.raw_post_data)) None;
  send "binary data, without content type" (Put id) (Some ("", "\xff\x00A"))

let () =
  call "same host, other port" "http://eliom-test:3000";
  call "other host" "http://api.example";
  call "created" ~path:["created"] "http://api.example";
  call "missing" ~path:["missing"] "http://api.example";
  call "no content" ~path:["empty"] "http://api.example";
  let headers = ["Authorization", "Bearer token"; "x-lang", "fr"] in
  Eliom.Client.Additional_headers.add "X-Lang" "en";
  call "headers" ~headers "http://api.example";
  call "only the additional header" "http://api.example";
  call "content type"
    ~headers:["Content-Type", "text/plain"]
    "http://api.example";
  Eliom.Client.Additional_headers.remove "X-Lang";
  Eliom.Client.init_client_app ~app_name:"app" ~hostname:"eliom-test" ~port:8080
    ~site_dir:[] ();
  call "Eliom server" "http://eliom-test:8080";
  print "Eliom server, no content" (fun () ->
      Eliom.Client.call_service ~service () ()
  );
  call "headers, redirection" ~path:["moved"] ~headers "http://eliom-test:8080";
  call "headers, redirection to a host that Url does not understand"
    ~path:["moved-unknown"] ~headers "http://my_app:8080";
  call "headers, redirection to another origin" ~path:["moved-away"] ~headers
    "http://eliom-test:8080";
  call "headers, redirection to another port" ~path:["moved-port"] ~headers
    "http://eliom-test:8080";
  (* Js_of_ocaml does not parse these URLs *)
  call "host with an underscore" "http://other_host";
  call "host of the application, with a user name" "http://me@eliom-test:8080";
  call "without scheme" "//api.example";
  call "space before the scheme" " http://api.example";
  call "backslashes" "/\\api.example";
  call "tab between the slashes" "/\t/api.example";
  Eliom.Client.init_client_app ~app_name:"app" ~hostname:"Remote.Example"
    ~site_dir:[] ();
  call "Eliom server with uppercase letters" "http://Remote.Example"
