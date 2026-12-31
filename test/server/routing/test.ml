(* The answers of the server to the requests of ../../routing/requests.ml: the
   reference for the client (../../client/routing). *)

open Lwt.Syntax
open Eliom_test_server

let send browser = function
  | Requests.Get url -> Browser.get browser url
  | Post (url, params) -> Browser.post browser url params

let rec answer browser request =
  let* r = send browser request in
  match r.Browser.status, Browser.header r "location" with
  | 200, _ -> Lwt.return r.body
  | (400 | 404), _ -> Lwt.return "no page"
  | 301, Some location ->
      answer browser (Get (Uri.path_and_query (Uri.of_string location)))
  | status, _ -> Lwt.return (Printf.sprintf "status %d" status)

let () =
  Server_harness.with_server "./server.exe" @@ fun server ->
  Lwt_main.run
  @@ Lwt_list.iter_s
       (fun request ->
         let+ answer = answer (Browser.create server) request in
         Printf.printf "%s\n  -> %s\n" (Requests.to_string request) answer
       )
       Requests.all
