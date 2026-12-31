(* The client chooses the same service as the server (../../server/routing) for
   the requests of ../../routing/requests.ml. *)

module _ = Services

let send url meth post_params =
  match Js_of_ocaml.Url.url_of_string ("http://eliom-test:8080" ^ url) with
  | Some (Http {hu_path; hu_arguments; _}) ->
      Eliom.Client.change_page_unknown ~meth hu_path hu_arguments post_params
  | _ -> invalid_arg url

let answer = function
  | Requests.Get url -> send url `Get []
  | Post (url, params) -> send url `Post params

let () =
  List.iter
    (fun request ->
      print_endline (Requests.to_string request);
      Lwt.async (fun () ->
          Lwt.catch
            (fun () -> answer request)
            (function
              | Eliom.Common.(
                  Eliom_404 | Eliom_Wrong_parameter | Eliom_Typing_Error _) ->
                  print_endline "  -> no page";
                  Lwt.return_unit
              | exn -> Lwt.reraise exn
              )
      )
    )
    Requests.all
