(* The first page: the one of the service of the URL, or the
   default one. An error in a handler is not hidden by the default page. *)

module Service = Eliom.Standalone.Service

let unit_get = Eliom.Service.Get Eliom.Parameter.unit
let main = Service.create ~path:(Eliom.Service.Path [""]) ~meth:unit_get ()

let item =
  Service.create ~path:(Eliom.Service.Path ["item"])
    ~meth:(Eliom.Service.Get (Eliom.Parameter.int "id"))
    ()

(* A service that displays a page, so that the URL changes *)
let page =
  Service.create ~path:(Eliom.Service.Path ["page"])
    ~meth:(Eliom.Service.Get (Eliom.Parameter.int "id"))
    ()

let slow = Service.create ~path:(Eliom.Service.Path ["slow"]) ~meth:unit_get ()
let slow_result, wake_slow = Lwt.wait ()

let early =
  Service.create ~path:(Eliom.Service.Path ["early"]) ~meth:unit_get ()

let early_result, wake_early = Lwt.wait ()
let first = ref true
let print_error exn = Printf.printf "error: %s\n%!" (Printexc.to_string exn)

let () =
  Lwt.async_exception_hook := print_error;
  Eliom.Registration.Unit.register ~service:main (fun () () ->
      print_endline "main page";
      if !first
      then (
        first := false;
        Eliom.Client.change_url ~replace:true ~service:main ()
      );
      Lwt.return_unit
  );
  (* It has the URL of an item once it is ready *)
  Eliom.Registration.Unit.register ~service:early (fun () () ->
      print_endline "early page";
      Lwt.map (Eliom.Client.change_url ~service:item) early_result
  );
  Eliom.Registration.Unit.register ~service:slow (fun () () ->
      print_endline "slow page"; slow_result
  );
  Eliom.Registration.Unit.register ~service:item (fun id () ->
      Printf.printf "item %d\n%!" id;
      if id = 0 then failwith "no item 0" else Lwt.return_unit
  );
  Eliom.Registration.Html.register ~service:page (fun id () ->
      Printf.printf "page %d\n%!" id;
      Lwt.return
        (Eliom.Content.Html.Of_dom.of_html
           Js_of_ocaml.(Js.Unsafe.global##emptyPage ())
        )
  )

let start ~default url =
  Printf.printf "%s\n%!" url;
  Js_of_ocaml.(Js.Unsafe.global##.location##.href := Js.string url);
  Lwt.catch
    (fun () -> Eliom.Standalone.start ~default)
    (fun exn -> print_error exn; Lwt.return_unit)

let go_back url : unit =
  Printf.printf "back to %s\n%!" url;
  Js_of_ocaml.(Js.Unsafe.global##goBack (Js.string url))

let () =
  (* An error there does not prevent the display of the page *)
  Eliom.Client.onload (fun () ->
      print_endline "document loaded";
      Lwt.async (Eliom.Client.change_page ~service:early ());
      failwith "onload"
  );
  Lwt.async (fun () -> Eliom.Standalone.start ~default:main);
  print_endline "program loaded"

(* After the load, [start] calls the handler at once *)
let () =
  Lwt.async @@ fun () ->
  let open Lwt.Syntax in
  let* () = Eliom.Client.wait_load_end () in
  (* The first page does not replace the one that the program asked for *)
  Lwt.wakeup wake_early 6;
  let* () =
    Lwt_list.iter_s
      (fun url -> start ~default:main ("http://eliom-test:8080" ^ url))
      ["/"; "/item?id=3"; "/item?id=x"; "/item"; "/nowhere"; "/item?id=0"]
  in
  (* The protocol of a wrapper *)
  let* () = start ~default:main "app://localhost/index.html" in
  let unregistered =
    Service.create ~path:(Eliom.Service.Path ["unregistered"]) ~meth:unit_get ()
  in
  let* () = start ~default:unregistered "http://eliom-test:8080/nowhere" in
  (* The page displayed after an action fails *)
  let action =
    Service.create ~path:Eliom.Service.No_path
      ~meth:(Eliom.Service.Post (Eliom.Parameter.unit, Eliom.Parameter.unit))
      ()
  in
  Eliom.Registration.Action.register ~app:"app" ~service:action (fun () () ->
      print_endline "action"; Lwt.return_unit
  );
  Eliom.Client.change_url ~service:item 0;
  let* () =
    Lwt.catch
      (fun () -> Eliom.Client.change_page ~service:action () ())
      (fun exn -> print_error exn; Lwt.return_unit)
  in
  (* The user goes to another page before the error *)
  let slow_start = start ~default:main "http://eliom-test:8080/slow" in
  Eliom.Client.change_url ~service:item 4;
  Lwt.wakeup_exn wake_slow Eliom.Common.Eliom_404;
  let* () = slow_start in
  (* The page of the URL, or the default one *)
  go_back "http://eliom-test:8080/item?id=5";
  go_back "http://eliom-test:8080/nowhere";
  (* A service that does not exist anymore: the page of the path, with its URL *)
  go_back "http://eliom-test:8080/item?id=6&__co_eliom_x=1&__eliom__=old";
  go_back "http://eliom-test:8080/nowhere?__co_eliom_x=1&__eliom__=old";
  let* () =
    Lwt_list.iter_s
      (fun url -> start ~default:main ("http://eliom-test:8080" ^ url))
      [ "/page?id=1&__co_eliom_x=1&__eliom__=old"
      ; "/page?id=2&__na_eliom_x=1&__eliom_na__name=old"
      ; "/nowhere?__co_eliom_x=1&__eliom__=old"
      ]
  in
  Lwt.return_unit
