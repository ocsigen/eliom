(* The first page: the one of the service of the URL, or the
   default one. An error in a handler is not hidden by the default page. *)

module Service = Eliom.Standalone.Service

let unit_get = Eliom.Service.Get Eliom.Parameter.unit
let main = Service.create ~path:(Eliom.Service.Path [""]) ~meth:unit_get ()

let item =
  Service.create ~path:(Eliom.Service.Path ["item"])
    ~meth:(Eliom.Service.Get (Eliom.Parameter.int "id"))
    ()

let print_error exn = Printf.printf "error: %s\n%!" (Printexc.to_string exn)

let () =
  Lwt.async_exception_hook := print_error;
  Eliom.Registration.Unit.register ~service:main (fun () () ->
      print_endline "main page"; Lwt.return_unit
  );
  Eliom.Registration.Unit.register ~service:item (fun id () ->
      Printf.printf "item %d\n%!" id;
      if id = 0 then failwith "no item 0" else Lwt.return_unit
  )

let start ~default url =
  Printf.printf "%s\n%!" url;
  Js_of_ocaml.(Js.Unsafe.global##.location##.href := Js.string url);
  Lwt.catch
    (fun () -> Eliom.Standalone.start ~default)
    (fun exn -> print_error exn; Lwt.return_unit)

let () =
  (* An error there does not prevent the display of the page *)
  Eliom.Client.onload (fun () ->
      print_endline "document loaded";
      failwith "onload"
  );
  Lwt.async (fun () -> Eliom.Standalone.start ~default:main);
  print_endline "program loaded"

(* After the load, [start] calls the handler at once *)
let () =
  Lwt.async @@ fun () ->
  let open Lwt.Syntax in
  let* () = Eliom.Client.wait_load_end () in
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
  Lwt.catch
    (fun () -> Eliom.Client.change_page ~service:action () ())
    (fun exn -> print_error exn; Lwt.return_unit)
