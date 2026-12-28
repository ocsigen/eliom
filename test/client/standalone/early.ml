(* A function given to [onload] asks for a page, which is displayed before the
   first page: the handler of the first page is not called. *)

module Service = Eliom.Standalone.Service

let unit_get = Eliom.Service.Get Eliom.Parameter.unit
let main = Service.create ~path:(Eliom.Service.Path [""]) ~meth:unit_get ()

let early =
  Service.create ~path:(Eliom.Service.Path ["early"]) ~meth:unit_get ()

let register service name =
  Eliom.Registration.Unit.register ~service (fun () () ->
      print_endline name;
      Eliom.Client.change_url ~service ();
      Lwt.return_unit
  )

let run message f =
  Lwt.async (fun () -> Lwt.map (fun () -> print_endline message) (f ()))

let () =
  (* The URL of the first page *)
  Js_of_ocaml.(
    Js.Unsafe.global##.location##.href := Js.string "http://eliom-test:8080/"
  );
  register main "main page";
  register early "early page";
  Eliom.Client.onload (fun () ->
      run "early page displayed" (Eliom.Client.change_page ~service:early ())
  );
  run "started" (fun () -> Eliom.Standalone.start ~default:main);
  print_endline "program loaded"
