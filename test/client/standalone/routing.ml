(* The client finds the service of a URL, and changes the URL of the page if
   the browser allows it: on an HTTP page, not on a local file. *)

open Js_of_ocaml
module Service = Eliom.Standalone.Service

let main =
  Service.create ~path:(Eliom.Service.Path [""])
    ~meth:(Eliom.Service.Get Eliom.Parameter.unit) ()

let item =
  Service.create
    ~path:(Eliom.Service.Path ["shop"; "item"])
    ~meth:(Eliom.Service.Get (Eliom.Parameter.int "id"))
    ()

let wiki =
  Service.create ~path:(Eliom.Service.Path ["wiki"])
    ~meth:
      (Eliom.Service.Get
         (Eliom.Parameter.suffix (Eliom.Parameter.all_suffix "page"))
      )
    ()

let tag =
  Service.create ~path:(Eliom.Service.Path ["tag"])
    ~meth:
      (Eliom.Service.Get (Eliom.Parameter.suffix (Eliom.Parameter.string "name"))
      )
    ()

let dir =
  Service.create
    ~path:(Eliom.Service.Path ["dir"; ""])
    ~meth:(Eliom.Service.Get Eliom.Parameter.unit) ()

let text = Eliom.Parameter.string "text"

let pathless =
  Service.create ~name:"pathless" ~path:Eliom.Service.No_path
    ~meth:(Eliom.Service.Get text) ()

let named =
  Service.create_attached_get ~name:"named" ~fallback:main ~get_params:text ()

let unnamed = Service.create_attached_get ~fallback:main ~get_params:text ()

let register service name =
  Eliom.Registration.Unit.register ~service (fun param () ->
      Printf.printf "  -> %s\n%!" (name param);
      Lwt.return_unit
  )

let () =
  register main (fun () -> "replaced by the next one");
  register main (fun () -> "main");
  register item (Printf.sprintf "item %d");
  register wiki (fun l -> "wiki " ^ String.concat ", " l);
  register tag (fun s -> "tag " ^ s);
  register dir (fun () -> "dir");
  register pathless (fun s -> "pathless " ^ s);
  register named (fun s -> "named " ^ s);
  register unnamed (fun s -> "unnamed " ^ s)

(* The URL of the page once a relative link is followed *)
let resolve uri =
  let page = Js.to_string Dom_html.window##.location##.href in
  let url = Js.Unsafe.global##._URL in
  Js.to_string (new%js url (Js.string uri) (Js.string page))##.href

let follow name uri =
  Printf.printf "%s\n%!" name;
  Lwt.async (fun () ->
      Lwt.catch
        (fun () -> Eliom.Client.change_page_uri (resolve uri))
        (function
          | Failure _ ->
              print_endline "  -> no service";
              Lwt.return_unit
          | exn -> Lwt.reraise exn
          )
  )

let () =
  let uri = Eliom.Eliom_uri.make_string_uri in
  follow "main" (uri ~service:main ());
  follow "item" (uri ~service:item 1);
  follow "wiki" (uri ~service:wiki ["a b"; "é"; "e?f#g"; "50%+1"]);
  follow "slash in a segment" (uri ~service:tag "c/d");
  Printf.printf "  pathless service: %s\n"
    (Eliom.Eliom_uri.make_string_uri ~absolute:true ~service:pathless "x");
  follow "pathless" (uri ~service:pathless "x&y");
  follow "named attached" (uri ~service:named "x&y");
  follow "unnamed attached" (uri ~service:unnamed "x&y");
  follow "directory" (uri ~service:dir ());
  follow "directory without slash" "dir";
  follow "suffix service without slash" "wiki";
  follow "unknown" "nowhere";
  follow "host with an underscore" "http://my_app/shop/item?id=3"

let () = Eliom.Client.change_url ~service:item 2
