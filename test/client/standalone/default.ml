(* A client program in a page that no Eliom server sent, without JS
   variables: standalone mode, with default values. *)

let () = Show.mode (); Show.page ()

(* Session info and Eliom nodes are usable before the load event, which
   stub.js never fires. *)
let () =
  Show.session ();
  Printf.printf "base: %s\n" (Eliom.Process.get_base_url ());
  let elt = Eliom.Content.Html.D.div [] in
  Printf.printf "node before load: %s\n"
    (Js_of_ocaml.Js.to_string (Eliom.Content.Html.To_dom.of_div elt)##.tagName)
