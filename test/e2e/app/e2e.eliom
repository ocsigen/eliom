(* The application of the browser tests *)

[%%shared.start]

open Eliom.Content.Html.F

module App = Eliom.Registration.App (struct
    let application_name = "e2e"
    let global_data_path = None
  end)

[%%server.start]

let get path =
  Eliom.Service.create ~path:(Eliom.Service.Path path)
    ~meth:(Eliom.Service.Get Eliom.Parameter.unit)
    ()

let main = get []
let two = get ["two"]
let server_page = get ["server"]
let greeting = "sent by the server"

[%%client.start]

(* An injection, read when the module is loaded *)
let greeting = ~%greeting

let fill id text =
  Js_of_ocaml.(
    Js.Opt.iter
      (Dom_html.document##getElementById (Js.string id))
      (fun e -> e##.textContent := Js.some (Js.string text)))

let () = Eliom.Client.onload (fun () -> fill "injection" greeting)

(* Tells the tests that the client program has handled the loaded page, and
   which one it is: js_of_ocaml or wasm_of_ocaml *)
let () =
  Eliom.Client.onload (fun () ->
    let backend =
      match Sys.backend_type with
      | Other name -> name
      | Native -> "native"
      | Bytecode -> "bytecode"
    in
    Js_of_ocaml.Js.Unsafe.set Js_of_ocaml.Js.Unsafe.global "e2eBackend"
      (Js_of_ocaml.Js.string backend);
    Js_of_ocaml.Js.Unsafe.set Js_of_ocaml.Js.Unsafe.global "e2eReady"
      Js_of_ocaml.Js._true)

[%%server.start]

let links () =
  p
    [ a ~a:[a_id "to-main"] ~service:main [txt "main"] ()
    ; a ~a:[a_id "to-two"] ~service:two [txt "two"] ()
    ; a ~a:[a_id "to-server"] ~service:server_page [txt "server"] () ]

let page name content =
  Lwt.return
    (html
       (head (title (txt name)) [])
       (body (h1 ~a:[a_id "title"] [txt name] :: links () :: content)))

(* The main page: a client value runs at load, and a button changes a D
   node *)
let main_page () =
  let counter = Eliom.Content.Html.D.span [txt "0"] in
  let increment =
    button
      ~a:
        [ a_id "increment"
        ; a_onclick
            [%client
              let n = ref 0 in
              fun _ ->
                incr n;
                Eliom.Content.Html.Manip.replaceChildren ~%counter
                  [txt (string_of_int !n)]] ]
      [txt "+"]
  in
  let _ : unit Eliom.Client_value.t =
    [%client Eliom.Client.onload (fun () -> fill "onload" "ran at load")]
  in
  page "main"
    [ p ~a:[a_id "injection"] []
    ; p ~a:[a_id "onload"] []
    ; p [span ~a:[a_id "counter"] [counter]; increment] ]

let () = App.register ~service:main (fun () () -> main_page ())

(* A second page of the application, with its own code run at load *)
let () =
  App.register ~service:two (fun () () ->
    let _ : unit Eliom.Client_value.t =
      [%client Eliom.Client.onload (fun () -> fill "two-onload" "ran at load")]
    in
    page "two" [p ~a:[a_id "two-onload"] []])

(* A page outside the application *)
let () =
  Eliom.Registration.Html.register ~service:server_page (fun () () ->
    page "server" [])

(* Forms, submitted through XHR or natively (~xhr:false). Each one is sent
   to an echo page that shows what the server received. *)

[%%shared.start]

module P = Eliom.Parameter

let show (t, (buttons, names)) =
  Printf.sprintf "t=%s b=[%s] n=[%s]" t
    (String.concat "," buttons)
    (String.concat "," names)

let show_image (t, img) =
  Printf.sprintf "t=%s img=%s" t
    (match img with
    | None -> "none"
    | Some {P.abscissa; ordinate} -> Printf.sprintf "%d,%d" abscissa ordinate)

[%%server.start]

let fields = P.(string "t" ** set string "b" ** set string "n")
let image_fields = P.(string "t" ** opt (coordinates "img"))

let echo_get_service name =
  Eliom.Service.create ~path:(Eliom.Service.Path [name])
    ~meth:(Eliom.Service.Get fields) ()

let echo_image_get_service name =
  Eliom.Service.create ~path:(Eliom.Service.Path [name])
    ~meth:(Eliom.Service.Get image_fields) ()

let echo_post_service name =
  Eliom.Service.create ~path:(Eliom.Service.Path [name])
    ~meth:(Eliom.Service.Post (P.unit, fields))
    ()

let echo_image_post_service name =
  Eliom.Service.create ~path:(Eliom.Service.Path [name])
    ~meth:(Eliom.Service.Post (P.unit, image_fields))
    ()

let echo_get = echo_get_service "echo"
let echo_image_get = echo_image_get_service "echo_image"
let echo_post = echo_post_service "echo_post"
let echo_image_post = echo_image_post_service "echo_image_post"

(* The same ones, which the client program implements *)
let client_echo_get = echo_get_service "client_echo"
let client_echo_image_get = echo_image_get_service "client_echo_image"
let client_echo_post = echo_post_service "client_echo_post"
let client_echo_image_post = echo_image_post_service "client_echo_image_post"

(* The target of a button with formaction, distinct from the action of the
   forms *)
let elsewhere =
  Eliom.Service.create ~path:(Eliom.Service.Path ["elsewhere"])
    ~meth:(Eliom.Service.Get fields) ()

let echo received = page "echo" [pre ~a:[a_id "received"] [txt received]]

let () =
  App.register ~service:echo_get (fun fields () -> echo (show fields));
  App.register ~service:echo_image_get (fun fields () ->
    echo (show_image fields));
  App.register ~service:echo_post (fun () fields -> echo (show fields));
  App.register ~service:echo_image_post (fun () fields ->
    echo (show_image fields));
  App.register ~service:elsewhere (fun fields () -> echo (show fields))

(* Not used by the tests, as the client program answers *)
let () =
  let echo _ = echo "sent to the server" in
  App.register ~service:client_echo_get (fun fields () -> echo fields);
  App.register ~service:client_echo_image_get (fun fields () -> echo fields);
  App.register ~service:client_echo_post (fun () fields -> echo fields);
  App.register ~service:client_echo_image_post (fun () fields -> echo fields)

[%%shared.start]

(* A text field, a named button that does not submit (decoy), the submit
   buttons A, B, C (an input) and D (whose label is a span), a named input of
   type button, and a button that sends the form to /elsewhere with GET *)
let main_fields (t, (b, n)) =
  [ Form.input ~a:[a_id "t"] ~input_type:`Text ~name:t ~value:"hello" Form.string
  ; Form.button
      ~a:[a_id "decoy"]
      ~button_type:`Button ~name:b ~value:"decoy" Form.string
      [txt "decoy"]
  ; Form.button
      ~a:[a_id "a"]
      ~button_type:`Submit ~name:b ~value:"a" Form.string
      [txt "A"]
  ; Form.button
      ~a:[a_id "b"]
      ~button_type:`Submit ~name:b ~value:"b" Form.string
      [txt "B"]
  ; Form.input ~a:[a_id "c"] ~input_type:`Submit ~name:b ~value:"c" Form.string
  ; Form.button
      ~a:[a_id "d"]
      ~button_type:`Submit ~name:b ~value:"d" Form.string
      [span ~a:[a_id "d-label"] [txt "D"]]
  ; Form.input ~a:[a_id "n"] ~input_type:`Button ~name:n ~value:"x" Form.string
  ; Form.button
      ~a:
        [ a_id "elsewhere"
        ; a_formaction (Eliom.Content.Xml.uri_of_string "/elsewhere")
        ; a_formmethod `Get ]
      ~button_type:`Submit ~name:b ~value:"e" Form.string
      [txt "elsewhere"] ]

(* A 1x1 image, shown at 20x20 pixels *)
let pixel =
  Eliom.Content.Xml.uri_of_string
    "data:image/gif;base64,R0lGODlhAQABAIAAAAAAAP///yH5BAEAAAAALAAAAAABAAEAAAICRAEAOw=="

let image_form_fields (t, img) =
  [ Form.input
      ~a:[a_id "it"]
      ~input_type:`Text ~name:t ~value:"image" Form.string
  ; Form.image_input
      ~a:[a_id "img"; a_style "width: 20px; height: 20px"]
      ~name:img ~src:pixel () ]

let get_forms ~xhr service image_service =
  [ Form.get_form ~xhr ~a:[a_id "main-form"] ~service main_fields
    ; Form.get_form ~xhr
        ~a:[a_id "image-form"]
        ~service:image_service image_form_fields ]

let post_forms ~xhr service image_service =
  [ Form.post_form ~xhr ~a:[a_id "main-form"] ~service main_fields ()
    ; Form.post_form ~xhr
        ~a:[a_id "image-form"]
        ~service:image_service image_form_fields () ]

[%%server.start]

let () =
  let register path forms =
    App.register ~service:(get path) (fun () () -> page "forms" (forms ()))
  in
  register ["forms"; "get"] (fun () ->
    get_forms ~xhr:true echo_get echo_image_get);
  register ["forms"; "post"] (fun () ->
    post_forms ~xhr:true echo_post echo_image_post);
  register ["native"; "get"] (fun () ->
    get_forms ~xhr:false echo_get echo_image_get);
  register ["native"; "post"] (fun () ->
    post_forms ~xhr:false echo_post echo_image_post)

(* The client program implements these pages too. The server gives the first
   one, whose link displays the one of the client, with the forms. *)
let client_get_forms = get ["client-forms"; "get"]
let client_post_forms = get ["client-forms"; "post"]

let () =
  let register service =
    App.register ~service (fun () () ->
      page "forms" [p [a ~a:[a_id "generate"] ~service [txt "generate"] ()]])
  in
  register client_get_forms; register client_post_forms

[%%client.start]

let client_echo_get = ~%client_echo_get
let client_echo_image_get = ~%client_echo_image_get
let client_echo_post = ~%client_echo_post
let client_echo_image_post = ~%client_echo_image_post

let () =
  let page content =
    Lwt.return (html (head (title (txt "client")) []) (body content))
  in
  let echo received = page [pre ~a:[a_id "received"] [txt received]] in
  App.register ~service:~%client_get_forms (fun () () ->
    page (get_forms ~xhr:true client_echo_get client_echo_image_get));
  App.register ~service:~%client_post_forms (fun () () ->
    page (post_forms ~xhr:true client_echo_post client_echo_image_post));
  App.register ~service:client_echo_get (fun fields () -> echo (show fields));
  App.register ~service:client_echo_image_get (fun fields () ->
    echo (show_image fields));
  App.register ~service:client_echo_post (fun () fields ->
    echo (show fields));
  App.register ~service:client_echo_image_post (fun () fields ->
    echo (show_image fields))

[%%server.start]

(* Client and server: server functions, a bus, React events and signals of the
   server, and state of the client process (tab) and of the session *)

let double =
  Eliom.Client.server_function [%json: int] (fun n -> Lwt.return (2 * n))

let fail =
  Eliom.Client.server_function [%json: unit] (fun () : unit Lwt.t ->
    failwith "on purpose")

(* A server function that returns a client value *)
let client_value =
  Eliom.Client.server_function [%json: unit] (fun () ->
    Lwt.return [%client ("made by a client value" : string)])

let bus = Eliom.Bus.create [%json: string]
let counter, set_counter = React.S.create 0
let counter_down = Eliom.Eliom_react.S.Down.of_react counter

let increment =
  Eliom.Client.server_function [%json: unit] (fun () ->
    set_counter (React.S.value counter + 1);
    Lwt.return_unit)

let up = Eliom.Eliom_react.Up.create (Eliom.Parameter.ocaml "v" [%json: string])
let last_up = ref ""

let () =
  Lwt_react.E.keep
    (React.E.map (fun v -> last_up := v) (Eliom.Eliom_react.Up.to_react up))

let tab_count =
  Eliom.Reference.Volatile.eref ~scope:Eliom.Common.default_process_scope 0

let session_count =
  Eliom.Reference.Volatile.eref ~scope:Eliom.Common.default_session_scope 0

let count =
  Eliom.Client.server_function [%json: unit] (fun () ->
    let incr r = Eliom.Reference.Volatile.(set r (get r + 1)) in
    incr tab_count;
    incr session_count;
    Lwt.return
      ( Eliom.Reference.Volatile.get tab_count
      , Eliom.Reference.Volatile.get session_count ))

(* An action of the server, called by the client *)
let server_action =
  Eliom.Service.create ~path:Eliom.Service.No_path
    ~meth:(Eliom.Service.Post (Eliom.Parameter.unit, Eliom.Parameter.unit))
    ()

let () =
  Eliom.Registration.Action.register ~options:`NoReload ~service:server_action
    (fun () () -> Lwt.return_unit)

(* Services with raw data in the body of the request, called by the client *)
let put_item =
  Eliom.Service.create ~path:(Eliom.Service.Path ["item"])
    ~meth:(Eliom.Service.Put (Eliom.Parameter.int "id"))
    ()

let delete_item =
  Eliom.Service.create ~path:(Eliom.Service.Path ["item"])
    ~meth:(Eliom.Service.Delete (Eliom.Parameter.int "id"))
    ()

let show_item meth id (content_type, body) =
  let content_type =
    match content_type with
    | Some ((typ, subtype), _) -> typ ^ "/" ^ subtype
    | None -> "no type"
  in
  Lwt.map
    (fun body ->
       ( Printf.sprintf "%s %d, %s: %s" meth id content_type body
       , "text/plain" ))
    (Cohttp_lwt.Body.to_string body)

let () =
  Eliom.Registration.String.register ~service:put_item (show_item "PUT");
  Eliom.Registration.String.register ~service:delete_item (show_item "DELETE")

(* Another server, whose name Js_of_ocaml does not parse. The test answers. *)
let other_host =
  Eliom.Service.extern ~prefix:"http://other_host" ~path:["api"]
    ~meth:(Eliom.Service.Get Eliom.Parameter.unit) ()

let client_server = get ["client-server"]

let () =
  App.register ~service:client_server (fun () () ->
    let _ : unit Eliom.Client_value.t =
      [%client
        Eliom.Client.onload (fun () ->
          Lwt.async (fun () ->
            Lwt_stream.iter (fill "bus") (Eliom.Bus.stream ~%bus)))]
    in
    let action id label (f : (unit -> string Lwt.t) Eliom.Client_value.t) =
      button
        ~a:
          [ a_id id
          ; a_onclick
              [%client
                fun _ ->
                  Lwt.async (fun () ->
                    let open Lwt.Syntax in
                    let* text =
                      Lwt.catch ~%f (function
                        | Eliom.Client_value.Exception_on_server _ ->
                            Lwt.return "exception on the server"
                        | e -> Lwt.return (Printexc.to_string e))
                    in
                    fill (~%id ^ "-result") text;
                    Lwt.return_unit)] ]
        [txt label]
    in
    let result id = span ~a:[a_id (id ^ "-result")] [] in
    let actions =
      [ "double", [%client fun () -> Lwt.map string_of_int (~%double 21)]
      ; ( "fail"
        , [%client fun () -> Lwt.map (fun () -> "no exception") (~%fail ())] )
      ; "client-value", [%client fun () -> ~%client_value ()]
      ; ( "increment"
        , [%client fun () -> Lwt.map (fun () -> "sent") (~%increment ())] )
      ; "up", [%client fun () -> Lwt.map (fun () -> "sent") (~%up "sent up")]
      ; ( "bus-write"
        , [%client
            fun () ->
              Lwt.map (fun () -> "sent") (Eliom.Bus.write ~%bus "on the bus")] )
      ; ( "action"
        , [%client
            fun () ->
              Lwt.map
                (fun _ -> "done")
                (Eliom.Client.call_service ~service:~%server_action () ())] )
      ; ( "put"
        , [%client
            fun () ->
              Eliom.Client.call_service ~service:~%put_item 1
                (Some ("application/json", {|{"name":"café"}|}))] )
      ; ( "delete"
        , [%client
            fun () ->
              Eliom.Client.call_service ~service:~%delete_item 2 None] )
      ; ( "other-host"
        , [%client
            fun () -> Eliom.Client.call_service ~service:~%other_host () ()] )
      ; ( "count"
        , [%client
            fun () ->
              Lwt.map
                (fun (tab, session) ->
                   Printf.sprintf "tab %d, session %d" tab session)
                (~%count ())] ) ]
    in
    page "client-server"
      (p ~a:[a_id "last-up"] [txt !last_up]
      :: p
           [ txt "counter: "
           ; span
               ~a:[a_id "counter-down"]
               [ Eliom.Content.Html.C.node
                   [%client
                     Eliom.Content.Html.R.txt
                       (React.S.map string_of_int ~%counter_down)] ] ]
      :: p [txt "bus: "; span ~a:[a_id "bus"] []]
      :: List.map
           (fun (id, f) -> p [action id id f; txt " "; result id])
           actions))

(* Raw HTML (Unsafe.data) gives the same nodes whether the server or the
   client builds the page *)

[%%shared.start]

(* Raw HTML in a paragraph, with several nodes, as a D node, in a table, in
   SVG, in a script, where it stays text, and with a script, which runs *)
let raw_html () =
  [ p [Unsafe.data "<b>bold</b>"]
  ; p [Unsafe.data "a <i>b</i> c"]
  ; p [Eliom.Content.Html.D.Unsafe.data "<b>d</b>"]
  ; tablex [tbody [Unsafe.data "<tr><td>cell</td></tr>"]]
  ; svg [Eliom.Content.Svg.F.Unsafe.data "<circle r=\"1\"></circle>"]
  ; script (Unsafe.data "/* <b>not an element</b> */")
  ; p
      [ Unsafe.data
          "<script>window.e2eRawScripts = (window.e2eRawScripts || 0) + 1</script>"
      ] ]

[%%server.start]

let () =
  App.register ~service:(get ["raw-html"]) (fun () () ->
    let open Eliom.Content.Html in
    let client_raw = D.div ~a:[a_id "client-raw"] []
    and client_top = D.p ~a:[a_id "client-top"] []
    and client_rows = D.tbody []
    and client_injected = D.div ~a:[a_id "client-injected"] []
    and client_d = D.p ~a:[a_id "client-d"] []
    and client_react = D.p ~a:[a_id "client-react"] [] in
    (* A node of the server, rebuilt by the client *)
    let injected = p [Unsafe.data "<b>injected</b>"] in
    let build =
      button
        ~a:
          [ a_id "build"
          ; a_onclick
              [%client
                fun _ ->
                  let open Eliom.Content.Html in
                  Manip.appendChildren ~%client_raw (raw_html ());
                  (* Raw HTML without a parent element *)
                  Manip.appendChild ~%client_top
                    (F.Unsafe.data "<b>top</b> <i>two</i>");
                  Manip.appendChild ~%client_rows
                    (F.Unsafe.data "<tr><td>row</td></tr>");
                  Manip.appendChild ~%client_injected ~%injected;
                  (* A D node of raw HTML is the element it gives, which Manip
                     removes *)
                  let d = D.Unsafe.data "<b>removed</b>" in
                  Manip.appendChild ~%client_d d;
                  Manip.removeSelf d;
                  (* Raw HTML as a reactive node *)
                  let s, set = React.S.create "<b>0</b>" in
                  Manip.appendChild ~%client_react
                    (R.node (React.S.map F.Unsafe.data s));
                  set "<b>1</b>"] ]
        [txt "build"]
    in
    page "raw-html"
      [ div ~a:[a_id "server-raw"] (raw_html ())
      ; build
      ; client_raw
      ; client_top
      ; tablex ~a:[a_id "client-table"] [client_rows]
      ; client_injected
      ; client_d
      ; client_react ])

(* History. Two entries with the same URL: a page and the result of a form *)

let same = get ["same"]

let same_post =
  Eliom.Service.create_attached_post ~fallback:same
    ~post_params:(P.string "text") ()

let same_page content =
  let _ : unit Eliom.Client_value.t =
    [%client
      Eliom.Client.onload (fun () ->
        Eliom.Client.Page_status.oninactive (fun () ->
          fill "left" ("left " ^ ~%content)))]
  in
  page content
    [ Form.post_form ~service:same_post
        (fun text ->
          [ Form.input
              ~a:[a_id "submit"]
              ~input_type:`Submit ~name:text ~value:"result" Form.string ])
        ()
    ; Eliom.Content.Html.D.p ~a:[a_id "left"] [] ]

let () =
  App.register ~service:same (fun () () -> same_page "form");
  App.register ~service:same_post (fun () text -> same_page text)

(* Pages that the end of the activity of the previous page, or their own load,
   could disturb *)

let steps = get ["steps"]
let broken = get ["broken"]
let kept = get ["kept"]
let styled = get ["styled"]
let last = get ["last"]
let leaving = get ["leaving"]

let () =
  App.register ~service:steps (fun () () ->
    (* As a drawer or a popup, which restore the position of their page *)
    let _ : unit Eliom.Client_value.t =
      [%client
        Eliom.Client.onload (fun () ->
          Eliom.Client.Page_status.oninactive (fun () ->
            Js_of_ocaml.Dom_html.window##scrollTo
              (Js_of_ocaml.Js.float 0.)
              (Js_of_ocaml.Js.float 0.)))]
    in
    page "steps"
      [ p
          [ a ~a:[a_id "to-broken"] ~service:broken [txt "broken"] ()
          ; a ~a:[a_id "to-kept"] ~service:kept [txt "kept"] ()
          ; a ~a:[a_id "to-styled"] ~service:styled [txt "styled"] ()
          ; a ~a:[a_id "to-last"] ~service:last [txt "last"] ()
          ; a ~a:[a_id "to-leaving"] ~service:leaving [txt "leaving"] ()
          ; a
              ~a:[a_id "to-bottom"]
              ~service:kept ~fragment:"bottom" [txt "bottom"] () ] ]);
  App.register ~service:broken (fun () () ->
    let _ : unit Eliom.Client_value.t =
      [%client
        Eliom.Client.onload (fun () ->
          Eliom.Client.Page_status.oninactive (fun () ->
            failwith "on purpose, when leaving");
          failwith "on purpose")]
    in
    page "broken" []);
  App.register ~service:kept (fun () () ->
    let _ : unit Eliom.Client_value.t =
      [%client Eliom.Client.onload Eliom.Client.push_history_dom]
    in
    page "kept"
      [ p [a ~a:[a_id "to-styled"] ~service:styled [txt "styled"] ()]
      ; div ~a:[a_style "height: 3000px"] []
      ; p ~a:[a_id "bottom"] [txt "bottom"] ]);
  App.register ~service:last (fun () () ->
    (* As a discussion, which displays its last message *)
    let _ : unit Eliom.Client_value.t =
      [%client
        Eliom.Client.Page_status.onactive (fun () ->
          Js_of_ocaml.Dom_html.window##scrollTo
            (Js_of_ocaml.Js.float 0.)
            (Js_of_ocaml.Js.float 700.))]
    in
    page "last" [div ~a:[a_style "height: 3000px"] []]);
  App.register ~service:styled (fun () () ->
    Lwt.return
      (html
         (head
            (title (txt "styled"))
            [ css_link
                ~uri:(Eliom.Content.Xml.uri_of_string "/slow.css")
                () ])
         (body [h1 ~a:[a_id "title"] [txt "styled"]; links ()])))

(* Services generated by the client program: a page (a), whose form displays
   its result on the URL of another one (b), a page that takes time, scrolls
   when it is left and sets its URL when it is generated again (slow),
   pages that redirect once they have been displayed: to b (once), and to the
   slow one (moved), a page that then fails (failing), and a page
   that changes its URL after a while (later) *)

let client_a = get ["client"; "a"]
let client_b = get ["client"; "b"]
let client_once = get ["client"; "once"]
let client_slow = get ["client"; "slow"]
let client_moved = get ["client"; "moved"]
let client_failing = get ["client"; "failing"]
let client_later = get ["client"; "later"]

let client_save =
  Eliom.Service.create_attached_post ~fallback:client_b
    ~post_params:(Eliom.Parameter.string "text") ()

let client_action =
  Eliom.Service.create ~path:Eliom.Service.No_path
    ~meth:(Eliom.Service.Post (P.unit, P.unit))
    ()

[%%client.start]

let client_a = ~%client_a
let client_b = ~%client_b
let client_once = ~%client_once
let client_slow = ~%client_slow
let client_moved = ~%client_moved
let client_failing = ~%client_failing
let client_later = ~%client_later
let client_save = ~%client_save
let client_action = ~%client_action
let left = ref false

[%%shared.start]

let client_page name =
  let button id (f : (unit -> unit) Eliom.Client_value.t) =
    button ~a:[a_id id; a_onclick [%client fun _ -> ~%f ()]] [txt id]
  in
  let replace id service =
    button id
      [%client
        fun () ->
          Lwt.async (fun () ->
            Eliom.Client.change_page ~replace:true ~service:~%service () ())]
  in
  Lwt.return
    (html
       (head (title (txt name)) [])
       (body
          [ h1 ~a:[a_id "title"] [txt name]
          ; p
              [ a ~a:[a_id "to-a"] ~service:client_a [txt "a"] ()
              ; a ~a:[a_id "to-b"] ~service:client_b [txt "b"] ()
              ; a ~a:[a_id "to-once"] ~service:client_once [txt "once"] ()
              ; a ~a:[a_id "to-slow"] ~service:client_slow [txt "slow"] ()
              ; a ~a:[a_id "to-moved"] ~service:client_moved [txt "moved"] ()
              ; a ~a:[a_id "to-failing"] ~service:client_failing [txt "failing"] ()
              ; a ~a:[a_id "to-later"] ~service:client_later [txt "later"] ()
              ; replace "replace" client_b
              ; replace "replace-slow" client_slow
              ; replace "replace-failing" client_failing
              ; button "action"
                  [%client
                    fun () ->
                      Lwt.async (fun () ->
                        Eliom.Client.change_page ~service:~%client_action () ())]
              ; button "ask"
                  [%client
                    fun () -> Eliom.Client.onbeforeunload (fun () -> Some "Leave?")]
              ; button "fragment"
                  [%client
                    fun () ->
                      Lwt.async (fun () ->
                        Eliom.Client.change_page_uri
                          (Eliom.Eliom_uri.make_string_uri ~absolute:true
                             ~service:~%client_b ~fragment:"bottom" ()))] ]
          ; Form.post_form ~service:client_save
              (fun text ->
                [ Form.input ~input_type:`Text ~name:text ~value:"saved" Form.string
                ; Form.input
                    ~a:[a_id "submit"]
                    ~input_type:`Submit ~value:"save" Form.string ])
              ()
          ; div ~a:[a_style "height: 3000px"] []
          ; p ~a:[a_id "bottom"] [txt "bottom"] ]))

[%%server.start]

let () =
  App.register ~service:client_a (fun () () -> client_page "a");
  App.register ~service:client_b (fun () () -> client_page "b");
  App.register ~service:client_once (fun () () -> client_page "once");
  App.register ~service:client_slow (fun () () -> client_page "slow");
  App.register ~service:client_moved (fun () () -> client_page "moved");
  App.register ~service:client_failing (fun () () -> client_page "failing");
  App.register ~service:client_later (fun () () -> client_page "later");
  App.register ~service:client_save (fun () text -> client_page text);
  App.register ~service:leaving (fun () () ->
    (* The first time only, it displays another page *)
    let _ : unit Eliom.Client_value.t =
      [%client
        Eliom.Client.onload (fun () ->
          if not !left
          then (
            left := true;
            Lwt.async (fun () ->
              Eliom.Client.change_page ~service:~%client_a () ())))]
    in
    page "leaving" []);
  Eliom.Registration.Action.register ~service:client_action (fun () () ->
    Lwt.return_unit)

[%%client.start]

let () =
  App.register ~service:client_a (fun () () -> client_page "a");
  App.register ~service:client_b (fun () () -> client_page "b");
  App.register ~service:client_save (fun () text -> client_page text)

let () =
  let displayed = ref false in
  App.register ~service:client_slow (fun () () ->
    let open Lwt.Syntax in
    let* () = Js_of_ocaml_lwt.Lwt_js.sleep 0.5 in
    Eliom.Client.Page_status.oninactive (fun () ->
      Js_of_ocaml.Dom_html.window##scrollTo
        (Js_of_ocaml.Js.float 0.)
        (Js_of_ocaml.Js.float 0.));
    if !displayed
    then Eliom.Client.change_url ~replace:true ~service:client_slow ();
    displayed := true;
    client_page "slow")

(* Changes the URL after a while, as when it waits for an answer of the server *)
let () =
  App.register ~service:client_later (fun () () ->
    Lwt.async (fun () ->
      let open Lwt.Syntax in
      let* () = Js_of_ocaml_lwt.Lwt_js.sleep 1. in
      Eliom.Client.change_url ~replace:true ~service:client_b ();
      Lwt.return_unit);
    client_page "later")

(* The first time only, a page *)
let () =
  let register name service next =
    let displayed = ref false in
    Eliom.Registration.Any.register ~service (fun () () ->
      if !displayed
      then next ()
      else (
        displayed := true;
        let open Lwt.Syntax in
        let* page = client_page name in
        App.send page))
  and redirect target () =
    Eliom.Registration.appl_self_redirect Eliom.Registration.Redirection.send
      (Eliom.Registration.Redirection target)
  in
  register "once" client_once (redirect client_b);
  register "moved" client_moved (redirect client_slow);
  register "failing" client_failing (fun () -> failwith "on purpose")
