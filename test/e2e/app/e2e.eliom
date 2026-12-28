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

(* Range inputs have the same value whether the server or the client builds
   them, and whatever the order of their attributes *)

let%shared ranges () =
  let limits = [a_input_min (`Number 150); a_input_max (`Number 360)] in
  [ Form.input ~a:limits ~input_type:`Range ~value:200 Form.int
  ; Raw.input ~a:(a_value "200" :: a_input_type `Range :: limits) () ]

let () =
  App.register ~service:(get ["range"]) (fun () () ->
    page "range"
      [ p ~a:[a_id "server-ranges"] (ranges ())
      ; Eliom.Content.Html.C.node
          [%client p ~a:[a_id "client-ranges"] (ranges ())] ])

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

(* The same, but the initialisation of the client value fails *)
let failing_client_value =
  Eliom.Client.server_function [%json: unit] (fun () ->
    Lwt.return [%client (failwith "on purpose" : string)])

let node_with_onload f : Html_types.div elt =
  Eliom.Content.Html.D.div ~a:[a_onload f] []

(* The onload attribute of the node fails *)
let failing_node =
  Eliom.Client.server_function [%json: unit] (fun () ->
    Lwt.return (node_with_onload [%client fun _ -> failwith "on purpose"]))

(* A client value fails before the creation of the node, whose onload attribute
   must not run with the next answer *)
let failing_before_node =
  Eliom.Client.server_function [%json: unit] (fun () ->
    let node =
      node_with_onload
        [%client fun _ -> fill "title" "onload of a failed answer"]
    in
    let value : unit Eliom.Client_value.t = [%client failwith "on purpose"] in
    Lwt.return (node, value))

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

(* Another server, whose name Js_of_ocaml does not parse. The test answers in
   its place. *)
let other_host =
  Eliom.Service.extern ~prefix:"http://other_host" ~path:["api"]
    ~meth:(Eliom.Service.Get Eliom.Parameter.unit) ()

let client_server = get ["client-server"]
let listening = get ["listening"]

(* Its code runs at each change of the counter, even after the user has left it *)
let () =
  App.register ~service:listening (fun () () ->
    let _ : unit Eliom.Client_value.t =
      [%client
        let open Js_of_ocaml in
        let event =
          React.E.map
            (fun _ -> Eliom.Client.change_url ~replace:true ~service:~%two ())
            (React.S.changes ~%counter_down)
        in
        (* The listener keeps the event alive *)
        ignore
          (Dom_html.addEventListener Dom_html.window
             (Dom_html.Event.make "stop")
             (Dom_html.handler (fun _ -> React.E.stop event; Js._true))
             Js._false)]
    in
    page "listening" [])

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
      ; "failing-client-value", [%client fun () -> ~%failing_client_value ()]
      ; ( "failing-node"
        , [%client fun () -> Lwt.map (fun _ -> "node") (~%failing_node ())] )
      ; ( "failing-before-node"
        , [%client
            fun () -> Lwt.map (fun _ -> "node") (~%failing_before_node ())] )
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
                (~%count ())] )
      ; ( "ask"
        , [%client
            fun () ->
              Eliom.Client.onbeforeunload (fun () -> Some "Leave?");
              Lwt.return "will ask"] ) ]
    in
    page "client-server"
      (p [a ~a:[a_id "to-listening"] ~service:listening [txt "listening"] ()]
      :: p ~a:[a_id "last-up"] [txt !last_up]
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

(* Pages whose display could be disturbed by their own onload functions, or
   by the oninactive handlers of the previous page *)

let steps = get ["steps"]
let broken = get ["broken"]
let failing = get ["failing"]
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
          ; a ~a:[a_id "to-failing"] ~service:failing [txt "failing"] ()
          ; a ~a:[a_id "to-kept"] ~service:kept [txt "kept"] ()
          ; a ~a:[a_id "to-styled"] ~service:styled [txt "styled"] ()
          ; a ~a:[a_id "to-last"] ~service:last [txt "last"] ()
          ; a ~a:[a_id "to-leaving"] ~service:leaving [txt "leaving"] ()
          ; a
              ~a:[a_id "to-bottom"]
              ~service:kept ~fragment:"bottom" [txt "bottom"] ()
          ; a
              ~a:[a_id "to-encoded"]
              ~service:kept ~fragment:"fin de l'été + 1" [txt "encoded"] () ] ]);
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
      ; p ~a:[a_id "bottom"] [txt "bottom"]
      ; p ~a:[a_id "fin de l'été + 1"] [txt "encoded"] ]);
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

(* Pages with a template: a link between them only changes the content. The one
   of "bad" fails. *)

let template_a = get ["template"; "a"]
let template_b = get ["template"; "b"]
let template_bad = get ["template"; "bad"]

module Template =
  Eliom.Registration.Eliom_tmpl
    (App)
    (struct
      type t = string

      let name = "template"

      let make_page content =
        page "template"
          [ p
              [ a ~a:[a_id "to-template-b"] ~service:template_b [txt "b"] ()
              ; a ~a:[a_id "to-template-bad"] ~service:template_bad [txt "bad"] ()
              ]
          ; p ~a:[a_id "content"] [txt content] ]

      let update = function
        | "bad" ->
            let _ : unit Eliom.Client_value.t =
              [%client
                Eliom.Client.onload (fun () -> fill "title" "onload of bad")]
            in
            [%client (failwith "on purpose" : unit)]
        | content -> [%client fill "content" ~%content]
    end)

let () =
  Template.register ~service:template_a (fun () () -> Lwt.return "a");
  Template.register ~service:template_b (fun () () -> Lwt.return "b");
  Template.register ~service:template_bad (fun () () -> Lwt.return "bad")

(* Pages generated by the client program:
   - a and b: the form displays its result on the URL of b;
   - slow: takes 0.5 s, scrolls when it is left, and sets its URL when it is
     generated again (in a new entry of the history after a click on "push");
   - once: a page the first time, then a redirection to b;
   - moved: the same, to slow;
   - failing: a page the first time, then an error;
   - later: when it receives the event "answer", opens something and changes
     its URL;
   - keep: when it receives the event "answer", keeps its DOM;
   - waiting: displayed when it receives the event "answer";
   - detour: when it receives the event "answer", redirects to again;
   - acting: an action without page, done when it receives the event "answer".
     These three pages give a function to onload first;
   - forward: the same, but its handler displays b with change_page;
   - late: when it receives the event "answer", fails, and the server
     generates it. *)

let client_a = get ["client"; "a"]
let client_b = get ["client"; "b"]
let client_once = get ["client"; "once"]
let client_slow = get ["client"; "slow"]
let client_moved = get ["client"; "moved"]
let client_failing = get ["client"; "failing"]
let client_twice = get ["client"; "twice"]
let client_later = get ["client"; "later"]
let client_keep = get ["client"; "keep"]
let client_late = get ["client"; "late"]
let client_waiting = get ["client"; "waiting"]
let client_detour = get ["client"; "detour"]
let client_acting = get ["client"; "acting"]
let client_forward = get ["client"; "forward"]

(* A page of the server that asks to be displayed again after a while *)
let again = get ["again"]

let client_save =
  Eliom.Service.create_attached_post ~fallback:client_b
    ~post_params:(Eliom.Parameter.string "text") ()

(* Without client-side handler, on the path of b *)
let server_attached =
  Eliom.Service.create_attached_get ~fallback:client_b ~get_params:P.unit ()

let client_action =
  Eliom.Service.create ~path:Eliom.Service.No_path
    ~meth:(Eliom.Service.Post (P.unit, P.unit))
    ()

(* The same, handled by the client *)
let client_reload =
  Eliom.Service.create ~path:Eliom.Service.No_path
    ~meth:(Eliom.Service.Post (P.unit, P.unit))
    ()

[%%client.start]

let two = ~%two
let same = ~%same
let kept = ~%kept
let client_a = ~%client_a
let client_b = ~%client_b
let client_once = ~%client_once
let client_slow = ~%client_slow
let client_moved = ~%client_moved
let client_failing = ~%client_failing
let client_twice = ~%client_twice
let client_later = ~%client_later
let client_keep = ~%client_keep
let client_late = ~%client_late
let client_waiting = ~%client_waiting
let client_detour = ~%client_detour
let client_acting = ~%client_acting
let client_forward = ~%client_forward
let again = ~%again
let client_save = ~%client_save
let server_attached = ~%server_attached
let client_action = ~%client_action
let server_action = ~%server_action
let client_reload = ~%client_reload
let left = ref false
let push = ref false

let wait event =
  Js_of_ocaml_lwt.Lwt_js_events.make_event
    (Js_of_ocaml.Dom_html.Event.make event)
    Js_of_ocaml.Dom_html.window

(* The tests send this event, as if it were an answer of the server *)
let answer () = wait "answer"

let log message = Js_of_ocaml.(Console.console##log (Js.string message))

let work () =
  Eliom.Client.Page_status.oninactive (fun () -> log "left");
  Lwt.async (fun () ->
    let open Lwt.Syntax in
    let* _ = answer () in
    log "opened";
    Eliom.Client.Page_status.ondead (fun () -> log "closed");
    Eliom.Client.change_url ~replace:true ~service:client_b ();
    Lwt.return_unit);
  Eliom.Client.outside_page (fun () ->
    Lwt.async (fun () ->
      let open Lwt.Syntax in
      let* _ = wait "outside" in
      Eliom.Client.change_url ~replace:true ~service:client_b ();
      Lwt.return_unit))

(* This thread of the program belongs to no page *)
let () =
  Eliom.Client.onload (fun () ->
    Lwt.async (fun () ->
      let open Lwt.Syntax in
      let* _ = wait "program" in
      Eliom.Client.change_url ~replace:true ~service:client_b ();
      Lwt.return_unit))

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
  and uri id url =
    button id
      [%client
        fun () -> Lwt.async (fun () -> Eliom.Client.change_page_uri ~%url)]
  in
  let change_uri ~replace id service =
    button id
      [%client
        fun () ->
          Lwt.async (fun () ->
            Eliom.Client.change_page_uri ~replace:~%replace
              (Eliom.Eliom_uri.make_string_uri ~absolute:true ~service:~%service
                 ()))]
  in
  Lwt.return
    (html
       (head (title (txt name)) [])
       (body
          [ h1 ~a:[a_id "title"] [txt name]
          ; p
              [ a ~a:[a_id "to-a"] ~service:client_a [txt "a"] ()
              ; a ~a:[a_id "to-b"] ~service:client_b [txt "b"] ()
              ; a
                  ~a:[a_id "to-kept-nowhere"]
                  ~service:kept ~fragment:"nowhere" [txt "kept, nowhere"] ()
              ; a
                  ~a:[a_id "to-b-nowhere"]
                  ~service:client_b ~fragment:"nowhere" [txt "b, nowhere"] ()
              ; a ~a:[a_id "to-once"] ~service:client_once [txt "once"] ()
              ; a ~a:[a_id "to-slow"] ~service:client_slow [txt "slow"] ()
              ; a ~a:[a_id "to-moved"] ~service:client_moved [txt "moved"] ()
              ; a ~a:[a_id "to-failing"] ~service:client_failing [txt "failing"] ()
              ; a ~a:[a_id "to-twice"] ~service:client_twice [txt "twice"] ()
              ; a ~a:[a_id "to-later"] ~service:client_later [txt "later"] ()
              ; a ~a:[a_id "to-keep"] ~service:client_keep [txt "keep"] ()
              ; a ~a:[a_id "to-waiting"] ~service:client_waiting [txt "waiting"] ()
              ; a ~a:[a_id "to-detour"] ~service:client_detour [txt "detour"] ()
              ; a ~a:[a_id "to-acting"] ~service:client_acting [txt "acting"] ()
              ; a ~a:[a_id "to-again"] ~service:again [txt "again"] ()
              ; a ~a:[a_id "to-two"] ~service:two [txt "two"] ()
              ; replace "replace" client_b
              ; change_uri ~replace:true "replace-uri" two
              ; change_uri ~replace:true "replace-late" client_late
              ; change_uri ~replace:false "uri-two" two
              ; change_uri ~replace:false "uri-late" client_late
              ; replace "replace-slow" client_slow
              ; replace "replace-failing" client_failing
              ; replace "replace-forward" client_forward
              ; button "action"
                  [%client
                    fun () ->
                      Lwt.async (fun () ->
                        Eliom.Client.change_page ~service:~%client_action () ())]
              ; button "no-reload"
                  [%client
                    fun () ->
                      Lwt.async (fun () ->
                        let open Lwt.Syntax in
                        let+ () =
                          Eliom.Client.change_page ~service:~%server_action () ()
                        in
                        Js_of_ocaml.(
                          Console.console##log (Js.string "answered")))]
              ; button "change-two"
                  [%client
                    fun () ->
                      Lwt.async (fun () ->
                        let open Lwt.Syntax in
                        let+ () = Eliom.Client.change_page ~service:~%two () () in
                        Js_of_ocaml.(
                          Console.console##log (Js.string "answered")))]
              ; button "push-url"
                  [%client
                    fun () -> Eliom.Client.change_url ~service:~%client_b ()]
              ; button "on-change"
                  [%client
                    fun () ->
                      Eliom.Client.onchangepage (fun ev ->
                        let log message =
                          Js_of_ocaml.(
                            Console.console##log (Js.string message))
                        in
                        log "changed";
                        log
                          (Printf.sprintf
                             "origin_id: %d, target_id: %s, in_cache: %b"
                             ev.Eliom.Client.origin_id
                             (Option.fold ~none:"none" ~some:string_of_int
                                ev.target_id)
                             ev.in_cache);
                        Lwt.return_unit)]
              ; button "url-on-change"
                  [%client
                    fun () ->
                      Eliom.Client.onchangepage (fun _ ->
                        Eliom.Client.change_url ~replace:true ~service:~%client_a ();
                        Lwt.return_unit)]
              ; button "wait-on-change"
                  [%client
                    fun () ->
                      Eliom.Client.onchangepage (fun _ ->
                        Lwt.map (fun _ -> ()) (answer ()))]
              ; button "on-change-failing"
                  [%client
                    fun () ->
                      Eliom.Client.onchangepage (fun _ ->
                        Lwt.fail_with "on purpose")]
              ; button "add-entry"
                  [%client
                    fun () -> Eliom.Client.change_url ~service:~%client_b ()]
              ; uri "uri-attached"
                  (Eliom.Eliom_uri.make_string_uri ~absolute:true
                     ~service:server_attached ())
              ; button "reload"
                  [%client
                    fun () ->
                      Lwt.async (fun () ->
                        Eliom.Client.change_page ~service:~%client_reload () ())]
              ; uri "uri-failing"
                  (Eliom.Eliom_uri.make_string_uri ~absolute:true
                     ~service:client_failing ())
              ; uri "uri-same"
                  (Eliom.Eliom_uri.make_string_uri ~absolute:true
                     ~service:same ())
              ; button "push" [%client fun () -> push := true]
              ; button "keep-dom" [%client Eliom.Client.push_history_dom]
              ; button "no-dom"
                  [%client
                    fun () ->
                      Eliom.Client.set_max_dist_history_doms (Some 0);
                      Eliom.Client.push_history_dom ()]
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

let later_page () =
  let _ : unit Eliom.Client_value.t = [%client work ()] in
  client_page "later"

[%%server.start]

let () =
  App.register ~service:again (fun () () ->
    let _ : unit Eliom.Client_value.t =
      [%client
        Lwt.async (fun () ->
          let open Lwt.Syntax in
          let* _ = answer () in
          Eliom.Client.change_page_uri
            (Eliom.Eliom_uri.make_string_uri ~absolute:true ~service:~%again
               ~fragment:"title" ()))]
    in
    page "again" []);
  (* The initialisation of its last client value fails *)
  App.register ~service:failing (fun () () ->
    let result = Eliom.Content.Html.D.p ~a:[a_id "double"] [] in
    let _ : unit Eliom.Client_value.t =
      [%client
        (* Must not run, not even with the next page *)
        Eliom.Client.onload (fun () -> fill "title" "onload of failing");
        Lwt.async (fun () ->
          Lwt_stream.iter (fill "bus") (Eliom.Bus.stream ~%bus));
        Lwt.async (fun () ->
          let open Lwt.Syntax in
          let* _ = wait "call" in
          let* n = ~%double 21 in
          (* Its first use of the node *)
          Eliom.Content.Html.Manip.replaceChildren ~%result
            [txt (string_of_int n)];
          Lwt.return_unit);
        Lwt.async (fun () ->
          let open Lwt.Syntax in
          let* _ = answer () in
          Eliom.Client.change_page ~service:~%two () ())]
    in
    let _ : unit Eliom.Client_value.t = [%client failwith "on purpose"] in
    page "failing" [p ~a:[a_id "bus"] []; result]);
  App.register ~service:client_a (fun () () -> client_page "a");
  App.register ~service:client_b (fun () () -> client_page "b");
  App.register ~service:client_once (fun () () -> client_page "once");
  App.register ~service:client_slow (fun () () -> client_page "slow");
  App.register ~service:client_moved (fun () () -> client_page "moved");
  App.register ~service:client_failing (fun () () -> client_page "failing");
  App.register ~service:client_twice (fun () () -> client_page "twice");
  App.register ~service:client_later (fun () () -> later_page ());
  App.register ~service:client_keep (fun () () -> client_page "keep");
  App.register ~service:client_late (fun () () -> client_page "late");
  App.register ~service:client_waiting (fun () () -> client_page "waiting");
  App.register ~service:client_detour (fun () () -> client_page "detour");
  App.register ~service:client_acting (fun () () -> client_page "acting");
  App.register ~service:client_forward (fun () () -> client_page "forward");
  App.register ~service:client_save (fun () text -> client_page text);
  App.register ~service:server_attached (fun () () -> client_page "attached");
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
    Lwt.return_unit);
  Eliom.Registration.Action.register ~service:client_reload (fun () () ->
    Lwt.return_unit)

[%%client.start]

let () =
  Eliom.Registration.Action.register ~service:client_reload (fun () () ->
    Lwt.return_unit)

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
    then Eliom.Client.change_url ~replace:(not !push) ~service:client_slow ();
    displayed := true;
    client_page "slow")

let () = App.register ~service:client_later (fun () () -> later_page ())

let () =
  App.register ~service:client_keep (fun () () ->
    Lwt.async (fun () ->
      let open Lwt.Syntax in
      let* _ = answer () in
      Eliom.Client.push_history_dom ();
      Lwt.return_unit);
    client_page "keep")

let () =
  App.register ~service:client_waiting (fun () () ->
    Eliom.Client.onload (fun () -> log "loaded");
    let open Lwt.Syntax in
    let* _ = answer () in
    client_page "waiting")

let () =
  Eliom.Registration.Unit.register ~service:client_acting (fun () () ->
    Eliom.Client.onload (fun () -> log "loaded");
    Lwt.map (fun _ -> ()) (answer ()))

let () =
  Eliom.Registration.Unit.register ~service:client_forward (fun () () ->
    Eliom.Client.onload (fun () -> log "loaded");
    Eliom.Client.change_page ~service:client_b () ())

(* Fails after a while: the server generates the page *)
let () =
  App.register ~service:client_late (fun () () ->
    Eliom.Client.onload (fun () -> log "loaded");
    let open Lwt.Syntax in
    let* _ = answer () in
    failwith "on purpose")

(* Displays another page, then itself *)
let twice_page () =
  let open Lwt.Syntax in
  let log message () =
    Js_of_ocaml.(Console.console##log (Js.string message))
  in
  Eliom.Client.Page_status.oninactive (log "left");
  Eliom.Client.Page_status.ondead (log "dead");
  let* () = Eliom.Client.change_page ~replace:true ~service:client_b () () in
  let* page = client_page "twice" in
  App.send page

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
  register "failing" client_failing (fun () -> failwith "on purpose");
  register "twice" client_twice twice_page;
  Eliom.Registration.Any.register ~service:client_detour (fun () () ->
    Eliom.Client.onload (fun () -> log "loaded");
    let open Lwt.Syntax in
    let* _ = answer () in
    redirect again ())

(* Pages whose handlers use their nodes *)

[%%server.start]

let watched =
  Eliom.Service.create
    ~path:(Eliom.Service.Path ["watched"])
    ~meth:(Eliom.Service.Get (Eliom.Parameter.int "n"))
    ()

let () =
  App.register ~service:watched (fun n () ->
    let node = Eliom.Content.Html.D.p [] in
    let _ : unit Eliom.Client_value.t =
      [%client
        Eliom.Client.onload (fun () ->
          let open Js_of_ocaml in
          let node = Eliom.Content.Html.To_dom.of_element ~%node in
          let show text = node##.textContent := Js.some (Js.string text) in
          let open Eliom.Client.Page_status in
          onactive (fun () -> show "active");
          oninactive (fun () -> show "inactive");
          while_active (fun () -> show "active"; fst (Lwt.task ()));
          ondead (fun () ->
            show "dead";
            Console.console##log (Js.string (Printf.sprintf "dead %d" ~%n))))]
    in
    page
      (Printf.sprintf "watched %d" n)
      [node; p [a ~a:[a_id "next"] ~service:watched [txt "next"] (n + 1)]])

(* Comet: the channels that the client opens and closes *)

[%%server.start]

let comet = get ["comet"]
let react_values = get ["react-values"]

(* Each client process has its own state, so that the tests do not disturb each
   other *)
type comet_state =
  { ticks : string React.E.t
  ; tick : string -> unit
  ; site_bus : (string, string) Eliom.Bus.t
  ; site_channel : string Eliom.Comet.Channel.t
  ; external_channel : string Eliom.Comet.Channel.t
  ; small_channel : string Eliom.Comet.Channel.t
  ; process_channel : string Eliom.Comet.Channel.t
  ; mutable named_channel : string Eliom.Comet.Channel.t }

let create_named_channel ticks =
  Eliom.Comet.Channel.create_from_events ~name:"named" ticks

let comet_state =
  Eliom.Reference.Volatile.eref_from_fun
    ~scope:Eliom.Common.default_process_scope (fun () ->
    let ticks, tick = React.E.create () in
    let name = Eliom.Lib.make_cryptographic_safe_string () in
    { ticks
    ; tick = (fun text -> tick text)
    ; site_bus = Eliom.Bus.create ~scope:`Site [%json: string]
    ; site_channel =
        Eliom.Comet.Channel.create_from_events ~scope:`Site ~name ticks
    ; external_channel =
        (* As if another server had created the channel of the site *)
        Eliom.Comet.Channel.external_channel ~history:2
          ~prefix:
            (Printf.sprintf "http://%s:%d"
               (Eliom.Request_info.get_hostname ())
               (Eliom.Request_info.get_server_port ()))
          ~name ()
    ; small_channel = Eliom.Comet.Channel.create_from_events ~size:2 ticks
    ; process_channel = Eliom.Comet.Channel.create_from_events ticks
    ; named_channel = create_named_channel ticks })

(* Server functions send the channels: the page opens none when it is loaded *)
let get_site_channel =
  Eliom.Client.server_function [%json: unit] (fun () ->
    Lwt.return (Eliom.Reference.Volatile.get comet_state).site_channel)

let get_external_channel =
  Eliom.Client.server_function [%json: unit] (fun () ->
    Lwt.return (Eliom.Reference.Volatile.get comet_state).external_channel)

let get_small_channel =
  Eliom.Client.server_function [%json: unit] (fun () ->
    Lwt.return (Eliom.Reference.Volatile.get comet_state).small_channel)

let get_process_channel =
  Eliom.Client.server_function [%json: unit] (fun () ->
    Lwt.return (Eliom.Reference.Volatile.get comet_state).process_channel)

let get_named_channel =
  Eliom.Client.server_function [%json: unit] (fun () ->
    Lwt.return (Eliom.Reference.Volatile.get comet_state).named_channel)

(* A new channel with the same name, that the client does not know yet *)
let replace_named_channel =
  Eliom.Client.server_function [%json: unit] (fun () ->
    let state = Eliom.Reference.Volatile.get comet_state in
    state.named_channel <- create_named_channel state.ticks;
    Lwt.return_unit)

(* [n] ticks of [size] characters *)
let send_ticks =
  Eliom.Client.server_function [%json: int * int] (fun (n, size) ->
    let {tick; _} = Eliom.Reference.Volatile.get comet_state in
    for _ = 1 to n do
      tick (String.make size 'x')
    done;
    Lwt.return_unit)

[%%client.start]

(* Shows the number of messages read in the element [id] *)
let count_messages id stream =
  let count = ref 0 in
  fill id "0";
  let open Lwt.Syntax in
  let* () =
    Lwt_stream.iter
      (fun _ -> incr count; fill id (string_of_int !count))
      stream
  in
  fill id "end"; Lwt.return_unit

(* The channels that the page reads *)
let readers = Queue.create ()

let read_channel get_channel =
  let open Lwt.Syntax in
  let* channel = get_channel () in
  Queue.push channel readers;
  count_messages (Printf.sprintf "reader-%d" (Queue.length readers)) channel

[%%server.start]

let () =
  App.register ~service:comet (fun () () ->
    let {site_bus; _} = Eliom.Reference.Volatile.get comet_state in
    let result id = p [txt (id ^ ": "); span ~a:[a_id id] []] in
    let action id (f : (unit -> unit Lwt.t) Eliom.Client_value.t) =
      p
        [ button
            ~a:[a_id id; a_onclick [%client fun _ -> Lwt.async ~%f]]
            [txt id] ]
    in
    page "comet"
      [ p
          [ a
              ~a:[a_id "to-react-values"]
              ~service:react_values
              [txt "react values"] () ]
      ; result "bus"
      ; result "site-channel"
      ; result "reader-1"
      ; result "reader-2"
      ; result "small"
      ; result "replaced"
      ; action "read-bus"
          [%client
            fun () -> count_messages "bus" (Eliom.Bus.stream ~%site_bus)]
      ; action "write-bus"
          [%client fun () -> Eliom.Bus.write ~%site_bus "on the bus"]
      ; action "close-bus"
          [%client fun () -> Eliom.Bus.close ~%site_bus; Lwt.return_unit]
      ; action "wait-between-requests"
          [%client
            fun () ->
              let open Eliom.Comet.Configuration in
              set_time_between_requests (new_configuration ()) 1.;
              Lwt.return_unit]
      ; action "read-site-channel"
          [%client
            fun () ->
              Lwt.bind (~%get_site_channel ()) (count_messages "site-channel")]
      ; action "read-external-channel"
          [%client fun () -> read_channel ~%get_external_channel]
      ; action "read-small-channel"
          [%client
            fun () ->
              let open Lwt.Syntax in
              let* channel = ~%get_small_channel () in
              Lwt.catch
                (fun () -> count_messages "small" channel)
                (function
                  | Eliom.Comet.Channel_full ->
                      fill "small" "full";
                      let+ message = Lwt_stream.get channel in
                      if message = None then fill "small" "full, then end"
                  | exn -> Lwt.fail exn)]
      ; action "read-process-channel"
          [%client fun () -> read_channel ~%get_process_channel]
      ; action "read-named-channel"
          [%client fun () -> read_channel ~%get_named_channel]
      ; action "replace-named-channel"
          [%client
            fun () ->
              Lwt.map
                (fun () -> fill "replaced" "yes")
                (~%replace_named_channel ())]
      ; action "close-first-reader"
          [%client
            fun () ->
              Eliom.Comet.Channel.close (Queue.pop readers);
              Lwt.return_unit]
      ; action "close-readers"
          [%client
            fun () ->
              Queue.iter Eliom.Comet.Channel.close readers;
              Queue.clear readers;
              Lwt.return_unit]
      ; action "tick" [%client fun () -> ~%send_ticks (1, 1)]
      ; action "large-ticks" [%client fun () -> ~%send_ticks (50, 100_000)] ])

(* An event and a signal of the server, used by the nodes of the page *)
let () =
  App.register ~service:react_values (fun () () ->
    let {ticks; _} = Eliom.Reference.Volatile.get comet_state in
    let event = Eliom.Eliom_react.Down.of_react ticks in
    let signal =
      Eliom.Eliom_react.S.Down.of_react (React.S.hold "nothing" ticks)
    in
    let result id node = p [txt (id ^ ": "); span ~a:[a_id id] [node]] in
    page "react-values"
      [ p [a ~a:[a_id "to-comet"] ~service:comet [txt "comet"] ()]
      ; result "event"
          (Eliom.Content.Html.C.node
             [%client
               Eliom.Content.Html.R.txt (React.S.hold "nothing" ~%event)])
      ; result "signal"
          (Eliom.Content.Html.C.node
             [%client Eliom.Content.Html.R.txt ~%signal])
      ; p
          [ button
              ~a:
                [ a_id "tick"
                ; a_onclick
                    [%client
                      fun _ -> Lwt.async (fun () -> ~%send_ticks (1, 1))] ]
              [txt "tick"] ] ])
