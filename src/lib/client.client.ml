(* Ocsigen
 * http://www.ocsigen.org
 * Copyright (C) 2010 Vincent Balat
 * Copyright (C) 2011 Jérôme Vouillon, Grégoire Henry, Pierre Chambart
 * Copyright (C) 2012 Benedikt Becker
 *
 * This program is free software; you can redistribute it and/or modify
 * it under the terms of the GNU Lesser General Public License as published by
 * the Free Software Foundation, with linking exception;
 * either version 2.1 of the License, or (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU Lesser General Public License for more details.
 *
 * You should have received a copy of the GNU Lesser General Public License
 * along with this program; if not, write to the Free Software
 * Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA 02111-1307, USA.
 *)

open Lwt.Syntax

let section = Client_core.section

open Js_of_ocaml
open Lib
open Client_history
module Xml = Content_core.Xml

(* == Callbacks for onload, onbeforeunload, and onunload *)

let run_callbacks handlers = List.iter (fun f -> f ()) handlers

type changepage_event =
  { in_cache : bool
  ; origin_uri : string
  ; target_uri : string
  ; origin_id : int
  ; target_id : int option
  }

let run_lwt_callbacks : 'a -> ('a -> unit Lwt.t) list -> unit Lwt.t =
 fun ev handlers -> Lwt_list.iter_s (fun h -> h ev) handlers

(* Each function with the page that was being generated when it was given *)
let onload, flush_onload =
  let {Client_core.add; flush; _} = Client_core.create_buffer () in
  let onload f =
    let page = get_this_page () in
    let generating = React.S.value page.page_status = Page_status.Generating in
    add ((if generating then Some page else None), f)
  in
  let flush_onload () =
    let this_page = get_this_page () in
    let to_run ((page, f) as elt) =
      match page with
      | Some {dropped = true; _} -> None
      | Some page
        when Option.is_some page.visit && not (same_navigation page this_page)
        ->
          (* Still being generated: it can be displayed later, or dropped. A
             redirection or an action gives functions for the next page. *)
          add elt; None
      | Some _ | None -> Some f
    in
    List.filter_map to_run (flush ())
  in
  onload, flush_onload

(* [page_onload load] is [load ()], which initialises the data of a page and
   returns its onload functions. If there is an error, the ones already
   registered are dropped: otherwise, they would run with the next page. *)
let page_onload load =
  Fun.protect load ~finally:(fun () -> ignore (flush_onload ()))

let ({add = onchangepage; flush = flush_onchangepage; _} :
      (changepage_event -> unit Lwt.t) Client_core.buffer
      ) =
  Client_core.create_buffer ()

let {Client_core.add = onunload; flush = flush_onunload; _} =
  Client_core.create_buffer ()

let onbeforeunload, run_onbeforeunload, flush_onbeforeunload =
  let {Client_core.add; get; flush} = Client_core.create_buffer () in
  let rec run lst =
    match lst with
    | [] -> None
    | f :: rem -> (
      match f () with None -> run rem | Some s -> Some s
    )
  in
  add, (fun () -> run (get ())), flush

(* Asks the user whether to leave the page. If they accept, the onbeforeunload
   handlers are returned, and not registered anymore. *)
let ask_to_leave () =
  match run_onbeforeunload () with
  | Some s when not (confirm "%s" s) -> None
  | _ -> Some (flush_onbeforeunload ())

let run_onunload_wrapper set_content cancel =
  match ask_to_leave () with
  | None -> cancel ()
  | Some _ ->
      run_callbacks (flush_onunload ());
      set_content ()

(* Runs [before], then [f], unless the user refuses to leave the page. If
   [before] fails, the page remains, with its onbeforeunload handlers. *)
let when_leaving ~before f =
  match ask_to_leave () with
  | None -> Lwt.return_unit
  | Some handlers ->
      let* () =
        Lwt.catch before (fun exn ->
            List.iter onbeforeunload handlers;
            Lwt.reraise exn
        )
      in
      f ()

let lwt_onload () =
  let t, u = Lwt.wait () in
  onload (Lwt.wakeup u);
  t

(* == Initialize the client values sent with a request *)

let check_global_data global_data =
  let missing_client_values = ref [] in
  let missing_injections = ref [] in
  String_map.iter
    (fun compilation_unit_id {Client_core.server_section; client_section} ->
      List.iter
        (fun data ->
          missing_client_values :=
            List.rev_append
              (List.map (fun cv -> compilation_unit_id, cv) (Array.to_list data))
              !missing_client_values
        )
        server_section;
      List.iter
        (fun data ->
          missing_injections :=
            List.rev_append (Array.to_list data) !missing_injections
        )
        client_section
    )
    global_data;
  ( match !missing_client_values with
  | [] -> ()
  | l ->
      Printf.ksprintf
        (fun s -> Console.console##(error (Js.string s)))
        "Code generating the following client values is not linked on the \
         client:\n\
         %s"
        (String.concat "\n"
           (List.rev_map
              (fun (compilation_unit_id, {Runtime.closure_id; value; _}) ->
                let instance_id =
                  Runtime.Client_value_server_repr.instance_id value
                in
                match Runtime.Client_value_server_repr.loc value with
                | None ->
                    Printf.sprintf "%s:%s/%d" compilation_unit_id closure_id
                      instance_id
                | Some pos ->
                    Printf.sprintf "%s:%s/%d at %s" compilation_unit_id
                      closure_id instance_id (Lib.pos_to_string pos)
              )
              l
           )
        )
  );
  match !missing_injections with
  | [] -> ()
  | l ->
      Printf.ksprintf
        (fun s -> Console.console##(error (Js.string s)))
        "Code containing the following injections is not linked on the client:\n\
         %s"
        (String.concat "\n"
           (List.rev_map
              (fun d ->
                let id = d.Runtime.injection_id in
                match d.Runtime.injection_dbg with
                | None -> Printf.sprintf "%d" id
                | Some (pos, Some i) ->
                    Printf.sprintf "%d (%s at %s)" id i (Lib.pos_to_string pos)
                | Some (pos, None) ->
                    Printf.sprintf "%d (at %s)" id (Lib.pos_to_string pos)
              )
              l
           )
        )

let do_request_data request_data =
  Logs.debug ~src:section (fun fmt ->
      fmt "Do request data (%d)" (Array.length request_data)
  );
  (* On a request, i.e. after running the toplevel definitions, global_data
     must contain at most empty sections_data lists, which stem from server-
     only eliom files. *)
  (* Client values created during site initialisation (see site_init on the
     server) are gathered in a dedicated section; consume them now, before the
     check, so they are initialised and not reported as unlinked. *)
  Client_core.do_next_server_section_data
    ~compilation_unit_id:Common_base.site_init_compilation_unit_id;
  check_global_data !Client_core.global_data;
  Client_core.global_data := String_map.empty;
  Array.iter Client_core.Client_value_registry.initialize request_data

(* == Extract the request data and the request tab-cookies from a page

   See the corresponding function on the server side:
   Registration.Appl_reg_make_param.make_eliom_data_script.
*)

let load_data_script page =
  Logs.debug ~src:section (fun fmt -> fmt "Load Eliom application data");
  let head = Mod_dom.get_head page in
  let data_script : Dom_html.scriptElement Js.t =
    match Dom.list_of_nodeList head##.childNodes with
    | _ :: _ :: data_script :: _ -> (
        let data_script : Dom.element Js.t = Js.Unsafe.coerce data_script in
        match Js.to_bytestring data_script##.tagName##toLowerCase with
        | "script" -> Js.Unsafe.coerce data_script
        | t ->
            raise_error ~section
              "Unable to find Eliom application data (script element expected, \
               found %s element)"
              t
      )
    | _ -> raise_error ~section "Unable to find Eliom application data."
  in
  let script = data_script##.text in
  Config.debug_time "load_data_script";
  ignore (Js.Unsafe.eval_string (Js.to_string script));
  Process.reset_request_template ();
  Process.reset_request_cookies ();
  Config.debug_time_end "load_data_script"

(* As browsers do: the id can be the fragment itself, or the decoded one *)
let element_of_fragment fragment =
  let find id =
    Js.Opt.to_option Dom_html.document##(getElementById (Js.string id))
  in
  match find fragment with
  | None -> find (Url.decode_segment fragment)
  | element -> element

(* == Scroll the current page such that the top of element with the id
   [fragment] is aligned with the window's top. If the optional
   argument [?offset] is given, ignore the fragment and scroll to the
   given offset. If there is no such element, a [new_page] is displayed from
   the top: the document still has the position of the previous page. *)

let scroll_to_fragment ?(new_page = false) ?offset fragment =
  let scroll_to_top () = Mod_dom.setDocumentScroll Mod_dom.top_position in
  match offset, fragment with
  | Some pos, _ -> Mod_dom.setDocumentScroll pos
  | None, (None | Some "") -> scroll_to_top ()
  | None, Some fragment -> (
    match element_of_fragment fragment with
    | Some element -> element##(scrollIntoView Js._true)
    | None -> if new_page then scroll_to_top ()
  )

let with_progress_cursor : 'a Lwt.t -> 'a Lwt.t =
 fun t ->
  Lwt.catch
    (fun () ->
      Dom_html.document##.body##.style##.cursor := Js.string "progress";
      let* res = t in
      Dom_html.document##.body##.style##.cursor := Js.string "auto";
      Lwt.return res
    )
    (fun exn ->
      Dom_html.document##.body##.style##.cursor := Js.string "auto";
      Lwt.fail exn
    )

(* Type for partially unwrapped elt. *)
type tmp_recontent =
  (* arguments ('econtent') are already unwrapped. *)
  | RELazy of Xml.econtent Eliom_lazy.request
  | RE of Xml.econtent
[@@warning "-37"]

type tmp_elt =
  { (* to be unwrapped *)
    tmp_elt : tmp_recontent
  ; tmp_node_id : Xml.node_id
  }

(******************************************************************************)
(*                            Register unwrappers                             *)

(* == Html elements

   Html elements are unwrapped lazily (cf. use of Xml.make_lazy in
   unwrap_tyxml), because the unwrapping of process and request
   elements needs access to the DOM.

   All recently unwrapped elements are forced before resetting the
   request nodes, except if there is an error
   ([Client_core.with_request_nodes]).
*)

let unwrap_tyxml tmp_elt =
  let elt =
    match tmp_elt.tmp_elt with
    | RELazy elt -> Eliom_lazy.force elt
    | RE elt -> elt
  in
  Logs.debug ~src:section (fun fmt -> fmt "Unwrap tyxml");
  (* Do not rebuild dom node while unwrapping, otherwise we
       don't have control on when "onload" event handlers are
       triggered. *)
  let elt =
    let context = "unwrapping (i.e. utilize it in whatsoever form)" in
    Xml.make_lazy ~id:tmp_elt.tmp_node_id
      ( lazy
        ( match tmp_elt.tmp_node_id with
        | Xml.ProcessId process_id as id ->
            Logs.debug ~src:section (fun fmt ->
                fmt "Unwrap tyxml from ProcessId %s" process_id
            );
            Js.Optdef.case
              (Client_core.find_process_node (Js.bytestring process_id))
              (fun () ->
                Logs.debug ~src:section (fun fmt -> fmt "not found");
                let xml_elt : Xml.elt = Xml.make ~id elt in
                let xml_elt = Content_core.Xml.set_classes_of_elt xml_elt in
                Client_core.register_process_node (Js.bytestring process_id)
                  (Client_core.rebuild_node_ns `HTML5 context xml_elt);
                xml_elt
              )
              (fun elt ->
                Logs.debug ~src:section (fun fmt -> fmt "found");
                Xml.make_dom ~id elt
              )
        | Xml.RequestId request_id as id ->
            Logs.debug ~src:section (fun fmt ->
                fmt "Unwrap tyxml from RequestId %s" request_id
            );
            Js.Optdef.case
              (Client_core.find_request_node (Js.bytestring request_id))
              (fun () ->
                Logs.debug ~src:section (fun fmt -> fmt "not found");
                let xml_elt : Xml.elt = Xml.make ~id elt in
                Client_core.register_request_node (Js.bytestring request_id)
                  (Client_core.rebuild_node_ns `HTML5 context xml_elt);
                xml_elt
              )
              (fun elt ->
                Logs.debug ~src:section (fun fmt -> fmt "found");
                Xml.make_dom ~id elt
              )
        | Xml.NoId as id ->
            Logs.debug ~src:section (fun fmt -> fmt "Unwrap tyxml from NoId");
            Xml.make ~id elt
        )
        )
  in
  Client_core.register_unwrapped_elt elt;
  elt

let unwrap_client_value cv =
  Client_core.Client_value_registry.find
    ~instance_id:(Runtime.Client_value_server_repr.instance_id cv)
(* BB By returning [None] this value will be registered for late
     unwrapping, and late unwrapped in Client_value.initialize as
     soon as it is available. *)

let unwrap_global_data (global_data', _) =
  Client_core.global_data :=
    String_map.map
      (fun {Runtime.server_sections_data; client_sections_data} ->
        { Client_core.server_section = Array.to_list server_sections_data
        ; client_section = Array.to_list client_sections_data
        }
      )
      global_data'

type ('a, +'b) server_function = 'a -> 'b Lwt.t

(*
   Cordova does not allow to read from a file when using the WkWebview.
So, CSS preloading does not work. This provide a work-around.
Also, with Chrome, the corresponding XHRs will block if other requests
have been scheduled before, even when the CSS is cached. This can slow
down page changes.
*)
let only_replace_body = ref false
let persist_document_head () = only_replace_body := true

let insert_base page =
  let b = Dom_html.createBase Dom_html.document in
  b##.href := Js.string (Process.get_base_url ());
  b##.id := Js.string Common_base.base_elt_id;
  Js.Opt.case
    page##(querySelector (Js.string "head"))
    (fun () -> Logs.debug (fun fmt -> fmt "No <head> found in document"))
    (fun head -> Dom.appendChild head b)

let get_global_data () =
  let def () = None and id = Js.string "__global_data" in
  Js.Optdef.case Dom_html.window##.localStorage def @@ fun storage ->
  Js.Opt.case storage##(getItem id) def @@ fun v ->
  Logs.debug (fun fmt -> fmt "Unwrap __global_data");
  match Unwrap.unwrap (Url.decode (Js.to_string v)) 0 with
  | {Runtime.ecs_data = `Success v; _} ->
      Logs.debug (fun fmt -> fmt "Unwrap __global_data success");
      Some v
  | _ -> None

let normalize_app_path p =
  (* remove "" from beginning and end of path *)
  let p = Lib.Url.split_path p in
  let p = match p with "" :: p -> p | _ -> p in
  match List.rev p with "" :: p -> List.rev p | _ -> p

let set_client_app_info
    ~app_name ~ssl ~hostname ~port ~site_dir ~original_full_path =
  Process.appl_name_r := Some app_name;
  Request_info.client_app_initialised := true;
  (* For site_dir, we want no trailing slash. We tend to concatenate
     it with relative paths, or treat it as a prefix to be removed
     from other paths. The trailing slash would be burdensome. *)
  Process.set_sitedata
    {Types.site_dir; site_dir_string = String.concat "/" site_dir};
  Process.set_info
    { Common.cpi_ssl = ssl
    ; cpi_hostname = hostname
    ; cpi_server_port = port
    ; cpi_original_full_path = original_full_path
    };
  Process.set_request_template None;
  (* We set the tab cookie table, with the app name inside: *)
  Process.set_request_cookies
    (Ocsigen_cookie_map.add ~path:[] Common.appl_name_cookie_name
       (Ocsigen_cookie_map.OSet (None, app_name, false))
       Ocsigen_cookie_map.empty
    );
  (* [init] fills the table only for the host known at that time *)
  Mod_cookies.update_cookie_table (Some hostname)
    (Request_info.get_request_cookies ())

let init_client_app ~app_name ?(ssl = false) ~hostname ?(port = 80) ~site_dir ()
    =
  Logs.debug (fun fmt -> fmt "Client.init_client_app called.");
  (* We need the trailing slash in cpi_original_full_path, because we do
     have the trailing slash in page URLs. Hence the site_dir @ [""]. *)
  let original_full_path = site_dir @ [""] in
  set_client_app_info ~app_name ~ssl ~hostname ~port ~site_dir
    ~original_full_path;
  if not !Common.has_server
  then (
    (* The program started in standalone mode *)
    Common.has_server := true;
    Request_info.init_session_info ~path:original_full_path ~all_get_params:[]
  );
  ignore (get_global_data ())

let is_client_app () = !Common.is_client_app
let has_server () = !Common.has_server

(* Whether the address bar shows the URL of the current service: not in a
   mobile app, nor in a local page, whose URL browsers refuse to change. *)
let page_has_service_url () =
  (not (is_client_app ()))
  || ((not (has_server ())) && List.mem Url.Current.protocol ["http:"; "https:"])

let default_standalone_app_name = "eliom"

(* The host of pages opened from the file system: we need one to compute the
   URLs of the services, and this one never exists (RFC 2606). *)
let file_page_hostname = "file.invalid"

(* Standalone mode: no Eliom server sent the page and none is given. Process
   info comes from the page URL, and Eliom nodes are usable before the load
   event. *)
let init_standalone ~app_name ~site_dir =
  Logs.info ~src:section (fun fmt ->
      fmt "No Eliom server: running in standalone mode"
  );
  Common.has_server := false;
  let original_full_path =
    Js.to_string Dom_html.window##.location##.href
    |> Url.decoded_path_of_url_string |> Url.change_empty_list
  in
  let hostname =
    match Request_info.host_ with "" -> file_page_hostname | host -> host
  in
  set_client_app_info ~app_name ~ssl:Request_info.ssl_ ~hostname
    ~port:Request_info.port_ ~site_dir ~original_full_path;
  (* Session info is set at load time for pages sent by a server. Here, links
     and forms may need it before. *)
  Request_info.init_session_info ~path:original_full_path
    ~all_get_params:Url.Current.arguments;
  Client_core.set_initial_load ()

let _ =
  Common.is_client_app :=
    (* Testing if variable __eliom_appl_process_info exists: *)
    not (Js.Optdef.test Js.Unsafe.global##.___eliom_appl_process_info_)

let add_string_event_listener o e f capt : unit =
  let e = Js.string e
  and capt = Js.bool capt
  and f e =
    match f e with
    | Some s ->
        let s = Js.string s in
        (Js.Unsafe.coerce e)##.returnValue := s;
        Js.def s
    | None -> Js.undefined
  in
  let f = Js.Unsafe.callback f in
  ignore (Js.Unsafe.coerce o)##(addEventListener e f capt)

let onunload_fun _ =
  update_state ();
  run_callbacks (flush_onunload ());
  Js._true

let onbeforeunload_fun _ = run_onbeforeunload ()

let set_base_url () =
  let location = Dom_html.window##.location in
  Process.set_base_url
    (String.concat ""
       [ Js.to_string location##.protocol
       ; "//"
       ; Js.to_string location##.host
       ; Js.to_string location##.pathname
       ; (* In a static page, a link to a fragment must stay in the page *)
         (if has_server () then "" else Js.to_string location##.search)
       ]
    )

let dom_history_ready = ref false

(* Function called (in Client_main), once when starting the app.
   Either when sent by a server or initiated on client side.

   For client apps, we read __eliom_server, __eliom_app_name,
   __eliom_path JS variables set by the client app (via the HTML
   file loading us).

   - __eliom_server   : remote Eliom server to contact. Without it, there is
                        no Eliom server at all: standalone mode.
   - __eliom_app_name : application name (optional in standalone mode)
   - __eliom_path     : path app is under. We use this path for calls to
                        server functions (see Eliom_uri). *)
let init () =
  ( if is_client_app ()
    then
      let app_name =
        Js.Optdef.to_option Js.Unsafe.global##.___eliom_app_name_
        |> Option.map Js.to_string
      and site_dir =
        Js.Optdef.case
          Js.Unsafe.global##.___eliom_path_
          (fun () -> [])
          (fun p -> normalize_app_path (Js.to_string p))
      in
      match
        Js.Optdef.to_option Js.Unsafe.global##.___eliom_server_, app_name
      with
      | None, _ ->
          init_standalone
            ~app_name:
              (Option.value app_name ~default:default_standalone_app_name)
            ~site_dir
      | Some server, Some app_name ->
          let server = Js.to_string server in
          let ssl, {Url.hu_host; hu_port; _} =
            match Url.url_of_string server with
            | Some (Http url) -> false, url
            | Some (Https url) -> true, url
            | _ ->
                raise_error ~section
                  "__eliom_server is not an http or https URL: %s" server
          in
          init_client_app ~app_name ~ssl ~hostname:hu_host ~port:hu_port
            ~site_dir ()
      | Some _, None ->
          raise_error ~section
            "__eliom_server is defined but not __eliom_app_name"
  );
  let js_data = lazy (Request_info.get_request_data ()) in
  Js.Optdef.case
    Js.Unsafe.global##.___eliom_global_data_
    (fun () ->
      (* Global data are in [js_data], so we unmarshal it right away. *)
      ignore (Lazy.force js_data)
    )
    (fun global_data ->
      (* Global data are in a separate file. We should not unmarshal
          [js_data] right away but only once the client program has
          been initialized. *)
      ignore (Unwrap.unwrap_js global_data);
      Js.Unsafe.delete Js.Unsafe.global "__eliom_global_data"
    );
  (* <base> *)
  (* The first time we load the page, we record the initial URL in a client
     side ref, in order to set <base> (on client-side) in header for each
     pages. *)
  set_base_url ();
  insert_base Dom_html.document;
  (* </base> *)

  (* Decoding tab cookies.
     2016-03 This was done at the beginning of onload below
     but this makes it impossible to use cookies
     during initialisation phase. I move this here. -- Vincent *)
  Mod_cookies.update_cookie_table (Some (Process.get_info ()).cpi_hostname)
    (Request_info.get_request_cookies ());
  let onload_handler = ref None in
  let onload _ev =
    let js_data = Lazy.force js_data in
    Logs.debug ~src:section (fun fmt -> fmt "onload (client main)");
    ( match !onload_handler with
    | Some h ->
        Dom.removeEventListener h;
        onload_handler := None
    | None -> ()
    );
    Client_core.set_initial_load ();
    Lwt.async (fun () ->
        Config.debug_time "onload";
        let* () =
          (* In standalone mode, it is already set, with the parameters of the
             URL *)
          if has_server ()
          then
            Request_info.set_session_info
              ~path:(Request_info.get_csp_original_full_path ())
              js_data.Common.ejs_sess_info Lwt.return
          else Lwt.return_unit
        in
        (* Give the browser the chance to actually display the page NOW *)
        let* () = Js_of_ocaml_lwt.Lwt_js.sleep 0.001 in
        let page = !active_page in
        (* The functions registered by the modules belong to no page *)
        let program_callbacks = flush_onload () in
        let load_page () =
          (* Ordering matters. See [Client.set_content] for explanations *)
          Client_relink.relink_request_nodes Dom_html.document##.documentElement;
          let root = Dom_html.document##.documentElement in
          let nodes = Client_relink.relink_page_but_client_values root in
          let onload_closure_nodes =
            Client_core.with_request_nodes @@ fun () ->
            with_page page (fun () ->
                do_request_data js_data.Common.ejs_request_data
            );
            (* XXX One should check that all values have been unwrapped.
                In fact, client values should be special and all other values
                should be eagerly unwrapped. *)
            Client_relink.relink_attribs root
              js_data.Common.ejs_client_attrib_table nodes.Mod_dom.attrib_nodes;
            Client_relink.relink_closure_nodes root
              js_data.Common.ejs_event_handler_table nodes.Mod_dom.closure_nodes
          in
          if not (is_client_app ()) then dom_history_ready := true;
          flush_onload () @ [onload_closure_nodes]
        in
        let page_callbacks =
          try page_onload load_page
          with exn ->
            (* A client value fails, for example. The program goes on, without
               the event handlers and the onload functions of this page. *)
            !Lwt.async_exception_hook exn;
            []
        in
        Lwt_mutex.unlock Client_core.load_mutex;
        (* Even if a callback fails: Comet and the first page of a standalone
           program wait for it *)
        Fun.protect ~finally:Client_core.broadcast_load_end (fun () ->
            run_callbacks program_callbacks;
            with_page page (fun () -> run_callbacks page_callbacks)
        );
        Config.debug_time_end "onload";
        Lwt.return_unit
    );
    Js._false
  in
  Logs.debug ~src:section (fun fmt -> fmt "Set load/onload events");
  let ready_state = Js.to_string Dom_html.document##.readyState in
  (* Standalone: nothing to relink, a parsed document is enough *)
  let standalone = not (has_server ()) in
  ( if ready_state = "complete" || (standalone && ready_state = "interactive")
    then
      Lwt.async @@ fun () ->
      let* () =
        (* A hidden tab has no animation frame *)
        if standalone
        then Lwt.pause ()
        else Js_of_ocaml_lwt.Lwt_js_events.request_animation_frame ()
      in
      let _ = onload () in
      Lwt.return_unit
    else
      let listen target event =
        Dom.addEventListener target (Dom.Event.make event) (Dom.handler onload)
          Js._true
      in
      onload_handler :=
        Some
          ( if standalone
            then listen Dom_html.document "DOMContentLoaded"
            else listen Dom_html.window "load"
          )
  );
  Request.track_image_button_clicks ();
  add_string_event_listener Dom_html.window "beforeunload" onbeforeunload_fun
    false;
  ignore
    (Dom.addEventListener Dom_html.window (Dom.Event.make "unload")
       (Dom_html.handler onunload_fun)
       Js._false
    )

(* == Call caml service.

   Unwrap the data and execute the associated onload event
   handlers.
*)

let unwrap_caml_content content =
  let r : 'a Runtime.eliom_caml_service_data =
    Unwrap.unwrap (Url.decode content) 0
  in
  Lwt.return (r.Runtime.ecs_data, r.Runtime.ecs_request_data)

let call_ocaml_service
    ?absolute
    ?absolute_path
    ?https
    ~service
    ?hostname
    ?port
    ?fragment
    ?keep_nl_params
    ?nl_params
    ?keep_get_na_params
    ?progress
    ?upload_progress
    ?override_mime_type
    get_params
    post_params =
  Logs.debug ~src:section (fun fmt -> fmt "Call OCaml service");
  let* _, content =
    Client_call.raw_call_service ?absolute ?absolute_path ?https ~service
      ?hostname ?port ?fragment ?keep_nl_params ?nl_params ?keep_get_na_params
      ?progress ?upload_progress ?override_mime_type get_params post_params
  in
  let* content =
    match content with
    | Some content -> Lwt.return content
    (* The answer must contain an OCaml value *)
    | None -> Lwt.fail (Request.Failed_request 204)
  in
  Client_core.with_load_mutex (fun unlock ->
      Client_core.set_loading_phase ();
      let* content =
        Lwt.finalize
          (fun () ->
            let* content, request_data = unwrap_caml_content content in
            Client_core.with_request_nodes (fun () ->
                do_request_data request_data
            );
            Lwt.return content
          )
          (* Even if a client value fails: Comet waits for it *)
          (fun () ->
            unlock ();
            Client_core.broadcast_load_end ();
            Lwt.return_unit
          )
      in
      match content with
      | `Success result -> Lwt.return result
      | `Failure msg -> Lwt.fail (Client_value.Exception_on_server msg)
  )

(* == Current uri.

   This reference is used in [change_page_uri] and popstate event
   handler to mimic browser's behaviour with fragment: we do not make
   any request to the server, if only the fragment part of url
   changes.
*)

let path_and_args_of_uri uri =
  let uri = fst (Url.split_fragment uri) in
  let path =
    match Url.decoded_path_of_url_string uri with
    | "." :: path -> path
    | path -> path
  and args =
    match Url.url_of_string uri with
    | Some (Url.Http url | Url.Https url) -> url.Url.hu_arguments
    | Some (Url.File url) -> url.Url.fu_arguments
    | None -> (
      match String.index_opt uri '?' with
      | Some n ->
          Url.decode_arguments
            (String.sub uri (n + 1) (String.length uri - n - 1))
      | None -> []
    )
  in
  path, args

let set_current_uri, get_current_uri =
  let set_current_uri uri =
    let current_uri, fragment = Url.split_fragment uri in
    let page = get_this_page () in
    page.url <- current_uri;
    page.fragment <- fragment;
    let path, all_get_params = path_and_args_of_uri current_uri in
    Lwt.async @@ fun () ->
    Request_info.update_session_info ~path ~all_get_params ~all_post_params:None
      (fun () -> Lwt.return_unit
    )
  in
  let get_current_uri () = (get_this_page ()).url in
  set_current_uri, get_current_uri

(* == Function [change_url_string] changes the URL, without doing a request,
   through the History API. *)

let set_max_dist_history_doms limit =
  History.max_num_doms := limit;
  History.garbage_collect_doms ()

let push_history_dom () =
  let page = get_this_page () in
  if page != !active_page
  then
    Logs.debug ~src:section_page (fun fmt ->
        fmt "Push history dom: ignored, the page is not displayed"
    )
  else if !dom_history_ready
  then (
    let dom =
      if !only_replace_body
      then Dom_html.document##.body
      else Dom_html.document##.documentElement
    in
    page.dom <- Some dom;
    History.garbage_collect_doms ()
  )

let is_in_cache state_id =
  match History.find_by_state_index state_id.state_index with
  | Some {page_id; dom = Some _; _} -> page_id = state_id
  | _ -> false

let set_reload_function f =
  let page = get_this_page () in
  Logs.debug ~src:section_page (fun fmt ->
      fmt "Update reload function for page %d" page.page_id.state_index
  );
  page.reload_function <- Some f

(* Whether the program has set the state of the current history entry *)
let history_state_set = ref false

let change_url_string ~replace uri =
  Logs.debug ~src:section_page (fun fmt -> fmt "Change url string: %s" uri);
  let has_url = page_has_service_url () in
  let full_uri = if has_url then Url.resolve uri else uri
  and url = if has_url then Js.Opt.return (Js.string uri) else Js.null in
  let page = get_this_page () in
  if is_superseded page
  then
    (* The current entry of the browser is the one of another page *)
    page.url <- fst (Url.split_fragment full_uri)
  else (
    history_state_set := true;
    if not replace then update_state ();
    set_current_uri full_uri;
    set_entry ~replace;
    let state = history_state page.page_id full_uri in
    let history = Dom_html.window##.history in
    if replace
    then history##replaceState state (Js.string "") url
    else history##pushState state (Js.string "") url
  )

(* == Function [change_url] changes the URL, without doing a request.
   It takes a GET (co-)service as parameter and its parameters.
*)

let change_url
    ?(replace = false)
    ?absolute
    ?absolute_path
    ?https
    ~service
    ?hostname
    ?port
    ?fragment
    ?keep_nl_params
    ?nl_params
    params =
  if is_left (get_this_page ())
  then
    Logs.debug ~src:section_page (fun fmt ->
        fmt "Change url: ignored, the user has left the page"
    )
  else (
    Logs.debug ~src:section_page (fun fmt -> fmt "Change url");
    if not replace then keep_entry (get_this_page ());
    ( match Service.xhr_with_cookies service with
    | Service.No_xhr when Client_core.changes_protocol https -> ()
    | Service.Xhr_template t when Some t = Request_info.get_request_template ()
      ->
        ()
    | _ ->
        Option.iter
          (fun rf -> set_reload_function (fun () () -> rf params ()))
          (Service.reload_fun service)
    );
    change_url_string ~replace
      (Eliom_uri.make_string_uri ?absolute ?absolute_path ?https ~service
         ?hostname ?port ?fragment ?keep_nl_params ?nl_params params
      )
  )

let add_fragment ?fragment uri =
  match fragment with None -> uri | Some fragment -> uri ^ "#" ^ fragment

let set_uri ~replace ?fragment uri =
  change_url_string ~replace (add_fragment ?fragment uri)

let set_template_content ~replace ~uri ?fragment =
  let really_set content () =
    (get_this_page ()).reload_function <- None;
    set_uri ~replace ?fragment uri;
    Client_core.with_load_mutex (fun unlock ->
        let* (), request_data = unwrap_caml_content content in
        let load_callbacks =
          page_onload @@ fun () ->
          Client_core.with_request_nodes (fun () -> do_request_data request_data);
          flush_onload ()
        in
        unlock ();
        run_callbacks load_callbacks;
        Lwt.return_unit
    )
  and cancel () = Lwt.return_unit in
  function
  | None -> Lwt.return_unit
  | Some content ->
      (* It goes into the page displayed, even for a thread of another one *)
      with_page !active_page @@ fun () ->
      run_onunload_wrapper (really_set content) cancel

let replace_page ~do_insert_base new_page =
  Config.debug_time "replace_page";
  if !only_replace_body
  then
    let new_body = new_page##.childNodes##(item 1) in
    Js.Opt.iter new_body (fun new_body ->
        Dom.replaceChild
          Dom_html.document##.documentElement
          new_body Dom_html.document##.body
    )
  else (
    (* We insert <base> in the page.
       The URLs of all other pages will be computed w.r.t.
       the base URL. *)
    if do_insert_base then insert_base new_page;
    Mod_dom.replace_document_element new_page
  );
  Config.debug_time_end "replace_page"

(* Function to be called for client side services: *)
let set_content_local ~replace ~uri new_page =
  Logs.debug ~src:section_page (fun fmt -> fmt "Set content local");
  Client_core.with_load_mutex (fun unlock ->
      unless_superseded @@ fun () ->
      let recover () =
        unlock ();
        Client_core.broadcast_load_end ();
        Config.debug_time_end "set_content_local"
      and really_set () =
        change_url_string ~replace uri;
        (* Inline CSS in the header to avoid the "flashing effect".
         Otherwise, the browser start to display the page before
         loading the CSS. *)
        let preloaded_css =
          if !only_replace_body
          then Lwt.return_unit
          else Mod_dom.preload_css new_page
        in
        (* Wait for CSS to be inlined before substituting global nodes: *)
        let* () = preloaded_css in
        (* Really change page contents *)
        replace_page ~do_insert_base:true new_page;
        dom_history_ready := true;
        let load_callbacks =
          flush_onload () @ [Client_core.broadcast_load_end]
        in
        unlock ();
        (* The handlers of the previous page can scroll too, to restore its
           position: scroll after them. *)
        advance_page
          ~before_active:(fun () ->
            scroll_to_fragment ~new_page:true (snd (Url.split_fragment uri))
          )
          ();
        run_callbacks load_callbacks;
        Config.debug_time_end "set_content_local";
        Lwt.return_unit
      in
      let cancel () = recover (); Lwt.return_unit in
      Lwt.catch
        (fun () ->
          Client_core.set_loading_phase ();
          Config.debug_time "set_content_local";
          run_onunload_wrapper really_set cancel
        )
        (fun exn ->
          recover ();
          Logs.debug ~src:section (fun fmt ->
              fmt "set_content_local@\n%s" (Printexc.to_string exn)
          );
          Lwt.fail exn
        )
  )

(* Run the onchangepage handlers before leaving the current page for
   [target_uri]: a new page, or the page [target] of the history *)
let run_onchangepage ?target target_uri =
  outside_page @@ fun () ->
  run_lwt_callbacks
    { in_cache = is_in_cache (Option.value target ~default:!active_page.page_id)
    ; origin_uri = get_current_uri ()
    ; target_uri
    ; origin_id = !active_page.page_id.state_index
    ; target_id = Option.map (fun {state_index; _} -> state_index) target
    }
    (flush_onchangepage ())

(* Function to be called for server side services: *)
let set_content ~replace ?target ~uri ?offset ?fragment content =
  Logs.debug ~src:section_page (fun fmt -> fmt "Set content");
  unless_superseded @@ fun () ->
  match content with
  | None -> Lwt.return_unit
  | Some content ->
      (* The onchangepage handlers cannot run in [really_set]: they can need the
         mutex, for a server function *)
      when_leaving ~before:(fun () -> run_onchangepage ?target uri) @@ fun () ->
      Client_core.with_load_mutex (fun unlock ->
          unless_superseded @@ fun () ->
          let really_set () =
            set_uri ~replace ?fragment uri;
            (* Convert the DOM nodes from XML elements to HTML elements. *)
            let fake_page =
              Mod_dom.html_document content Client_core.registered_process_node
            in
            (* insert_base fake_page; Now done server side *)
            (* Inline CSS in the header to avoid the "flashing effect".
           Otherwise, the browser start to display the page before
           loading the CSS. *)
            let preloaded_css =
              if !only_replace_body
              then Lwt.return_unit
              else Mod_dom.preload_css fake_page
            in
            (* Unique nodes of scope request must be bound before the
           unmarshalling/unwrapping of page data. *)
            Client_relink.relink_request_nodes fake_page;
            (* Put the loaded data script in action *)
            load_data_script fake_page;
            (* Unmarshall page data. *)
            let cookies = Request_info.get_request_cookies () in
            let js_data = Request_info.get_request_data () in
            (* Update tab-cookies: *)
            let host =
              match Url.url_of_string uri with
              | Some (Url.Http url) | Some (Url.Https url) ->
                  Some url.Url.hu_host
              | _ -> None
            in
            Mod_cookies.update_cookie_table host cookies;
            (* Wait for CSS to be inlined before substituting global nodes: *)
            let* () = preloaded_css in
            (* Bind unique node (request and global) and register event
           handler.  Relinking closure nodes must take place after
           initializing the client values *)
            let nodes = Client_relink.relink_page_but_client_values fake_page in
            let path =
              Url.decoded_path_of_url_string (if uri = "./" then "" else uri)
            in
            Request_info.set_session_info ~path js_data.Common.ejs_sess_info
            @@ fun () ->
            (* Really change page contents *)
            replace_page ~do_insert_base:false fake_page;
            let load () =
              let load_callbacks =
                page_onload @@ fun () ->
                let onload_closure_nodes =
                  Client_core.with_request_nodes @@ fun () ->
                  (* Initialize and provide client values. May need to access to
                 new DOM. Necessary for relinking closure nodes *)
                  do_request_data js_data.Common.ejs_request_data;
                  (* Replace closure ids in document with event handlers (from
                 client values) *)
                  Client_relink.relink_attribs
                    Dom_html.document##.documentElement
                    js_data.Common.ejs_client_attrib_table
                    nodes.Mod_dom.attrib_nodes;
                  Client_relink.relink_closure_nodes
                    Dom_html.document##.documentElement
                    js_data.Common.ejs_event_handler_table
                    nodes.Mod_dom.closure_nodes
                in
                dom_history_ready := true;
                flush_onload ()
                @ [onload_closure_nodes; Client_core.broadcast_load_end]
              in
              unlock ();
              run_callbacks load_callbacks
            in
            (* The load callbacks can display another page *)
            let scroll () =
              if get_this_page () == !active_page
              then scroll_to_fragment ~new_page:true ?offset fragment
            in
            advance_page
              ~before_active:(fun () -> Fun.protect load ~finally:scroll)
              ();
            Config.debug_time_end "set_content";
            Lwt.return_unit
          and recover () =
            unlock ();
            Client_core.broadcast_load_end ();
            Config.debug_time_end "set_content"
          in
          Lwt.catch
            (fun () ->
              Client_core.set_loading_phase ();
              Config.debug_time "set_content";
              let g () = recover (); Lwt.return_unit in
              run_onunload_wrapper really_set g
            )
            (fun exn ->
              recover ();
              Logs.debug ~src:section (fun fmt ->
                  fmt "set_content@\n%s" (Printexc.to_string exn)
              );
              Lwt.fail exn
            )
      )

let ocamlify_params =
  List.map (function v, `String s -> v, Js.to_string s | _, _ -> assert false)

let make_uri subpath params =
  let base =
    if not (page_has_service_url ())
    then
      match subpath with
      | _ :: _ -> Url.string_of_url_path ~encode:true subpath
      | [] -> "/"
    else
      let path = Url.string_of_url_path ~encode:true subpath
      and port =
        match Url.Current.port with
        | Some port -> Printf.sprintf ":%d" port
        | None -> ""
      in
      Printf.sprintf "%s//%s%s/%s" Url.Current.protocol Url.Current.host port
        path
  and params = List.map (fun (s, s') -> s, `String (Js.string s')) params in
  Eliom_uri.make_string_uri_from_components (base, params, None)

let route_path ({Route.i_subpath; i_get_params; i_post_params; _} as info) =
  Logs.debug ~src:section_page (fun fmt -> fmt "Route");
  let info, i_subpath =
    match i_subpath with
    | ["."; ""] -> {info with i_subpath = []}, []
    | i_subpath -> info, i_subpath
  in
  let uri = make_uri i_subpath i_get_params in
  Request_info.update_session_info ~path:i_subpath ~all_get_params:i_get_params
    ~all_post_params:(Some i_post_params)
  @@ fun () ->
  let* result = Route.call_service info in
  Lwt.return (uri, result)

(* For the path of a directory, the server redirects to the same path with a
   slash at the end *)
let rec route info =
  Lwt.catch
    (fun () -> route_path info)
    (function
      | Route.Is_directory ->
          route {info with Route.i_subpath = info.Route.i_subpath @ [""]}
      | (Common.Eliom_404 | Common.Eliom_Wrong_parameter) as exn
        when not (has_server ()) -> (
        (* With a server, only the server knows whether the service exists. A
           mobile application, which does not ask it, gets the error. *)
        match Route.without_unknown_service info with
        | Some info ->
            Logs.debug ~src:section_page (fun fmt ->
                fmt "Unknown service, try without it"
            );
            route info
        | None -> Lwt.reraise exn
      )
      | exn -> Lwt.reraise exn
      )

let switch_to_https () =
  let info = Process.get_info () in
  Process.set_info {info with Common.cpi_ssl = true}

let string_of_result result =
  match result with
  | Service.No_contents -> "No_contents"
  | Dom _ -> "Dom"
  | Redirect _ -> "Redirect"
  | Reload_action {hidden; https} ->
      Printf.sprintf "Reload_action with hidden and https as %b, %b" hidden
        https

(* The client failed to display a page, and asks the server for it. This is
   expected if no client-side service accepts the request. *)
let log_resort_to_server exn =
  let level =
    match exn with
    | Common.Eliom_404 | Common.Eliom_Wrong_parameter
    | Common.Eliom_Typing_Error _ ->
        Logs.Debug
    | _ -> Logs.Warning
  in
  Logs.msg ~src:section_page level (fun fmt ->
      fmt "The client cannot display the page, resort to server: %s"
        (Printexc.to_string exn)
  )

let rec handle_result ~replace ~uri result =
  let* result = result in
  Logs.debug ~src:section_page (fun fmt ->
      fmt "handle_result: result is %s" (string_of_result result)
  );
  let drop = match result with Service.Dom _ -> true | _ -> false in
  unless_superseded ~drop @@ fun () ->
  match result with
  | Service.No_contents -> Lwt.return_unit
  | Dom d -> set_content_local ~replace ~uri d
  | Redirect service -> change_page ~replace ~service () ()
  | Reload_action {hidden; https} -> (
    match hidden, https with
    | false, false ->
        reload_without_na_params ~replace ~uri ~fallback:Service.reload_action
    | false, true ->
        switch_to_https ();
        reload_without_na_params ~replace ~uri
          ~fallback:Service.reload_action_https
    | true, false -> reload ~replace ~uri ~fallback:Service.reload_action_hidden
    | true, true ->
        switch_to_https ();
        reload ~replace ~uri ~fallback:Service.reload_action_https_hidden
  )

(* == Main (exported) function: change the content of the page without
   leaving the javascript application. See [change_page_uri] for the
   function used to change page when clicking a link and
   [change_page_{get,post}_form] when submiting a form. *)
and change_page :
    'get 'post 'meth 'attached 'co 'ext 'reg 'tipo 'gn 'pn.
       ?ignore_client_fun:bool
    -> ?replace:bool
    -> ?window_name:string
    -> ?window_features:string
    -> ?absolute:bool
    -> ?absolute_path:bool
    -> ?https:bool
    -> service:
         ( 'get
         , 'post
         , 'meth
         , 'attached
         , 'co
         , 'ext
         , 'reg
         , 'tipo
         , 'gn
         , 'pn
         , Service.non_ocaml
         )
         Service.t
    -> ?hostname:string
    -> ?port:int
    -> ?fragment:string
    -> ?keep_nl_params:[`All | `None | `Persistent]
    -> ?nl_params:Parameter.nl_params_set
    -> ?keep_get_na_params:bool
    -> ?progress:(int -> int -> unit)
    -> ?upload_progress:(int -> int -> unit)
    -> ?override_mime_type:string
    -> 'get
    -> 'post
    -> unit Lwt.t =
 fun (type m) ?(ignore_client_fun = false) ?(replace = false) ?window_name
     ?window_features ?absolute ?absolute_path ?https
     ~(service : (_, _, m, _, _, _, _, _, _, _, _) Service.t) ?hostname ?port
     ?fragment ?keep_nl_params ?(nl_params = Parameter.empty_nl_params_set)
     ?keep_get_na_params ?progress ?upload_progress ?override_mime_type
     get_params post_params ->
  Logs.debug ~src:section_page (fun fmt -> fmt "Change page");
  let xhr = Service.xhr_with_cookies service in
  if
    xhr = Service.No_xhr
    || Client_core.changes_protocol https
    || (window_name <> None && window_name <> Some "_self")
  then
    let () =
      Logs.debug ~src:section_page (fun fmt -> fmt "change page: no XHR")
    in
    Lwt.return
      (Client_call.exit_to ?window_name ?window_features ?absolute
         ?absolute_path ?https ~service ?hostname ?port ?fragment
         ?keep_nl_params ~nl_params ?keep_get_na_params get_params post_params
      )
  else
    with_progress_cursor
      ( match xhr with
      | Service.Xhr_template tmpl
        when Some tmpl = Request_info.get_request_template () ->
          Logs.debug ~src:section_page (fun fmt ->
              fmt "change page: xhr with the template of the current request"
          );
          let nl_params =
            Parameter.add_nl_parameter nl_params Request.nl_template tmpl
          in
          let* uri, content =
            Client_call.raw_call_service ?absolute ?absolute_path ?https
              ~service ?hostname ?port ?fragment ?keep_nl_params ~nl_params
              ?keep_get_na_params ?progress ?upload_progress ?override_mime_type
              get_params post_params
          in
          set_template_content ~replace ~uri ?fragment content
      | _ -> (
        match Service.client_fun service with
        | Some f when not ignore_client_fun ->
            Logs.debug ~src:section_page (fun fmt ->
                fmt
                  "change page: client_fun service is Some and (not \
                   ignore_client_fun)"
            );
            (* The service has a client side implementation.
              We do not make the request *)
            let uri, l, l' =
              match
                Client_call.create_request_ ~absolute:true ?absolute_path ?https
                  ~service ?hostname ?port ?fragment ?keep_nl_params ~nl_params
                  ?keep_get_na_params get_params post_params
              with
              | `Get (uri, l) -> uri, l, None
              | `Post (uri, l, contents)
              | `Put (uri, l, contents)
              | `Delete (uri, l, contents) ->
                  let l' =
                    match contents with
                    | `Form l' -> ocamlify_params l'
                    | `Raw _ -> []
                  in
                  uri, l, Some l'
            in
            let l = ocamlify_params l in
            Request_info.update_session_info
              ~path:(Url.decoded_path_of_url_string uri)
              ~all_get_params:l ~all_post_params:l'
            @@ fun () ->
            (* The user can go elsewhere during the onchangepage functions *)
            let visit = new_visit ~replace in
            let* () = run_onchangepage uri in
            with_new_page ~visit ~replace () @@ fun () ->
            (* To generate the page again when the user comes back. Without it
               (result of a POST form), the page of the URL is displayed. *)
            Option.iter
              (fun rf -> set_reload_function (fun () -> rf get_params))
              (Service.reload_fun service);
            handle_result ~replace ~uri (f get_params post_params)
        | None when is_client_app () ->
            Logs.debug ~src:section_page (fun fmt ->
                fmt "change page: client_fun service is None and is_client_app"
            );
            if has_server ()
            then
              Lwt.return
              @@ Client_call.exit_to ?absolute ?absolute_path ?https ~service
                   ?hostname ?port ?fragment ?keep_nl_params ~nl_params
                   ?keep_get_na_params get_params post_params
            else
              (* The URL of the service would load this program again *)
              Lwt.fail_with
                (Printf.sprintf "No handler is registered for the service %s"
                   (Eliom_uri.make_string_uri_ ~service get_params)
                )
        | _ ->
            Logs.debug ~src:section_page (fun fmt ->
                fmt "change page: client_fun service is anything else"
            );
            if is_client_app ()
            then
              failwith
                (Printf.sprintf "change page: no client-side service (%b)"
                   ignore_client_fun
                );
            (* No client-side implementation *)
            with_new_page ~replace () @@ fun () ->
            let cookies_info = Eliom_uri.make_cookies_info (https, service) in
            let* uri, content =
              Client_call.send_request ~expecting_process_page:true
                ?cookies_info
                (Client_call.create_request_ ?absolute ?absolute_path ?https
                   ~service ?hostname ?port ?fragment ?keep_nl_params ~nl_params
                   ?keep_get_na_params get_params post_params
                )
                Request.xml_result
            in
            let uri, fragment = Url.split_fragment uri in
            set_content ~replace ~uri ?fragment content
      )
      )

and change_page_unknown
    ?meth ?hostname:_ ?(replace = false) i_subpath i_get_params i_post_params =
  Logs.debug ~src:section_page (fun fmt -> fmt "Change page unknown");
  let i_meth =
    match meth, i_post_params with
    | Some meth, _ -> (meth : [`Get | `Post | `Put | `Delete] :> Common.meth)
    | None, [] -> `Get
    | _, _ -> `Post
  in
  with_new_page ~replace () @@ fun () ->
  let* uri, result =
    route {Route.i_subpath; i_meth; i_get_params; i_post_params}
  in
  handle_result ~replace ~uri (Lwt.return result)

(* Load the page at [path] with GET parameters [args]. If that fails, ask the
   server for the [fallback] service, except in a client app, whose pages do
   not come from the server. *)
and reload_path ~replace ~fallback path args =
  Lwt.catch
    (fun () -> change_page_unknown ~replace path args [])
    (fun exn ->
      if is_client_app ()
      then Lwt.reraise exn
      else (
        log_resort_to_server exn;
        change_page ~replace ~ignore_client_fun:true ~service:fallback () ()
      )
    )

and reload ~replace ~uri ~fallback =
  Logs.debug ~src:section_page (fun fmt -> fmt "reload");
  let path, args = path_and_args_of_uri uri in
  reload_path ~replace ~fallback path args

and reload_without_na_params ~replace ~uri ~fallback =
  let path, args = path_and_args_of_uri uri in
  let args = Common.remove_na_prefix_params args in
  Logs.debug ~src:section_page (fun fmt -> fmt "reload_without_na_params");
  reload_path ~replace ~fallback path args

(* Function used in "onclick" event handler of <a>.  *)
let change_page_uri_a
    ?(replace = false) ?visit ?cookies_info ?tmpl ?(get_params = []) full_uri =
  Logs.debug ~src:section_page (fun fmt -> fmt "Change page uri");
  with_progress_cursor
    (let uri, fragment = Url.split_fragment full_uri in
     (* Of the page displayed, even in a thread of another one *)
     let current_uri = outside_page get_current_uri in
     if uri <> current_uri || fragment = None
     then (
       if is_client_app ()
       then failwith "Change_page_uri_a called on client app";
       match tmpl with
       | Some t when tmpl = Request_info.get_request_template () ->
           let* uri, content =
             Request.http_get ?cookies_info uri
               ((Request.nl_template_string, t) :: get_params)
               Request.string_result
           in
           set_template_content ~replace ~uri ?fragment content
       | _ ->
           with_new_page ?visit ~replace () @@ fun () ->
           let* uri, content =
             Request.http_get ~expecting_process_page:true ?cookies_info uri
               get_params Request.xml_result
           in
           set_content ~replace ~uri ?fragment content
     )
     else
       outside_page (fun () ->
           change_url_string ~replace:true full_uri;
           scroll_to_fragment fragment;
           Lwt.return_unit
       )
    )

(* [route] for a GET request. The URL of the result keeps the fragment. *)
let route_get full_uri =
  let i_subpath, i_get_params = path_and_args_of_uri full_uri in
  let* uri, result =
    route {Route.i_subpath; i_meth = `Get; i_get_params; i_post_params = []}
  in
  let fragment = snd (Url.split_fragment full_uri) in
  Lwt.return (add_fragment ?fragment uri, result)

(* The page of the client-side service of this URL *)
let route_uri full_uri =
  if
    Option.is_some (Url.get_ssl full_uri)
    || (is_client_app () && String.starts_with ~prefix:"file:" full_uri)
  then route_get full_uri
  else Lwt.fail Common.Eliom_404

(* The default page of a standalone program *)
let default_page = ref None

(* [find uri], or the default page if there is no service for this URL *)
let or_default_page find uri =
  Lwt.catch
    (fun () -> find uri)
    (function
      | Common.Eliom_404 | Common.Eliom_Wrong_parameter
      | Common.Eliom_Typing_Error _ -> (
        match !default_page with
        | Some page -> Lwt.return (uri, page)
        | None -> Lwt.fail_with (Printf.sprintf "No service for the page %s" uri)
      )
      | exn -> Lwt.reraise exn
      )

let standalone_start ~default =
  Service.check_standalone ();
  default_page := Some (Service.Redirect default);
  (* The program can ask for another page during the load: this is a later choice
     than the first page *)
  let visit = new_visit ~replace:false in
  (* The end of the load runs the pending [onload] functions. It must not run
     the ones of the handler, whose page is not displayed yet. *)
  let* () = Client_core.wait_load_end () in
  with_new_page ~visit:(for_current_entry visit) ~replace:true () @@ fun () ->
  unless_superseded @@ fun () ->
  let* uri, result =
    or_default_page route_uri (Js.to_string Dom_html.window##.location##.href)
  in
  handle_result ~replace:true ~uri (Lwt.return result)

let change_page_uri ?(replace = false) full_uri =
  Logs.debug ~src:section_page (fun fmt -> fmt "Change page uri");
  (* The same visit for both tries: the user can go elsewhere in between *)
  let visit = new_visit ~replace in
  Lwt.catch
    (fun () ->
      with_new_page ~visit ~replace () @@ fun () ->
      let* uri, result = route_uri full_uri in
      handle_result ~replace ~uri (Lwt.return result)
    )
    (fun exn ->
      if is_client_app ()
      then
        failwith
          (Printf.sprintf "Change page uri: can't find service for %s (%s)"
             full_uri (Printexc.to_string exn)
          )
      else if is_current visit
      then (
        log_resort_to_server exn;
        change_page_uri_a ~replace ~visit full_uri
      )
      else (
        Logs.debug ~src:section (fun fmt ->
            fmt "Change page uri: the user went elsewhere (%s)"
              (Printexc.to_string exn)
        );
        Lwt.return_unit
      )
    )

(* Functions used in "onsubmit" event handler of <form>.  *)

let change_page_get_form ?cookies_info ?tmpl ?submitter form full_uri =
  with_progress_cursor
    (let form = Js.Unsafe.coerce form in
     let uri, fragment = Url.split_fragment full_uri in
     match tmpl with
     | Some t when tmpl = Request_info.get_request_template () ->
         let* uri, content =
           Request.send_get_form
             ~get_args:[Request.nl_template_string, t]
             ?cookies_info ?submitter form uri Request.string_result
         in
         set_template_content ~replace:false ~uri ?fragment content
     | _ ->
         with_new_page ~replace:false () @@ fun () ->
         let* uri, content =
           Request.send_get_form ~expecting_process_page:true ?cookies_info
             ?submitter form uri Request.xml_result
         in
         set_content ~replace:false ~uri ?fragment content
    )

let change_page_post_form ?cookies_info ?tmpl ?submitter form full_uri =
  with_progress_cursor
    (let form = Js.Unsafe.coerce form in
     let uri, fragment = Url.split_fragment full_uri in
     match tmpl with
     | Some t when tmpl = Request_info.get_request_template () ->
         let* uri, content =
           Request.send_post_form
             ~get_args:[Request.nl_template_string, t]
             ?cookies_info ?submitter form uri Request.string_result
         in
         set_template_content ~replace:false ~uri ?fragment content
     | _ ->
         with_new_page ~replace:false () @@ fun () ->
         let* uri, content =
           Request.send_post_form ~expecting_process_page:true ?cookies_info
             ?submitter form uri Request.xml_result
         in
         set_content ~replace:false ~uri ?fragment content
    )

let _ =
  (Client_core.change_page_uri_ :=
     fun ?cookies_info ?tmpl href ->
       (* Not Lwt.async: an immediate failure must escape the link handler
          (Client_core.raw_a_handler), which then does not prevent the
          default action, so that the browser follows the link itself. *)
       Lwt.ignore_result (change_page_uri_a ?cookies_info ?tmpl href)
  );
  (Client_core.change_page_get_form_ :=
     fun ?cookies_info ?tmpl ?submitter form href ->
       Lwt.async (fun () ->
           change_page_get_form ?cookies_info ?tmpl ?submitter form href
       )
  );
  Client_core.change_page_post_form_ :=
    fun ?cookies_info ?tmpl ?submitter form href ->
      Lwt.async (fun () ->
          change_page_post_form ?cookies_info ?tmpl ?submitter form href
      )

(* == Navigating through the history... *)

(* Given a state_id and the URL of its entry, [restore_history_dom] replaces
   the current DOM with a DOM from the DOM cache. *)
let restore_history_dom id uri =
  match History.find_by_state_index id with
  | Some page ->
      ( match page.dom with
      | Some dom ->
          if !only_replace_body
          then
            Dom.replaceChild
              Dom_html.document##.documentElement
              dom Dom_html.document##.body
          else Mod_dom.replace_document_element dom
      | None -> Logs.err ~src:section (fun fmt -> fmt "DOM not actually cached")
      );
      set_displayed_entry page uri;
      set_active_page page
  | _ -> Logs.err ~src:section (fun fmt -> fmt "cannot find DOM in history")

(* Whether the entry is one of the active page: the page itself, or an anchor.
   Another entry with the same URL has its own page. If a page is being loaded,
   it will replace the active one; but at first, it is the active one. *)
let is_displayed state_id uri =
  state_id = !active_page.page_id
  && uri = !active_page.url
  && (Client_core.is_before_initial_load ()
     || not (Lwt_mutex.is_locked Client_core.load_mutex)
     )

let revisit ~visit full_uri state_id =
  let if_current f = if is_current visit then f () else Lwt.return_unit in
  let uri, fragment = Url.split_fragment full_uri in
  let template, offset =
    match get_state state_id fragment with
    | Some {template; position} -> template, Some position
    | None ->
        (* The user left the page before it was displayed *)
        None, None
  in
  let target_id = state_id.state_index in
  let run_onchangepage () = run_onchangepage ~target:state_id full_uri in
  let restore_position () =
    if is_current visit then scroll_to_fragment ?offset fragment
  in
  let restore_from_cache () =
    Logs.debug ~src:section_page (fun fmt ->
        fmt "revisit: the page is in the cache"
    );
    restore_history_dom target_id uri;
    set_current_uri full_uri;
    let* () = Js_of_ocaml_lwt.Lwt_js_events.request_animation_frame () in
    restore_position ();
    (* Wait for the dom to be repainted before scrolling *)
    let* () = Js_of_ocaml_lwt.Lwt_js_events.request_animation_frame () in
    restore_position ();
    (* When we use iPhone, we need to wait for one more
       [request_animation_frame] before scrolling. The function
       [scroll_to_fragment] is called twice. In other words, we want to call
       [scroll_to_fragment] as early as possible so that the scroll position
       will not jump after the second [request_animation_frame] if the dom has
       already been painted after the first one. *)
    Lwt.return_unit
  in
  let generate () =
    let old_page =
      match History.find_by_state_index target_id with
      | Some page when page.page_id = state_id -> Some page
      | _ -> None
    in
    let reload_function =
      Option.bind old_page (fun page -> entry_reload_function page uri)
    in
    match reload_function, template with
    | Some f, _ ->
        Logs.debug ~src:section_page (fun fmt ->
            fmt "revisit: generate the page again"
        );
        let* () = run_onchangepage () in
        if_current @@ fun () ->
        with_new_page ?old_page ~visit ~replace:false () @@ fun () ->
        set_current_uri full_uri;
        History.replace (get_this_page ());
        set_reload_function f;
        let* result = f () () in
        (* [f] can change the URL *)
        let uri = add_fragment ?fragment (get_current_uri ()) in
        let* () = handle_result ~replace:true ~uri (Lwt.return result) in
        restore_position (); Lwt.return_unit
    | None, (Some t as template)
      when template = Request_info.get_request_template () ->
        Logs.debug ~src:section_page (fun fmt ->
            fmt "revisit: ask the server for the content of the template"
        );
        set_current_uri full_uri;
        let* uri, content =
          Request.http_get uri
            [Request.nl_template_string, t]
            Request.string_result
        in
        if_current @@ fun () ->
        let* () = set_template_content content ~replace:true ~uri ?fragment in
        restore_position (); Lwt.return_unit
    | None, _ when is_client_app () ->
        Logs.debug ~src:section_page (fun fmt ->
            fmt "revisit: generate the page from its URL"
        );
        let* () = run_onchangepage () in
        if_current @@ fun () ->
        with_new_page ~visit ~replace:false () @@ fun () ->
        set_current_uri full_uri;
        History.replace (get_this_page ());
        let* _, result = or_default_page route_get uri in
        let* () =
          handle_result ~replace:true ~uri:full_uri (Lwt.return result)
        in
        restore_position (); Lwt.return_unit
    | None, _ ->
        Logs.debug ~src:section_page (fun fmt ->
            fmt "revisit: ask the server for the page"
        );
        with_new_page ~visit ~replace:false () @@ fun () ->
        set_current_uri full_uri;
        let* uri, content =
          Request.http_get ~expecting_process_page:true uri []
            Request.xml_result
        in
        set_content ~uri ~replace:true ~target:state_id ?offset ?fragment
          content
  in
  Lwt.async @@ fun () ->
  with_progress_cursor
    ( if is_in_cache state_id
      then
        let* () = run_onchangepage () in
        (* A page being loaded would replace the restored one, or remove it from
           the cache *)
        let* () = Lwt_mutex.with_lock Client_core.load_mutex Lwt.return in
        if_current @@ fun () ->
        if is_in_cache state_id then restore_from_cache () else generate ()
      else generate ()
    )

(* Just after popstate, the browser moves the document to the scroll position of
   the new entry, but the previous page is still there. Put it back before the
   user sees it. *)
let keep_scroll_position ~visit =
  let page = !active_page and position = Mod_dom.getDocumentScroll () in
  Lwt.async @@ fun () ->
  let* () = Js_of_ocaml_lwt.Lwt_js_events.request_animation_frame () in
  if is_current visit && !active_page == page
  then Mod_dom.setDocumentScroll position;
  Lwt.return_unit

(* The browser is on another entry of the active page *)
let revisit_active_page full_uri state_id =
  Logs.debug ~src:section_page (fun fmt ->
      fmt "revisit: the page is the active one"
  );
  update_state ();
  (* The generation of another page may have changed the request info *)
  set_current_uri full_uri;
  (* For the programs that set history.scrollRestoration to "manual". Otherwise,
     the browser restores the position after that, and better: here, two entries
     with the same anchor have the same position. *)
  let fragment = !active_page.fragment in
  let offset =
    Option.map (fun {position; _} -> position) (get_state state_id fragment)
  in
  scroll_to_fragment ?offset fragment

let revisit_wrapper full_uri entry_id =
  Logs.debug ~src:section_page (fun fmt -> fmt "revisit_wrapper");
  let uri, _ = Url.split_fragment full_uri in
  let state_id = adopt_entry entry_id full_uri in
  (* The browser is on this entry, even if the user refuses to leave the page *)
  let visit = visit_entry state_id in
  (* CHECKME: is it OK that set_state happens after the unload
         callbacks are executed? *)
  let f () =
    update_state ();
    revisit ~visit full_uri state_id
  and cancel () = () in
  if is_displayed state_id uri
  then revisit_active_page full_uri state_id
  else (
    keep_scroll_position ~visit;
    run_onunload_wrapper f cancel
  )

(* The browser creates an entry without state for an ordinary link to an anchor
   of the page, and fires popstate. The position we have is still the former one:
   it changes on the scroll event, which comes later. *)
let enter_anchor fragment =
  update_state ();
  let page = !active_page in
  page.fragment <- fragment;
  set_entry_state page.page_id (add_fragment ?fragment page.url)

let on_entry_without_state () =
  let uri, fragment = location () in
  (* Otherwise, we do not know its page: the program has used the History API
     itself, or it has displayed another page during the loading phase *)
  if uri = !active_page.url || not (page_has_service_url ())
  then enter_anchor fragment

let () =
  Lwt.async (fun () ->
      let* () = Client_core.wait_load_end () in
      Logs.debug ~src:section_page (fun fmt ->
          fmt "revisit_wrapper: replaceState"
      );
      Mod_dom.refreshDocumentScroll ();
      (* The program may have displayed another page already *)
      if not !history_state_set
      then
        set_entry_state !active_page.page_id
          (Js.to_string Dom_html.window##.location##.href);
      Lwt.return_unit
  );
  Dom_html.window##.onpopstate
  := Dom_html.handler (fun event ->
      Logs.debug ~src:section_page (fun fmt -> fmt "revisit_wrapper: onpopstate");
      Js.Opt.case
        ((Js.Unsafe.coerce event)##.state : _ Js.opt)
        on_entry_without_state
        (fun saved_state ->
          match read_history_state saved_state with
          | Some (state_id, full_uri) -> revisit_wrapper full_uri state_id
          | None -> (* Created by the program *) ()
        );
      Js._false
  )

let () =
  Unwrap.register_unwrapper'
    (Unwrap.id_of_int Common_base.client_value_unwrap_id_int)
    unwrap_client_value;
  Unwrap.register_unwrapper
    (Unwrap.id_of_int Runtime.tyxml_unwrap_id_int)
    unwrap_tyxml;
  Unwrap.register_unwrapper
    (Unwrap.id_of_int Common_base.global_data_unwrap_id_int)
    unwrap_global_data;
  Unwrap.register_unwrapper
    (Unwrap.id_of_int Common_base.server_function_unwrap_id_int)
    (fun (service, _) ->
      (* 2013-07-31 I make all RPC's absolute because otherwise
          it does not work with mobile apps.
          Is it a problem?
          -- Vincent *)
      call_ocaml_service ~absolute:true ~service ()
  )

let call_service = Client_call.call_service
let exit_to = Client_call.exit_to
let window_open = Client_call.window_open
let lock_request_handling = Request.lock
let unlock_request_handling = Request.unlock
let wait_load_end = Client_core.wait_load_end
let get_application_name = Process.get_application_name
let set_client_html_file = Common.set_client_html_file
let middleClick = Client_core.middleClick

type client_form_handler = Client_core.client_form_handler

module Additional_headers = Request.Additional_headers
module Page_status = Client_history.Page_status

let outside_page = Client_history.outside_page

module History = Client_history.History
