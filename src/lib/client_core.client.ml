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
open Js_of_ocaml
open Lib
module Xml = Content_core.Xml

(* Logs *)
let section = Logs.Src.create "eliom:client"

(* == Auxiliaries *)

(* A buffer of elements: [get] returns them in the order they were added,
   [flush] also empties the buffer *)
type 'a buffer =
  {add : 'a -> unit; get : unit -> 'a list; flush : unit -> 'a list}

let create_buffer () =
  let elts = ref [] in
  let get () = List.rev !elts in
  { add = (fun x -> elts := x :: !elts)
  ; get
  ; flush =
      (fun () ->
        let res = get () in
        elts := [];
        res
      )
  }

(* == Closure *)

module Client_closure : sig
  val register : closure_id:string -> closure:(_ -> _) -> unit
  val find : closure_id:string -> poly -> poly
end = struct
  let client_closures = Jstable.create ()

  let register ~closure_id ~closure =
    Jstable.add client_closures (Js.string closure_id)
      (from_poly (to_poly closure))

  let find ~closure_id =
    Js.Optdef.get
      (Jstable.find client_closures (Js.string closure_id))
      (fun () -> raise Not_found)
end

module Client_value_registry : sig
  val find : instance_id:int -> poly option
  val initialize : Runtime.client_value_datum -> unit
end = struct
  let table = new%js Js.array_empty

  let find ~instance_id =
    if instance_id = 0
    then (* local client value *) None
    else Js.Optdef.to_option (Js.array_get table instance_id)

  let initialize {Runtime.closure_id; args; value = server_value} =
    let closure =
      try Client_closure.find ~closure_id
      with Not_found ->
        let pos =
          match Runtime.Client_value_server_repr.loc server_value with
          | None -> ""
          | Some p -> Printf.sprintf "(%s)" (Lib.pos_to_string p)
        in
        raise_error ~section
          "Client closure %s not found %s (is the module linked on the client?)"
          closure_id pos
    in
    let value = closure args in
    Unwrap.late_unwrap_value server_value value;
    (* Only register global client values *)
    let instance_id =
      Runtime.Client_value_server_repr.instance_id server_value
    in
    if instance_id <> 0 then Js.array_set table instance_id value
end

let middleClick ev =
  match Dom_html.taggedEvent ev with
  | Dom_html.MouseEvent ev ->
      Dom_html.buttonPressed ev = Dom_html.Middle_button
      || Js.to_bool ev##.ctrlKey
      || Js.to_bool ev##.shiftKey
      || Js.to_bool ev##.altKey
      || Js.to_bool ev##.metaKey
  | _ -> false

module Injection : sig
  val get : ?ident:string -> ?pos:pos -> name:string -> _

  val initialize :
    compilation_unit_id:string -> Client_value.injection_datum -> unit
end = struct
  let table = Jstable.create ()

  let get ?ident ?pos ~name =
    Logs.debug ~src:section (fun fmt -> fmt "Get injection %s" name);
    from_poly
      (Js.Optdef.get
         (Jstable.find table (Js.string name))
         (fun () ->
           let name =
             match ident, pos with
             | None, None -> Printf.sprintf "%s" name
             | None, Some pos ->
                 Printf.sprintf "%s at %s" name (Lib.pos_to_string pos)
             | Some i, None -> Printf.sprintf "%s (%s)" name i
             | Some i, Some pos ->
                 Printf.sprintf "%s (%s at %s)" name i (Lib.pos_to_string pos)
           in
           raise_error "Did not find injection %s%s" name
             ( if !Common.has_server
               then ""
               else
                 " (standalone mode: the page was not sent by an Eliom server)"
             )
         )
      )

  let initialize ~compilation_unit_id {Runtime.injection_id; injection_value; _}
      =
    Logs.debug ~src:section (fun fmt ->
        fmt "Initialize injection %d" injection_id
    );
    (* BBB One should assert that injection_value doesn't contain any
       value marked for late unwrapping. How to do this efficiently? *)
    Jstable.add table
      (Js.string (compilation_unit_id ^ string_of_int injection_id))
      injection_value
end

(* == Populating client values and injections by global data *)

type compilation_unit_global_data =
  { mutable server_section : Runtime.client_value_datum array list
  ; mutable client_section : Runtime.injection_datum array list
  }

let global_data = ref String_map.empty

let do_next_server_section_data ~compilation_unit_id =
  Logs.debug ~src:section (fun fmt ->
      fmt "Do next client value data section in compilation unit %s"
        compilation_unit_id
  );
  try
    let data = String_map.find compilation_unit_id !global_data in
    match data.server_section with
    | l :: r ->
        data.server_section <- r;
        Array.iter Client_value_registry.initialize l
    | [] ->
        raise_error ~section
          "Queue of client value data for compilation unit %s is empty (is it \
           linked on the server?)"
          compilation_unit_id
  with Not_found -> ()
(* Client-only compilation unit *)

let do_next_client_section_data ~compilation_unit_id =
  Logs.debug ~src:section (fun fmt ->
      fmt "Do next injection data section in compilation unit %s"
        compilation_unit_id
  );
  try
    let data = String_map.find compilation_unit_id !global_data in
    match data.client_section with
    | l :: r ->
        data.client_section <- r;
        Array.iter (fun i -> Injection.initialize ~compilation_unit_id i) l
    | [] ->
        raise_error ~section
          "Queue of injection data for compilation unit %s is empty (is it \
           linked on the server?)"
          compilation_unit_id
  with Not_found -> ()
(* Client-only compilation unit *)

(*******************************************************************************)

let register_unwrapped_elt, iter_unwrapped_elts, drop_unwrapped_elts =
  let suspended_nodes = ref [] in
  ( (fun elt -> suspended_nodes := elt :: !suspended_nodes)
  , (fun f -> List.iter f !suspended_nodes)
  , fun () -> suspended_nodes := [] )

(* == Process nodes
   (a.k.a. nodes with a unique Dom instance on each client process) *)

let register_process_node, find_process_node =
  let process_nodes : Dom.node Js.t Jstable.t = Jstable.create () in
  let find id =
    Logs.debug ~src:section (fun fmt ->
        fmt "Find process node %s" (Js.to_string id)
    );
    Jstable.find process_nodes id
  in
  let register id node =
    Logs.debug ~src:section (fun fmt ->
        fmt "Register process node %s" (Js.to_string id)
    );
    let node =
      if node##.nodeName##toLowerCase == Js.string "script"
      then
        (* We don't want to reexecute global scripts. *)
        (Dom_html.document##(createTextNode (Js.string "")) :> Dom.node Js.t)
      else node
    in
    Jstable.add process_nodes id node
  in
  register, find

let registered_process_node id = Js.Optdef.test (find_process_node id)

let getElementById id =
  Js.Optdef.case
    (find_process_node (Js.string id))
    (fun () ->
      Logs.warn ~src:section (fun fmt -> fmt "getElementById %s: Not_found" id);
      raise Not_found
    )
    (fun pnode -> pnode)

(* == Request nodes
   (a.k.a. nodes with a unique Dom instance in the current request) *)

let register_request_node, find_request_node, reset_request_nodes =
  let request_nodes : Dom.node Js.t Jstable.t ref = ref (Jstable.create ()) in
  let find id = Jstable.find !request_nodes id in
  let register id node =
    Logs.debug ~src:section (fun fmt ->
        fmt "Register request node %s" (Js.to_string id)
    );
    Jstable.add !request_nodes id node
  in
  let reset () =
    Logs.debug ~src:section (fun fmt -> fmt "Reset request nodes");
    drop_unwrapped_elts ();
    request_nodes := Jstable.create ()
  in
  register, find, reset

(** [with_request_nodes f] runs [f], which initialises the data of a page or of
   an answer, then forces the unwrapped elements and resets the request nodes:
   the table must be empty when the next ones are unwrapped.
   If there is an error, only the elements whose node already exists are forced,
   which cannot fail. The other ones are dropped, and created only if the
   program uses them: otherwise, the next page or answer would fail too. *)
let with_request_nodes f =
  let force_all () =
    Logs.debug ~src:section (fun fmt -> fmt "Force unwrapped elements");
    iter_unwrapped_elts Xml.force_lazy
  and force_known () =
    iter_unwrapped_elts (fun elt ->
        match Xml.get_node_id elt with
        | Xml.RequestId id
          when Js.Optdef.test (find_request_node (Js.bytestring id)) ->
            Xml.force_lazy elt
        | _ -> ()
    )
  in
  Fun.protect ~finally:reset_request_nodes (fun () ->
      try
        let res = f () in
        force_all (); res
      with exn ->
        (* The threads already started can still use the nodes of the page *)
        force_known (); raise exn
  )

(* == Organize the phase of loading or change_page

   In the following functions, onload referrers the initial loading phase
   *and* to the change_page phase
   *and* to the loading phase after caml services (added 2016-03 --V). *)

let load_mutex = Lwt_mutex.create ()
let _ = ignore (Lwt_mutex.lock load_mutex)

(** [with_load_mutex f] takes [load_mutex] and runs [f unlock]. [f] calls
   [unlock] once the page is in place, before running the load callbacks.
   Otherwise, the mutex is released at the end of [f]. *)
let with_load_mutex f =
  let* () = Lwt_mutex.lock load_mutex in
  let locked = ref true in
  let unlock () =
    if !locked
    then (
      locked := false;
      Lwt_mutex.unlock load_mutex
    )
  in
  Lwt.finalize (fun () -> f unlock) (fun () -> unlock (); Lwt.return_unit)

let in_onload, broadcast_load_end, wait_load_end, set_loading_phase =
  let loading_phase = ref true in
  let load_end = Lwt_condition.create () in
  let set () = loading_phase := true in
  let in_onload () = !loading_phase in
  let broadcast_load_end () =
    loading_phase := false;
    Lwt_condition.broadcast load_end ()
  in
  let wait_load_end () =
    if !loading_phase then Lwt_condition.wait load_end else Lwt.return_unit
  in
  in_onload, broadcast_load_end, wait_load_end, set

(* == Helper's functions for Eliom's event handler.

   Allow conversion of Xml.event_handler to javascript closure and
   their registration in Dom node.
*)

(* forward declaration... *)
let change_page_uri_ :
    (?cookies_info:Runtime.RawXML.cookie_info -> ?tmpl:string -> string -> unit)
    ref =
  ref (fun ?cookies_info:_ ?tmpl:_ _href -> assert false)

let change_page_get_form_ :
    (   ?cookies_info:Runtime.RawXML.cookie_info
     -> ?tmpl:string
     -> ?submitter:Dom_html.element Js.t
     -> Dom_html.formElement Js.t
     -> string
     -> unit
    )
    ref =
  ref (fun ?cookies_info:_ ?tmpl:_ ?submitter:_ _form _href -> assert false)

let change_page_post_form_ =
  ref (fun ?cookies_info:_ ?tmpl:_ ?submitter:_ _form _href -> assert false)

type client_form_handler = Dom_html.event Js.t -> bool Lwt.t

(* Whether [https] asks for another protocol than the one of the current page *)
let changes_protocol https =
  match https with Some https -> https <> Request_info.ssl_ | None -> false

let raw_a_handler node cookies_info tmpl ev =
  let href = (Js.Unsafe.coerce node : Dom_html.anchorElement Js.t)##.href in
  let https = Url.get_ssl (Js.to_string href) in
  (* Returns true when the default link behaviour is to be kept: *)
  middleClick ev
  || ((not !Common.is_client_app) && changes_protocol https)
  ||
  ( (* If a link is clicked, we do not want to continue propagation
       (for example if the link is in a wider clickable area)  *)
    Dom_html.stopPropagation ev;
    !change_page_uri_ ?cookies_info ?tmpl (Js.to_string href);
    false
  )

let raw_form_handler form kind cookies_info tmpl ev client_form_handler =
  let action = Js.to_string form##.action in
  let https = Url.get_ssl action in
  let change_page_form =
    match kind with
    | `Form_get -> !change_page_get_form_
    | `Form_post -> !change_page_post_form_
  in
  let submitter = Request.submitter ev in
  (* A submitter can send the form to another URL, or in another way,
     than the form says. Eliom does not know the service behind it, so
     it lets the browser submit the form, except in a client application,
     which the browser would leave. *)
  let overrides_form =
    match submitter with
    | None -> false
    | Some submitter ->
        List.exists
          (fun attribute ->
            Js.to_bool (submitter##hasAttribute (Js.string attribute))
          )
          ["formaction"; "formmethod"; "formenctype"; "formtarget"]
  in
  let f () =
    if overrides_form
    then
      Logs.warn ~src:section (fun fmt ->
          fmt
            "the formaction, formmethod, formenctype and formtarget attributes \
             of a button are ignored in a client application"
      );
    Lwt.async @@ fun () ->
    let* b = client_form_handler ev in
    if not b then change_page_form ?cookies_info ?tmpl ?submitter form action;
    Lwt.return_unit
  in
  ((not !Common.is_client_app) && (changes_protocol https || overrides_form))
  || (f (); false)

let raw_event_handler value =
  let handler =
    (*XXX???*)
    (Lib.from_poly (Lib.to_poly value) : #Dom_html.event Js.t -> unit)
  in
  fun ev -> try handler ev; true with Client_value.False -> false

let closure_name_prefix = Runtime.RawXML.closure_name_prefix
let closure_name_prefix_len = String.length closure_name_prefix

let reify_caml_event name node ce =
  match ce with
  | Xml.CE_call_service None -> name, `Other (fun _ -> true)
  | Xml.CE_call_service (Some (`A, cookies_info, tmpl, _)) ->
      ( name
      , `Other
          (fun ev ->
            let node =
              Js.Opt.get (Dom_html.CoerceTo.a node) (fun () ->
                  raise_error ~section "not an anchor element"
              )
            in
            raw_a_handler node cookies_info tmpl ev
          ) )
  | Xml.CE_call_service
      (Some (((`Form_get | `Form_post) as kind), cookies_info, tmpl, client_hdlr)
      ) ->
      ( name
      , `Other
          (fun ev ->
            let form =
              Js.Opt.get (Dom_html.CoerceTo.form node) (fun () ->
                  raise_error ~section "not a form element"
              )
            in
            raw_form_handler form kind cookies_info tmpl ev
              (Lib.from_poly client_hdlr : client_form_handler)
          ) )
  | Xml.CE_client_closure f ->
      name, `Other (fun ev -> try f ev; true with Client_value.False -> false)
  | Xml.CE_client_closure_keyboard f ->
      ( name
      , `Keyboard (fun ev -> try f ev; true with Client_value.False -> false) )
  | Xml.CE_client_closure_touch f ->
      name, `Touch (fun ev -> try f ev; true with Client_value.False -> false)
  | Xml.CE_client_closure_mouse f ->
      name, `Mouse (fun ev -> try f ev; true with Client_value.False -> false)
  | Xml.CE_registered_closure (_, cv) ->
      let name =
        let len = String.length name in
        if
          len > closure_name_prefix_len
          && String.starts_with ~prefix:closure_name_prefix name
        then
          String.sub name closure_name_prefix_len (len - closure_name_prefix_len)
        else name
      in
      name, `Other (raw_event_handler cv)

let register_event_handler, flush_load_script =
  let {add; flush; _} = create_buffer () in
  let register node (name, ev) =
    match reify_caml_event name node ev with
    | "onload", `Other f -> add f
    | "onload", `Keyboard _ -> failwith "keyboard event handler for onload"
    | "onload", `Touch _ -> failwith "touch event handler for onload"
    | "onload", `Mouse _ -> failwith "mouse event handler for onload"
    | name, `Other f ->
        Js.Unsafe.set node (Js.bytestring name)
          (Dom_html.handler (fun ev -> Js.bool (f ev)))
    | name, `Keyboard f ->
        Js.Unsafe.set node (Js.bytestring name)
          (Dom_html.handler (fun ev -> Js.bool (f ev)))
    | name, `Touch f ->
        Js.Unsafe.set node (Js.bytestring name)
          (Dom_html.handler (fun ev -> Js.bool (f ev)))
    | name, `Mouse f ->
        Js.Unsafe.set node (Js.bytestring name)
          (Dom_html.handler (fun ev -> Js.bool (f ev)))
  in
  let flush () =
    let fs = flush () in
    let ev = Mod_dom.createEvent (Js.string "load") in
    ignore (List.for_all (fun f -> f ev) fs)
  in
  register, flush

let rebuild_attrib_val = function
  | Xml.AFloat f -> (Js.number_of_float f)##toString
  | Xml.AInt i -> (Js.number_of_float (float_of_int i))##toString
  | Xml.AStr s -> Js.string s
  | Xml.AStrL (Xml.Space, sl) -> Js.string (String.concat " " sl)
  | Xml.AStrL (Xml.Comma, sl) -> Js.string (String.concat "," sl)

let class_list_of_racontent = function
  | Xml.AStr s -> [s]
  | Xml.AStrL (_space, l) -> l
  | _ -> failwith "attribute class is not a string"

let class_list_of_racontent_o = function
  | Some c -> class_list_of_racontent c
  | None -> []

let rebuild_class_list ~current ~removed ~added =
  let keep s = not (List.mem s removed || List.mem s added) in
  added @ List.filter keep current

let rebuild_class_string ~current ~removed ~added =
  rebuild_class_list ~current ~removed ~added |> String.concat " " |> Js.string

(* html attributes and dom properties use different names
   **example**: maxlength vs maxLenght (case sensitive).
   - Before dom react, it was enough to set html attributes only as
   there were no update after creation.
   - Dom React may update attributes later.
   Html attrib changes are not taken into account if the corresponding
   Dom property is defined.
   **example**: updating html attribute `value` has no effect
   if the dom property `value` has be set by the user.

   =WE NEED TO SET DOM PROPERTIES=
   -Tyxml only gives us html attribute names and we can set them safely.
   -The name for dom properties is maybe different.
    We set it only if we find out that the property
    match_the_attribute_name / is_already_defined (get_prop).
*)

(* TODO: fix get_prop
   it only work when html attribute and dom property names correspond.
   find a way to get dom property name corresponding to html attribute
*)

let get_prop node name =
  if Js.Optdef.test (Js.Unsafe.get node name) then Some name else None

let iter_prop node name f =
  match get_prop node name with Some n -> f n | None -> ()

let iter_prop_protected node name f =
  match get_prop node name with
  | Some n -> (
    try f n with _ -> ()
  )
  | None -> ()

let space_re = Regexp.regexp " "

let current_classes node =
  let name = Js.string "class" in
  Js.Opt.case
    node##(getAttribute name)
    (fun () -> [])
    (fun s -> Js.to_string s |> Regexp.(split space_re))

let rebuild_reactive_class_rattrib node s =
  let name = Js.string "class" in
  let e = React.S.diff (fun v v' -> v', v) s
  and f (v, v') =
    let current = current_classes node
    and removed = class_list_of_racontent_o v
    and added = class_list_of_racontent_o v' in
    let s = rebuild_class_string ~current ~removed ~added in
    node##(setAttribute name s);
    iter_prop node name (fun name -> Js.Unsafe.set node name s)
  in
  f (None, React.S.value s);
  Dom_reference.retain node ~keep:(React.E.map f e)

let rec rebuild_rattrib node ra =
  match Xml.racontent ra with
  | Xml.RA a when Xml.aname ra = "class" ->
      let current = current_classes node
      and added = class_list_of_racontent a in
      let name = Js.string "class"
      and s = rebuild_class_string ~current ~removed:[] ~added in
      node##(setAttribute name s)
  | Xml.RA a ->
      let name = Js.string (Xml.aname ra) in
      let v = rebuild_attrib_val a in
      node##(setAttribute name v)
  | Xml.RAReact s when Xml.aname ra = "class" ->
      rebuild_reactive_class_rattrib node s
  | Xml.RAReact s ->
      let name = Js.string (Xml.aname ra) in
      Dom_reference.retain node
        ~keep:
          (React.S.map
             (function
               | None ->
                   node##(removeAttribute name);
                   iter_prop_protected node name (fun name ->
                       Js.Unsafe.set node name Js.null
                   )
               | Some v ->
                   let v = rebuild_attrib_val v in
                   node##(setAttribute name v);
                   iter_prop_protected node name (fun name ->
                       Js.Unsafe.set node name v
                   )
               )
             s
          )
  | Xml.RACamlEventHandler ev -> register_event_handler node (Xml.aname ra, ev)
  | Xml.RALazyStr s ->
      node##(setAttribute (Js.string (Xml.aname ra)) (Js.string s))
  | Xml.RALazyStrL (Xml.Space, l) ->
      node##(setAttribute
               (Js.string (Xml.aname ra))
               (Js.string (String.concat " " l))
            )
  | Xml.RALazyStrL (Xml.Comma, l) ->
      node##(setAttribute
               (Js.string (Xml.aname ra))
               (Js.string (String.concat "," l))
            )
  | Xml.RAClient (_, _, value) ->
      rebuild_rattrib node (Lib.from_poly (Lib.to_poly value) : Xml.attrib)

(* The value comes last: the browser fits the value of a range input to the
   minimum, maximum and step it knows at this time *)
let rebuild_input_rattribs node attribs =
  let is_value ra = Xml.aname ra = "value" in
  let value, others = List.partition is_value attribs in
  List.iter (rebuild_rattrib node) others;
  List.iter (rebuild_rattrib node) value

(* TODO: Registering a global "onunload" event handler breaks the
   'bfcache' mechanism of Firefox and Safari. We may try to use
   "pagehide" whenever this event exists. See:

   https://developer.mozilla.org/En/Using_Firefox_1.5_caching

   http://www.webkit.org/blog/516/webkit-page-cache-ii-the-unload-event/ *)

module ReactState : sig
  type t

  val start_signal : (t -> unit React.signal) -> Dom.node Js.t
  val change_dom : t -> Dom.node Js.t -> unit
end = struct
  (*
     ISSUE
     =====
     There is a conflict when many dom react are inside each other.

     let s_lvl1 = S.map (function
     | case1 -> ..
     | case2 -> let s_lvl2 = ... in R.node s_lvl2) ...
     in R.node s_lvl1

     both dom react will update the same dom element (call it `dom_elt`) and
     we have to prevent an (outdated) s_lvl2 signal
     to replace `dom_elt` (updated last by a s_lvl1 signal)

     SOLUTION
     ========
     - we associate to the dom element an array of the signals that may update it
     - when a dom element is updated, we transfer the signals to the appropriate
       element: outer dom react are moved to the new element while inner dom react
       are left to the old element.
  *)

  class type ['a, 'b] weakMap = object
    method set : 'a -> 'b -> unit Js.meth
    method get : 'a -> 'b Js.Optdef.t Js.meth
  end

  type t =
    {mutable node : Dom.node Js.t option; mutable signal : unit React.S.t option}
  [@@warning "-69"]

  let signals : (Dom.node Js.t, t array) weakMap Js.t =
    let weakMap = Js.Unsafe.global##._WeakMap in
    new%js weakMap

  let get_signals (elt : Dom.node Js.t) : t array =
    Js.Optdef.get (signals##get elt) (fun () -> [||])

  let set_signals (elt : Dom.node Js.t) (a : t array) = signals##set elt a

  let signal_index id a =
    let rec find_rec id a l i =
      assert (i < l);
      if id == a.(i) then i else find_rec id a l (i + 1)
    in
    find_rec id a (Array.length a) 0

  let start_signal f =
    let state = {node = None; signal = None} in
    state.signal <- Some (f state);
    match state.node with Some dom -> dom | None -> assert false

  let change_dom state dom =
    match state.node with
    | None ->
        state.node <- Some dom;
        set_signals dom (Array.append [|state|] (get_signals dom))
    | Some dom' ->
        let signals' = get_signals dom' in
        let i = signal_index state signals' in
        let signals = get_signals dom in
        set_signals dom'
          (Array.sub signals' (i + 1) (Array.length signals' - i - 1));
        let parent_signals = Array.sub signals' 0 (i + 1) in
        Array.iter (fun state -> state.node <- Some dom) parent_signals;
        set_signals dom (Array.append parent_signals signals);
        Js.Opt.case dom'##.parentNode
          (fun () -> (* no parent -> no replace needed *) ())
          (fun parent ->
            Js.Opt.iter (Dom.CoerceTo.element parent) (fun parent ->
                (* really update the dom *)
                ignore (Dom_html.element parent)##(replaceChild dom dom')
            )
          )
end

type content_ns = [`HTML5 | `SVG]

let svg_ns = Js.string "http://www.w3.org/2000/svg"

(* [parse_html ns parent s] parses the raw HTML [s] (from [Unsafe.data]) as
   the content of [parent], which gives the nodes the server would for markup
   allowed in [parent]: [s] stays text in a [script] or a [style], and gives
   SVG elements in an [svg].
   Without a parent, [s] is parsed in a [template], which accepts any element,
   or in an [svg]. A single node is returned as it is, several in a document
   fragment. Scripts in [s] run when they are inserted in the document. *)
let parse_html ns parent s =
  let context =
    match parent, ns with
    | Some parent, _ -> parent
    | None, `HTML5 ->
        ( Dom_html.document##(createElement (Js.string "template"))
          :> Dom.node Js.t
        )
    | None, `SVG ->
        ( Dom_html.document##(createElementNS svg_ns (Js.string "svg"))
          :> Dom.node Js.t
        )
  in
  let range = Dom_html.document##createRange in
  range##selectNodeContents context;
  let fragment = range##(createContextualFragment (Js.string s)) in
  match Js.Opt.to_option fragment##.firstChild with
  | None -> (Dom_html.document##(createTextNode (Js.string "")) :> Dom.node Js.t)
  | Some node when not (Js.Opt.test node##.nextSibling) -> node
  | Some _ -> (fragment :> Dom.node Js.t)

(* A document fragment is empty once inserted: Eliom cannot find its nodes
   again to update them, or to manipulate them as a D or global element. In a
   reactive list, they also shift the positions of the following children. *)
let tracked what (node : Dom.node Js.t) =
  ( match node##.nodeType with
  | Dom.DOCUMENT_FRAGMENT ->
      Logs.warn ~src:section (fun fmt ->
          fmt
            "Raw HTML with several top-level nodes used as %s: updates of \
             these nodes, or of the following children of a reactive list, are \
             lost. Wrap it in an element."
            what
      )
  | _ -> ()
  );
  node

let rec rebuild_node' ?parent ns elt =
  match Xml.get_node elt with
  | Xml.DomNode node ->
      (* assert (Xml.get_node_id node <> NoId); *)
      node
  | Xml.ReactChildren (node, elts) ->
      let dom = raw_rebuild_node ?parent ns node in
      Js_of_ocaml_tyxml.Tyxml_js.Util.update_children dom
        (ReactiveData.RList.map
           (fun elt ->
             tracked "a child of a reactive list"
               (rebuild_node' ~parent:dom ns elt)
           )
           elts
        );
      Xml.set_dom_node elt dom;
      dom
  | Xml.ReactNode signal ->
      let dom =
        ReactState.start_signal (fun state ->
            React.S.map
              (fun elt' ->
                let dom =
                  tracked "a reactive node" (rebuild_node' ?parent ns elt')
                in
                Xml.set_dom_node elt dom;
                ReactState.change_dom state dom
              )
              signal
        )
      in
      Xml.set_dom_node elt dom; dom
  | Xml.TyXMLNode raw_elt -> (
    match Xml.get_node_id elt with
    | Xml.NoId -> raw_rebuild_node ?parent ns raw_elt
    | Xml.RequestId _ ->
        (* Do not look in request_nodes hashtbl: such elements have
         been bind while unwrapping nodes. *)
        let node =
          tracked "a D element" (raw_rebuild_node ?parent ns raw_elt)
        in
        Xml.set_dom_node elt node; node
    | Xml.ProcessId id ->
        let id = Js.string id in
        Js.Optdef.case (find_process_node id)
          (fun () ->
            let node =
              tracked "a global element"
                (raw_rebuild_node ?parent ns (Xml.content elt))
            in
            register_process_node id node;
            node
          )
          (fun n -> (n :> Dom.node Js.t))
  )

and raw_rebuild_node ?parent ns = function
  | Xml.Empty | Xml.Comment _ ->
      (* FIXME *)
      (Dom_html.document##(createTextNode (Js.string "")) :> Dom.node Js.t)
  | Xml.EncodedPCDATA s -> parse_html ns parent s
  | Xml.PCDATA s ->
      (Dom_html.document##(createTextNode (Js.string s)) :> Dom.node Js.t)
  | Xml.Entity s ->
      let entity = Dom_html.decode_html_entities (Js.string ("&" ^ s ^ ";")) in
      (Dom_html.document##(createTextNode entity) :> Dom.node Js.t)
  | Xml.Leaf (name, attribs) ->
      let node = Dom_html.document##(createElement (Js.string name)) in
      if name = "input"
      then rebuild_input_rattribs node attribs
      else List.iter (rebuild_rattrib node) attribs;
      (node :> Dom.node Js.t)
  | Xml.Node (name, attribs, children) ->
      let ns = if name = "svg" then `SVG else ns in
      let node =
        match ns with
        | `HTML5 -> Dom_html.document##(createElement (Js.string name))
        | `SVG -> Dom_html.document##(createElementNS svg_ns (Js.string name))
      in
      List.iter (rebuild_rattrib node) attribs;
      let parent = (node :> Dom.node Js.t) in
      List.iter
        (fun c -> Dom.appendChild node (rebuild_node' ~parent ns c))
        children;
      (node :> Dom.node Js.t)

(* [is_before_initial_load] tests whether it is executed before the
   loading of the initial document, e.g. during the initialization of the
   (OCaml) module, i.e. before [Client_main.onload]. *)
let is_before_initial_load, set_initial_load =
  let before_load = ref true in
  (fun () -> !before_load), fun () -> before_load := false

let rebuild_node_ns ns context elt' =
  Logs.debug ~src:section (fun fmt ->
      fmt "Rebuild node %s (%s)"
        (Content_core.Xml.string_of_node_id (Xml.get_node_id elt'))
        context
  );
  if is_before_initial_load ()
  then (
    log_inspect (rebuild_node' ns elt');
    raise_error ~section
      "Cannot apply %s%s before the document is initially loaded@\n" context
      Xml.(
        match get_node_id elt' with
        | NoId -> " "
        | RequestId id -> " on request node " ^ id
        | ProcessId id -> " on global node " ^ id
      )
  );
  let node = Js.Unsafe.coerce (rebuild_node' ns elt') in
  flush_load_script (); node

let rebuild_node_svg context elt =
  let elt' = Content_core.Svg.F.toelt elt in
  rebuild_node_ns `SVG context elt'

(** The first argument describes the calling function (if any) in case
    of an error. *)
let rebuild_node context elt =
  let elt' = Content_core.Html.F.toelt elt in
  rebuild_node_ns `HTML5 context elt'

(******************************************************************************)

module Syntax_helpers = struct
  let register_client_closure closure_id closure =
    Client_closure.register ~closure_id ~closure

  let open_client_section compilation_unit_id =
    do_next_server_section_data ~compilation_unit_id;
    do_next_client_section_data ~compilation_unit_id

  let close_server_section compilation_unit_id =
    do_next_server_section_data ~compilation_unit_id

  let get_escaped_value = from_poly
  let get_injection ?ident ?pos name = Injection.get ?ident ?pos ~name
end
