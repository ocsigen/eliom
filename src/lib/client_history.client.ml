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

open Js_of_ocaml
open Lib

let section = Client_core.section

(* == Associate data to state of the History API.

   We store an 'id' in the state, and store data in an association
   table in the session storage. This allows avoiding "replaceState"
   that has not a coherent behaviour between Chromium and Firefox
   (2012/03).

   Storing the scroll position in the state is not required with
   Chrome or Firefox: they automatically store and restore the
   correct scrolling while browsing the history. However this
   behaviour in not required by the HTML5 specification (only
   suggested). *)

[@@@warning "-39"]

type state =
  { (* TODO store cookies_info in state... *)
    template : string option
  ; position : Mod_dom.position
  }
[@@deriving json]

type state_id = {session_id : int; state_index : int (* point in history *)}
[@@deriving json]

type saved_state = state_id * string [@@deriving json]

[@@@warning "+39"]

let random_int =
  if
    Js.Optdef.test Js.Unsafe.global##.crypto
    && Js.Optdef.test Js.Unsafe.global##.crypto##.getRandomValues
  then
    fun () ->
      let a =
        Js.Unsafe.global##.crypto##(getRandomValues
                                      (new%js Typed_array.int16Array 2)
                                   )
      in
      (Typed_array.unsafe_get a 0 lsl 16) lor Typed_array.unsafe_get a 1
  else fun () -> truncate (4294967296. *. Js.to_float Js.math##random)

let section_page = Logs.Src.create "eliom:client:page"

(* The history.state value of the page [page_id] at [uri] *)
let history_state page_id uri =
  Js.Opt.return (Js.string (to_json ~typ:[%json: saved_state] (page_id, uri)))

(* The program can put anything there with the History API: [of_json] would not
   check it. *)
let read_history_state state =
  if Js.to_string (Js.typeof state) = "string"
  then
    match
      Deriving_Json.from_string [%json: saved_state]
        (Js.to_string (Js.Unsafe.coerce state))
    with
    | saved_state -> Some saved_state
    | exception Failure _ -> None
  else None

module Page_status_t = struct
  type t = Generating | Active | Cached | Dead

  let to_string st =
    match st with
    | Generating -> "Generating"
    | Active -> "Active"
    | Cached -> "Cached"
    | Dead -> "Dead"
end

(* An entry of the browser's history, with the state id of its page. Two entries
   can have the same state id: compare them with ==. *)
type entry = {mutable id : state_id}

(* For a page of an entry of the history: [state_id], the one of this page. A new
   page has no [entry] before it is added to the history. *)
type visit =
  {number : int; state_id : state_id option; mutable entry : entry option}

let new_visit_number =
  let last = ref 0 in
  fun () -> incr last; !last

type reload_function = unit -> unit -> Service.result Lwt.t

type page =
  { page_unique_id : int
  ; page_id : state_id
  ; mutable url : string
  ; mutable fragment : string option
  ; page_status : Page_status_t.t React.S.t
  ; mutable previous_page : int option
  ; set_page_status : ?step:React.step -> Page_status_t.t -> unit
  ; mutable dom : Dom_html.bodyElement Js.t option
  ; mutable reload_function : reload_function option
  ; mutable other_entries : (string * reload_function option) list
  ; mutable visit : visit option
  ; mutable handlers : unit React.E.t list
  ; mutable dropped : bool
  }

let string_of_page p =
  Printf.sprintf "%d/%d %s %s %d %b" p.page_unique_id p.page_id.state_index
    p.url
    (Page_status_t.to_string @@ React.S.value p.page_status)
    (Option.value p.previous_page ~default:0)
    (Option.is_some p.dom)

(* An error in a handler must not stop the other ones, nor the page change *)
let protect f = try f () with exn -> !Lwt.async_exception_hook exn

let set_page_status p st =
  Logs.debug ~src:section_page (fun fmt ->
      fmt "Set page status %d/%d: %s" p.page_unique_id p.page_id.state_index
        (Page_status_t.to_string st)
  );
  protect (fun () -> p.set_page_status st);
  (* The history keeps the dead pages, but not what the handlers use, such as
     the nodes of the page *)
  if st = Dead then p.handlers <- []

let retire_page p =
  set_page_status p @@ match p.dom with Some _ -> Cached | None -> Dead

let session_id = random_int ()

let next_state_id =
  let last = ref 0 in
  fun () ->
    incr last;
    {session_id; state_index = !last}

let last_page_id = ref (-1)

let location () =
  Url.split_fragment (Js.to_string Dom_html.window##.location##.href)

let mk_page ?(state_id = next_state_id ()) ?url ?previous_page ?visit ~status ()
    =
  incr last_page_id;
  Logs.debug ~src:section_page (fun fmt ->
      fmt "Create page %d/%d" !last_page_id state_id.state_index
  );
  let page_status, set_page_status = React.S.create status in
  (* protect page_status from React.S.stop ~strong:true *)
  ignore @@ React.S.map (fun _ -> ()) page_status;
  let location, fragment = location () in
  { page_unique_id = !last_page_id
  ; page_id = state_id
  ; url = Option.value url ~default:location
  ; fragment
  ; page_status
  ; previous_page
  ; set_page_status
  ; dom = None
  ; reload_function = None
  ; other_entries = []
  ; visit
  ; handlers = []
  ; dropped = false
  }

let active_page = ref @@ mk_page ~status:Active ()

let discard p =
  p.dom <- None;
  (* The page displayed is active until [retire_page], and the one being
     generated can still be displayed: [with_new_page] decides *)
  if p != !active_page && React.S.value p.page_status <> Generating
  then set_page_status p Dead

let set_active_page ?(before_active = ignore) p =
  Logs.debug ~src:section_page (fun fmt ->
      fmt "Set active page %d/%d" p.page_unique_id p.page_id.state_index
  );
  retire_page !active_page;
  active_page := p;
  (* [before_active] can fail, or display another page *)
  Fun.protect before_active ~finally:(fun () ->
      if !active_page == p then set_page_status p Active
  )

(* This key serves as a hook to access the page the currently running code is
   generating. *)
let this_page : page Lwt.key = Lwt.new_key ()

let get_this_page () =
  match Lwt.get this_page with
  | Some p -> p
  | None ->
      Logs.debug ~src:section_page (fun fmt -> fmt "No page in context");
      !active_page

(* It is not the entry of the active page while the page of another one is being
   generated. *)
let current_entry = ref {id = !active_page.page_id}

(* The visits with a smaller number are superseded *)
let first_current_visit = ref 0
let supersede_before visit = first_current_visit := visit.number

let is_current visit =
  visit.number >= !first_current_visit
  && Option.fold visit.entry ~none:true ~some:(( == ) !current_entry)

let for_current_entry visit =
  {visit with state_id = Some !current_entry.id; entry = Some !current_entry}

let new_page_visit () =
  {number = new_visit_number (); state_id = None; entry = None}

let visit_entry state_id =
  current_entry := {id = state_id};
  let visit = for_current_entry (new_page_visit ()) in
  supersede_before visit; visit

let set_entry ~replace =
  let page = get_this_page () in
  let previous = !current_entry.id in
  if replace
  then !current_entry.id <- page.page_id
  else (
    if page.page_id <> previous
    then page.previous_page <- Some previous.state_index;
    current_entry := {id = page.page_id}
  );
  Option.iter
    (fun visit ->
      supersede_before visit;
      visit.entry <- Some !current_entry
    )
    page.visit

(* All the entries of [page], the one it displays first *)
let entries page =
  (page.url, page.reload_function)
  :: List.remove_assoc page.url page.other_entries

let keep_entry page = page.other_entries <- entries page

let entry_reload_function page url =
  Option.join (List.assoc_opt url (entries page))

let set_displayed_entry page url =
  let reload_function = entry_reload_function page url in
  keep_entry page;
  page.url <- url;
  page.reload_function <- reload_function

let is_superseded page =
  match page.visit with Some visit -> not (is_current visit) | None -> false

let same_navigation page page' =
  match page.visit, page'.visit with
  | Some visit, Some visit' -> visit.number = visit'.number
  | _ -> false

let is_left page =
  page != !active_page && React.S.value page.page_status <> Generating

let this_page_is_superseded () = is_superseded (get_this_page ())

(* Request cannot depend on this module: cycle through Mod_dom *)
let () = Request.is_superseded := this_page_is_superseded

let unless_superseded ?(drop = true) f =
  let page = get_this_page () in
  if is_superseded page
  then (
    if drop then page.dropped <- true;
    Lwt.return_unit
  )
  else f ()

let new_visit ~replace =
  let page = get_this_page () in
  match page.visit with
  | Some visit when React.S.value page.page_status = Generating ->
      (* A redirection, for example: it is not a later choice of the user *)
      if not replace
      then {visit with state_id = None; entry = None}
      else if Option.is_some visit.state_id
      then visit
      else for_current_entry visit
  | Some _ | None ->
      let visit = new_page_visit () in
      if replace then for_current_entry visit else visit

let with_page page f = Lwt.with_value this_page (Some page) f
let outside_page f = Lwt.with_value this_page None f

let with_new_page ?old_page ?visit ~replace () f =
  let visit =
    match visit with Some visit -> visit | None -> new_visit ~replace
  in
  let url, previous_page =
    match old_page with
    | Some o -> Some o.url, o.previous_page
    | None -> None, None
  in
  let page =
    mk_page ?state_id:visit.state_id ?url ?previous_page ~visit
      ~status:Generating ()
  in
  Lwt.finalize
    (fun () ->
      Lwt.catch
        (fun () -> with_page page f)
        (fun exn ->
          if is_superseded page then page.dropped <- true;
          Lwt.reraise exn
        )
    )
    (fun () ->
      page.visit <- None;
      (* Another page is displayed instead *)
      if React.S.value page.page_status = Generating
      then set_page_status page Dead;
      Lwt.return_unit
    )

module Page_status = struct
  include Page_status_t

  let signal () =
    let p = get_this_page () in
    p.page_status

  module Events = struct
    let changes () = React.S.changes (signal ())

    let active () =
      changes () |> React.E.fmap @@ function Active -> Some () | _ -> None

    let cached () =
      changes () |> React.E.fmap @@ function Cached -> Some () | _ -> None

    let dead () =
      changes () |> React.E.fmap @@ function Dead -> Some () | _ -> None

    let inactive () =
      React.S.diff (fun status previous -> previous, status) (signal ())
      |> React.E.fmap @@ function
         | Active, (Cached | Dead) -> Some ()
         | _ -> None
  end

  let maybe_just_once ~once e = if once then React.E.once e else e
  let on_event action = React.E.map (fun () -> protect action)

  (* React keeps only weak references to the events *)
  let keep_handler e =
    let page = get_this_page () in
    if React.S.value page.page_status <> Dead
    then page.handlers <- e :: page.handlers

  let stop_event ?(stop = React.E.never) e =
    keep_handler e;
    Dom_reference.retain_generic e
      ~keep:(React.E.map (fun () -> React.E.stop ~strong:true e) stop)

  let onactive ?(now = true) ?(once = false) ?stop action =
    let on_active () =
      stop_event ?stop @@ on_event action @@ maybe_just_once ~once
      @@ Events.active ()
    in
    if now && React.S.value (signal ()) = Active
    then (
      protect action;
      if not once then on_active ()
    )
    else on_active ()

  let oncached ?(once = false) ?stop action =
    stop_event ?stop @@ on_event action @@ maybe_just_once ~once
    @@ Events.cached ()

  let ondead ?stop action =
    if React.S.value (signal ()) = Dead
    then protect action
    else stop_event ?stop @@ on_event action (Events.dead ())

  let oninactive ?(once = false) ?stop action =
    stop_event ?stop @@ on_event action @@ maybe_just_once ~once
    @@ Events.inactive ()

  let while_active ?now ?(stop = React.E.never) action =
    let thread = ref Lwt.return_unit in
    onactive ?now ~stop (fun () -> thread := action ());
    oninactive ~stop (fun () -> Lwt.cancel !thread);
    keep_handler (React.E.map (fun () -> Lwt.cancel !thread) stop)
end

module History = struct
  let section = Logs.Src.create "eliom:client:history"

  let get, set =
    let history = ref [!active_page] in
    let set h =
      Logs.debug ~src:section (fun fmt ->
          fmt "setting history:\n%s"
            (String.concat "\n" @@ List.map string_of_page !history)
      );
      history := h
    in
    (fun () -> !history), set

  let find_by_state_index i =
    try Some (List.find (fun p -> p.page_id.state_index = i) (get ()))
    with Not_found -> None

  let split_rev_past_future index =
    let rec loop past = function
      | [] -> past, []
      | x :: future when x.page_id.state_index = index -> x :: past, future
      | x :: l -> loop (x :: past) l
    in
    loop [] (get ())

  let advance n =
    let new_history, future =
      match n.previous_page with
      | None -> get (), []
      | Some pp ->
          let rev_past, future = split_rev_past_future pp in
          List.rev (n :: rev_past), future
    in
    List.iter discard future; set new_history

  let replace n =
    let maybe_replace p =
      if p != n && p.page_id.state_index = n.page_id.state_index
      then (
        n.other_entries <- List.remove_assoc n.url (entries p);
        discard p;
        n
      )
      else p
    in
    set @@ List.map maybe_replace @@ get ()

  let past () =
    let index = !active_page.page_id.state_index in
    let rev_past, _ = split_rev_past_future index in
    List.map (fun p -> p.url)
    @@ match rev_past with _present :: past -> past | [] -> []

  let future () =
    let index = !active_page.page_id.state_index in
    let _, future = split_rev_past_future index in
    List.map (fun p -> p.url) future

  let max_num_doms = ref None

  let garbage_collect_doms () =
    match !max_num_doms with
    | None -> ()
    | Some max_num_doms ->
        let interleave l r =
          let take_from_l = ref false in
          let alternate _ _ =
            take_from_l := not !take_from_l;
            if !take_from_l then -1 else 1
          in
          List.merge alternate l r
        in
        let rev_past, future =
          split_rev_past_future !active_page.page_id.state_index
        in
        let pages_ordered_by_distance_from_present =
          interleave rev_past future
        in
        let num_doms = ref 0 in
        let maybe_delete_dom p =
          match p.dom with
          | None -> ()
          | Some _ ->
              num_doms := !num_doms + 1;
              if !num_doms > max_num_doms then discard p
        in
        List.iter maybe_delete_dom pages_ordered_by_distance_from_present
end

let advance_page ?(before_active = ignore) () =
  let new_page = get_this_page () in
  if new_page == !active_page
  then before_active ()
  else (
    ( match History.find_by_state_index new_page.page_id.state_index with
    | Some old_page ->
        new_page.previous_page <- old_page.previous_page;
        History.replace new_page
    | None ->
        if Option.is_none new_page.previous_page
        then new_page.previous_page <- Some !active_page.page_id.state_index;
        History.advance new_page
    );
    set_active_page ~before_active new_page
  )

(* The entries of the anchors of a page have the state id of the page. Each one
   has its own scroll position. *)
let state_key {session_id; state_index} fragment =
  Js.string
    (Printf.sprintf "state_history_%x_%x%s" session_id state_index
       (Option.fold fragment ~none:"" ~some:(( ^ ) "#"))
    )

let get_state state_id fragment : state option =
  Js.Opt.case
    (Js.Optdef.case
       Dom_html.window##.sessionStorage
       (fun () ->
         (* Session storage is available wherever the History API
             is. *)
         raise_error ~section "sessionStorage not available"
       )
       (fun s -> s##(getItem (state_key state_id fragment)))
    )
    (fun () -> None)
    (fun s -> Some (of_json ~typ:[%json: state] (Js.to_string s)))

let set_state i fragment (v : state) =
  Js.Optdef.case
    Dom_html.window##.sessionStorage
    (fun () -> ())
    (fun s ->
      s##(setItem (state_key i fragment)
            (Js.string (to_json ~typ:[%json: state] v))
         )
    )

let set_entry_state page_id uri =
  Dom_html.window##.history##(replaceState
                                (history_state page_id uri)
                                (Js.string "") Js.null
                             )

(* When the document is loaded again, a new session starts, but the browser keeps
   the entries of the former ones. Two sessions can use the same index, so a page
   gets a new id: the same one for all its entries. *)
let new_ids : (state_id * string, state_id) Hashtbl.t = Hashtbl.create 8

let new_id entry_id uri =
  match Hashtbl.find_opt new_ids (entry_id, uri) with
  | Some id -> id
  | None ->
      let id = next_state_id () in
      Hashtbl.add new_ids (entry_id, uri) id;
      id

let adopt_entry entry_id full_uri =
  if entry_id.session_id = session_id
  then entry_id
  else
    let uri, fragment = Url.split_fragment full_uri in
    let id = new_id entry_id uri in
    Option.iter (set_state id fragment) (get_state entry_id fragment);
    set_entry_state id full_uri;
    id

(* The entry where the document is loaded *)
let () =
  let {page_id; url; _} = !active_page in
  Option.iter
    (fun (entry_id, _) -> Hashtbl.add new_ids (entry_id, url) page_id)
    (read_history_state (Js.Unsafe.coerce Dom_html.window##.history)##.state)

let update_state () =
  set_state !active_page.page_id !active_page.fragment
    { template = Request_info.get_request_template ()
    ; position = Mod_dom.getDocumentScroll ()
    }
