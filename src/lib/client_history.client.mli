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

(** Pages of the application, the navigation history, and the data
    associated to each state of the History API. Internal module. *)

open Js_of_ocaml

(** {2 History states} *)

type state = {template : string option; position : Mod_dom.position}
(** Data stored in the session storage for each state of the History
    API. *)

type state_id = {session_id : int; state_index : int  (** point in history *)}

type saved_state = state_id * string [@@deriving json]
(** The value of [history.state]: the state id and the URL. *)

val session_id : int
(** A random number identifying the current session of the browser
    tab. *)

val location : unit -> string * string option
(** The URL of the browser without its fragment, and the fragment *)

val next_state_id : unit -> state_id
(** A new state id in the current session *)

val history_state : state_id -> string -> Js.js_string Js.t Js.Opt.t
(** [history_state id uri] is the [history.state] value of the page with
    state [id] at [uri]. *)

val read_history_state : 'a Js.t -> saved_state option
(** [None] if this value of [history.state] was not made by [history_state] *)

val set_entry_state : state_id -> string -> unit
(** [set_entry_state id uri] sets the state of the current entry of the browser
    (see [history_state]). *)

val adopt_entry : state_id -> string -> state_id
(** [adopt_entry id uri] returns the state id of the page of the current entry of
    the browser, whose state is [(id, uri)]. If it comes from a former session,
    before the document was loaded again, the entry gets a new state. *)

val get_state : state_id -> string option -> state option
(** [get_state id fragment] reads the data of the entry of the page [id] with
    this fragment from the session storage. *)

val update_state : unit -> unit
(** Saves the template and the scroll position of the active page in
    the session storage. *)

(** {2 Pages} *)

val section_page : Logs.src

(** See {!Client.Page_status}. *)
module Page_status : sig
  type t = Generating | Active | Cached | Dead

  val signal : unit -> t React.S.t

  module Events : sig
    val active : unit -> unit React.E.t
    val cached : unit -> unit React.E.t
    val dead : unit -> unit React.E.t
    val inactive : unit -> unit React.E.t
  end

  val onactive :
    ?now:bool -> ?once:bool -> ?stop:unit React.E.t -> (unit -> unit) -> unit

  val oncached : ?once:bool -> ?stop:unit React.E.t -> (unit -> unit) -> unit
  val ondead : ?stop:unit React.E.t -> (unit -> unit) -> unit
  val oninactive : ?once:bool -> ?stop:unit React.E.t -> (unit -> unit) -> unit

  val while_active :
    ?now:bool -> ?stop:unit React.E.t -> (unit -> unit Lwt.t) -> unit
end

type visit
(** A navigation, from the request of a new page until this page is displayed. A
    redirection continues the same visit. *)

val visit_entry : state_id -> visit
(** To call when the browser goes to another entry (popstate event), with the
    state id of its page *)

val is_current : visit -> bool
(** [false] if the page of the visit must not be displayed: since then, the
    browser went to another entry, or the page of a later visit is displayed. A
    page that replaces another one can only be displayed in the same entry. *)

type reload_function = unit -> unit -> Service.result Lwt.t

type page =
  { page_unique_id : int
  ; page_id : state_id
  ; mutable url : string  (** Without fragment *)
  ; mutable fragment : string option
        (** The one of the current entry, if the page is displayed *)
  ; page_status : Page_status.t React.S.t
  ; mutable previous_page : int option
  ; set_page_status : ?step:React.step -> Page_status.t -> unit
  ; mutable dom : Dom_html.bodyElement Js.t option
        (** The DOM of the page, when it is cached *)
  ; mutable reload_function : reload_function option
        (** Generates the page again, for [url] *)
  ; mutable other_entries : (string * reload_function option) list
        (** The other entries of the browser's history with the same state id
            (see [keep_entry]): their URL and their reload function. The URL of
            an entry that was replaced can remain. *)
  ; mutable visit : visit option  (** While the page is being generated *)
  ; mutable handlers : unit React.E.t list
        (** The handlers given to {!Page_status}, until the page is dead *)
  ; mutable dropped : bool
        (** It must not be displayed: see [unless_superseded] *)
  }

val active_page : page ref
(** The page being displayed. *)

val set_active_page : ?before_active:(unit -> unit) -> page -> unit
(** Makes a page the active one, and retires the previous one.
    [before_active] runs in between: after the handlers of the previous page
    for its end of activity, and before the ones of the new page. If it
    displays another page, the first one does not become active. *)

val get_this_page : unit -> page
(** The page in whose context the code runs: the one it is generating, or that
    has started its thread. The active page if there is none. *)

val with_new_page :
     ?old_page:page
  -> ?visit:visit
  -> replace:bool
  -> unit
  -> (unit -> 'a Lwt.t)
  -> 'a Lwt.t
(** [with_new_page ~replace () f] runs [f] in the context of a new page,
    which [get_this_page] returns. If [f] does not display it, the page is then
    [Dead]. [visit] is [new_visit ~replace] by default. *)

val new_visit : replace:bool -> visit
(** The visit of a new page, which replaces the current one if [replace] is
    [true]. To call as soon as the user asks for the page, if [with_new_page] is
    called later. *)

val for_current_entry : visit -> visit
(** The same visit, for a page that replaces the current one *)

val unless_superseded : ?drop:bool -> (unit -> unit Lwt.t) -> unit Lwt.t
(** Runs a function that displays [get_this_page ()], unless its visit is not
    the current one anymore. The page is then [dropped], except with
    [~drop:false]: for a redirection or an action. *)

val is_superseded : page -> bool

val same_navigation : page -> page -> bool
(** Whether one of these pages, still being generated, is asked for by the other
    one: by a redirection, or because its handler calls [change_page]. *)

val is_left : page -> bool
(** Whether the page is neither displayed nor being generated: the user has gone
    to another page. *)

val set_entry : replace:bool -> unit
(** To call when [get_this_page ()] gets a new entry in the browser's history,
    or replaces the current one *)

val keep_entry : page -> unit
(** To call before the URL of a page changes, if its current entry stays in the
    browser's history *)

val entry_reload_function : page -> string -> reload_function option
(** The function that generates again the page of an entry, given by its URL *)

val set_displayed_entry : page -> string -> unit
(** To call when a page is displayed again for one of its entries, given by its
    URL *)

val with_page : page -> (unit -> 'a) -> 'a
(** Runs a function, and the threads that it starts, in the context of a page. *)

val outside_page : (unit -> 'a) -> 'a
(** Runs a function, and the threads that it starts, outside of any page: each
    time, they apply to the page then active. *)

val advance_page : ?before_active:(unit -> unit) -> unit -> unit
(** Makes the page being generated the active one, and adds it to the
    history, or replaces the page with the same state index. See
    [set_active_page] for [before_active]. *)

(** {2 History} *)

module History : sig
  val find_by_state_index : int -> page option

  val replace : page -> unit
  (** Replaces the page with the same state index. The new page, whose URL must
      be set, gets its other entries. *)

  val past : unit -> string list
  val future : unit -> string list

  val max_num_doms : int option ref
  (** The maximum number of pages whose DOM is kept in the cache. No limit
      with [None]. *)

  val garbage_collect_doms : unit -> unit
  (** Keeps in the cache the [max_num_doms] DOMs nearest to the active page,
      and removes the other ones. *)
end
