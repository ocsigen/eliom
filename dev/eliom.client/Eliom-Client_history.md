# Module `Eliom.Client_history`

Pages of the application, the navigation history, and the data associated to each state of the History API. Internal module.

### History states

```ocaml
type state = {
  template : string option;
  position : Mod_dom.position;
}
```
Data stored in the session storage for each state of the History API.

```ocaml
type state_id = {
  session_id : int;
  state_index : int; (* point in history *)
}
```
```ocaml
type saved_state = state_id * string
```
The value of `history.state`: the state id and the URL.

```ocaml
val saved_state_of_json : Deriving_Json_lexer.lexbuf -> saved_state
```
```ocaml
val saved_state_to_json : Buffer.t -> saved_state -> unit
```
```ocaml
val saved_state_json : saved_state Deriving_Json.t
```
```ocaml
val session_id : int
```
A random number identifying the current session of the browser tab.

```ocaml
val location : unit -> string * string option
```
The URL of the browser without its fragment, and the fragment

```ocaml
val next_state_id : unit -> state_id
```
A new state id in the current session

```ocaml
val history_state : 
  state_id ->
  string ->
  Js_of_ocaml.Js.js_string Js_of_ocaml.Js.t Js_of_ocaml.Js.Opt.t
```
`history_state id uri` is the `history.state` value of the page with state `id` at `uri`.

```ocaml
val read_history_state : 'a Js_of_ocaml.Js.t -> saved_state option
```
`None` if this value of `history.state` was not made by `history_state`

```ocaml
val set_entry_state : state_id -> string -> unit
```
`set_entry_state id uri` sets the state of the current entry of the browser (see `history_state`).

```ocaml
val adopt_entry : state_id -> string -> state_id
```
`adopt_entry id uri` returns the state id of the page of the current entry of the browser, whose state is `(id, uri)`. If it comes from a former session, before the document was loaded again, the entry gets a new state.

```ocaml
val get_state : state_id -> string option -> state option
```
`get_state id fragment` reads the data of the entry of the page `id` with this fragment from the session storage.

```ocaml
val update_state : unit -> unit
```
Saves the template and the scroll position of the active page in the session storage.

### Pages

```ocaml
val section_page : Logs.src
```
```ocaml
module Page_status : sig ... end
```
See [`Client.Page_status`](./Eliom-Client-Page_status.md).

```ocaml
type visit
```
A navigation, from the request of a new page until this page is displayed. A redirection continues the same visit.

```ocaml
val visit_entry : state_id -> visit
```
To call when the browser goes to another entry (popstate event), with the state id of its page

```ocaml
val is_current : visit -> bool
```
`false` if the page of the visit must not be displayed: since then, the browser went to another entry, or the page of a later visit is displayed. A page that replaces another one can only be displayed in the same entry.

```ocaml
type reload_function = unit -> unit -> Service.result Lwt.t
```
```ocaml
type page = {
  page_unique_id : int;
  page_id : state_id;
  mutable url : string; (* Without fragment *)
  mutable fragment : string option; (* The one of the current entry, if the page is displayed *)
  page_status : Page_status.t React.S.t;
  mutable previous_page : int option;
  set_page_status : ?step:React.step -> Page_status.t -> unit;
  mutable dom : Js_of_ocaml.Dom_html.bodyElement Js_of_ocaml.Js.t option; (* The DOM of the page, when it is cached *)
  mutable reload_function : reload_function option; (* Generates the page again, for url *)
  mutable other_entries : (string * reload_function option) list; (* The other entries of the browser's history with the same state id (see keep_entry): their URL and their reload function. The URL of an entry that was replaced can remain. *)
  mutable visit : visit option; (* While the page is being generated *)
  mutable handlers : unit React.E.t list; (* The handlers given to Page_status, until the page is dead *)
  mutable dropped : bool; (* It must not be displayed: see unless_superseded *)
}
```
```ocaml
val active_page : page ref
```
The page being displayed.

```ocaml
val set_active_page : ?before_active:(unit -> unit) -> page -> unit
```
Makes a page the active one, and retires the previous one. `before_active` runs in between: after the handlers of the previous page for its end of activity, and before the ones of the new page. If it displays another page, the first one does not become active.

```ocaml
val get_this_page : unit -> page
```
The page in whose context the code runs: the one it is generating, or that has started its thread. The active page if there is none.

```ocaml
val with_new_page : 
  ?old_page:page ->
  ?visit:visit ->
  replace:bool ->
  unit ->
  (unit -> 'a Lwt.t) ->
  'a Lwt.t
```
`with_new_page ~replace () f` runs `f` in the context of a new page, which `get_this_page` returns. If `f` does not display it, the page is then `Dead`. `visit` is `new_visit ~replace` by default.

```ocaml
val new_visit : replace:bool -> visit
```
The visit of a new page, which replaces the current one if `replace` is `true`. To call as soon as the user asks for the page, if `with_new_page` is called later.

```ocaml
val for_current_entry : visit -> visit
```
The same visit, for a page that replaces the current one

```ocaml
val unless_superseded : ?drop:bool -> (unit -> unit Lwt.t) -> unit Lwt.t
```
Runs a function that displays `get_this_page ()`, unless its visit is not the current one anymore. The page is then `dropped`, except with `~drop:false`: for a redirection or an action.

```ocaml
val is_superseded : page -> bool
```
```ocaml
val same_navigation : page -> page -> bool
```
Whether one of these pages, still being generated, is asked for by the other one: by a redirection, or because its handler calls `change_page`.

```ocaml
val is_left : page -> bool
```
Whether the page is neither displayed nor being generated: the user has gone to another page.

```ocaml
val set_entry : replace:bool -> unit
```
To call when `get_this_page ()` gets a new entry in the browser's history, or replaces the current one

```ocaml
val keep_entry : page -> unit
```
To call before the URL of a page changes, if its current entry stays in the browser's history

```ocaml
val entry_reload_function : page -> string -> reload_function option
```
The function that generates again the page of an entry, given by its URL

```ocaml
val set_displayed_entry : page -> string -> unit
```
To call when a page is displayed again for one of its entries, given by its URL

```ocaml
val with_page : page -> (unit -> 'a) -> 'a
```
Runs a function, and the threads that it starts, in the context of a page.

```ocaml
val outside_page : (unit -> 'a) -> 'a
```
Runs a function, and the threads that it starts, outside of any page: each time, they apply to the page then active.

```ocaml
val advance_page : ?before_active:(unit -> unit) -> unit -> unit
```
Makes the page being generated the active one, and adds it to the history, or replaces the page with the same state index. See `set_active_page` for `before_active`.

### History

```ocaml
module History : sig ... end
```
