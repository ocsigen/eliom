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
val get_state : state_id -> state
```
Reads the data of a state from the session storage. Raises `Not_found` if there is none.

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
The generation of a page for an entry that the browser's history already contains: after a popstate event, or to replace a page. A redirection continues the same visit.

```ocaml
val visit_entry : state_id -> visit
```
To call when the browser goes to another entry (popstate event), with the state id of its page

```ocaml
val is_current : visit -> bool
```
`false` if the browser went to another entry since then, or if a later page is displayed in this entry: the page must not be displayed.

```ocaml
type page = {
  page_unique_id : int;
  page_id : state_id;
  mutable url : string;
  page_status : Page_status.t React.S.t;
  mutable previous_page : int option;
  set_page_status : ?step:React.step -> Page_status.t -> unit;
  mutable dom : Js_of_ocaml.Dom_html.bodyElement Js_of_ocaml.Js.t option; (* The DOM of the page, when it is cached *)
  mutable reload_function : (unit -> unit -> Service.result Lwt.t) option;
  mutable visit : visit option; (* While the page is being generated *)
  mutable handlers : unit React.E.t list; (* The handlers given to Page_status, until the page is dead *)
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
`with_new_page ~replace () f` runs `f` in the context of a new page, which `get_this_page` returns. If `f` does not display it, the page is then `Dead`. `visit` is for a page generated after a popstate event, or for another try of the same replacement. With `~replace:true`, it is `visit_to_replace ()` by default.

```ocaml
val visit_to_replace : unit -> visit
```
The visit of a page that replaces the current one

```ocaml
val unless_superseded : (unit -> unit Lwt.t) -> unit Lwt.t
```
Runs a function that displays `get_this_page ()`, unless its visit is not the current one anymore.

```ocaml
val is_superseded : page -> bool
```
```ocaml
val is_left : page -> bool
```
Whether the page is neither displayed nor being generated: the user has gone to another page.

```ocaml
val set_entry : replace:bool -> unit
```
To call when `get_this_page ()` gets a new entry in the browser's history, or replaces the current one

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
