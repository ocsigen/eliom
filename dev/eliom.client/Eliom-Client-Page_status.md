# Module `Client.Page_status`

```ocaml
type t = 
  | Generating
  | Active
  | Cached
  | Dead
```
a page can be in one of the following states:

- `Generating`: page is currently being generated and not yet instated as the active page
- `Active`: page is currently being displayed
- `Cached`: page is in the browser history with its DOM stashed in the cache
- `Dead`: page is in the browser history without its DOM being cached, or it will never be displayed (because the user has gone to another page, for example)
```ocaml
val signal : unit -> t React.S.t
```
retrieves a react signal for the status of the current page; note that the \`current page' is not necessarily the page currently being displayed, but rather the page in whose context the current code is executed. A thread belongs to the page that has started it, `Lwt_js_events` loops included. The handlers of DOM events, the React events and signals of the server, and what the modules start at load time belong to no page: the current page is then the one displayed. See also [`outside_page`](./Eliom-Client.md#val-outside_page).

```ocaml
module Events : sig ... end
```
convenience functions for retrieving a react event for the current page that is triggered whenever it reaches the respective status

```ocaml
val onactive : 
  ?now:bool ->
  ?once:bool ->
  ?stop:unit React.E.t ->
  (unit -> unit) ->
  unit
```
`onactive f` calls `f` each time the page becomes active. As for the other functions of this module, an error in `f` is given to `Lwt.async_exception_hook`: the other handlers run, and the page changes. If `now` is `true` (default) and the page is currently active the function is also invoked right away. This is useful to ensure that the function is invoked also on the first page, which is active right from the start and thus has no transition to the active state. If `once` is `true` (`false` by default) the action is executed only once. By `stop` one can supply an event that will deinstall the handler when triggered.

Typical use cases for this function are processes that need to run continually while a page is being viewed. Such processes (for example event listeners of `Dom_html.window` or `Dom_html.document`, or timers) are not tied to the page: a page change does not stop them. If you start them with `onactive`, stop them with [`oninactive`](./#val-oninactive), or use [`while_active`](./#val-while_active), which cancels them when the page becomes inactive if they are written as a cancelable Lwt thread (for example a `Lwt_js_events` loop or `Lwt_js.sleep`).

```ocaml
val oncached : ?once:bool -> ?stop:unit React.E.t -> (unit -> unit) -> unit
```
```ocaml
val ondead : ?stop:unit React.E.t -> (unit -> unit) -> unit
```
`ondead f` calls `f` when the page becomes `Dead`, or right away if it already is. So a thread of the page can free what it has created, even if the user has left the page in the meantime.

```ocaml
val oninactive : ?once:bool -> ?stop:unit React.E.t -> (unit -> unit) -> unit
```
`oninactive f` calls `f` each time the page stops being displayed, but not right away if the user has already left it: to free what a thread creates, use [`ondead`](./#val-ondead).

```ocaml
val while_active : 
  ?now:bool ->
  ?stop:unit React.E.t ->
  (unit -> unit Lwt.t) ->
  unit
```
`while_active` initiates an action as `onactive` but cancels it whenever the page is not active anymore. The action is restarted each time the page becomes active. Like the other functions of this module, it applies to the current page in the sense of [`signal`](./#val-signal): at the top level of a client module, that is the first page only.
