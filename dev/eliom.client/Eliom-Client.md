# Module `Eliom.Client`

Call server side services and change the current page.

```ocaml
val lock_request_handling : unit -> unit
```
```ocaml
val unlock_request_handling : unit -> unit
```

### Mobile applications

```ocaml
val init_client_app : 
  app_name:string ->
  ?ssl:bool ->
  hostname:string ->
  ?port:int ->
  site_dir:Lib.Url.path ->
  unit ->
  unit
```
Call this function if you want to be able to run your client side app before doing the first request, that is, when the client side app is not sent by the server. This may be the case for example if you are developing a mobile app. The parameters correspond to the base URL of the server side of your application.

Alternatively, and to make sure it is done early enough, define JS variables called `__eliom_server` and `__eliom_app_name` at the beginning of your html file, containing the full URL of your server and Eliom app name. This is the recommended way: without `__eliom_server`, the program starts in standalone mode (see [`has_server`](./#val-has_server)) before your code runs, and this function then replaces the server and the current page. Call it during the initialization of your program, before it computes any URL.

`site_dir` (if given) specifies the path that the application runs under. It should correspond to the \<site\> tag of your server configuration. Calls to server functions use this path.

```ocaml
val is_client_app : unit -> bool
```
Returns whether the client program was started on client side, rather than sent with a page by an Eliom server: a mobile app, or a program without Eliom server (see [`has_server`](./#val-has_server)). If called on server side, always returns `false`. Otherwise, it tests the absence of the JS variables that Eliom adds to the pages it sends.

```ocaml
val has_server : unit -> bool
```
Returns whether the application has an Eliom server. It returns `false` in standalone mode: when the page was not sent by an Eliom server, and neither [`init_client_app`](./#val-init_client_app) nor the JS variable `__eliom_server` gives a remote server. In that mode:

- the host, port and protocol come from the URL of the page;
- the application name comes from the JS variable `__eliom_app_name`, or is `"eliom"`;
- the site directory comes from the JS variable `__eliom_path`, or is the root; the paths of services are relative to it;
- Eliom nodes can be converted to DOM nodes at once, without waiting for the load event;
- [`onload`](./#val-onload) and [`wait_load_end`](./#val-wait_load_end) do not wait for the images of the page, only for its HTML.
Define these variables with `var`: `let` and `const` do not make them visible to Eliom.

Eliom computes absolute URLs from the URL of the page. If the page has no `http` or `https` URL, they are only usable inside the program, and the URL in the address bar never changes: this is the case of a page opened from the file system (`file://` URL), or by a wrapper with its own protocol (`capacitor://localhost`, for example). In a `file://` page, the relative URLs that Eliom computes start from the root of the file system, unless `__eliom_path` is set.

Always `true` on server side.

### Calling services

```ocaml
val change_page : 
  ?ignore_client_fun:bool ->
  ?replace:bool ->
  ?window_name:string ->
  ?window_features:string ->
  ?absolute:bool ->
  ?absolute_path:bool ->
  ?https:bool ->
  service:('a, 'b, _, _, _, _, _, _, _, _, Service.non_ocaml) Service.t ->
  ?hostname:string ->
  ?port:int ->
  ?fragment:string ->
  ?keep_nl_params:[ `All | `None | `Persistent ] ->
  ?nl_params:Parameter.nl_params_set ->
  ?keep_get_na_params:bool ->
  ?progress:(int -> int -> unit) ->
  ?upload_progress:(int -> int -> unit) ->
  ?override_mime_type:string ->
  'a ->
  'b ->
  unit Lwt.t
```
Call a service and change the current page. If the service belongs to the same application, the client side program is not stopped, and only the content (not the container) is reloaded. If the `replace` flag is set, the new page will replace the current page in the browser history if the service belongs to the same application. The last two parameters are respectively the GET and POST parameters to send to the service. If `window_name` is provided and not "\_self" (for example `"_blank"`), will behave as `exit_to`.

The new page is not displayed if the user goes back or forward before it is ready, as in a browser, or if a page asked for later is displayed first, even one that replaces the current page. With `~replace:true`, it is not displayed either if the browser is in another entry of the history when it is ready: the page of a previous link has been displayed, for example. `change_page` then returns normally. The pages that use templates are not concerned.

```ocaml
val call_ocaml_service : 
  ?absolute:bool ->
  ?absolute_path:bool ->
  ?https:bool ->
  service:('a, 'b, _, _, _, _, _, _, _, _, 'return Service.ocaml) Service.t ->
  ?hostname:string ->
  ?port:int ->
  ?fragment:string ->
  ?keep_nl_params:[ `All | `None | `Persistent ] ->
  ?nl_params:Parameter.nl_params_set ->
  ?keep_get_na_params:bool ->
  ?progress:(int -> int -> unit) ->
  ?upload_progress:(int -> int -> unit) ->
  ?override_mime_type:string ->
  'a ->
  'b ->
  'return Lwt.t
```
Call a server side service that return an OCaml value.

If the service raises an exception, the call to the `call_ocaml_service` raises an exception [`Client_value.Exception_on_server`](./Eliom-Client_value.md#exception-Exception_on_server), whose argument is a code that lets you find the server-side exception in the server's log. (The original exception cannot be sent, because exceptions cannot be marshalled reliably between programs.)

```ocaml
val exit_to : 
  ?window_name:string ->
  ?window_features:string ->
  ?absolute:bool ->
  ?absolute_path:bool ->
  ?https:bool ->
  service:('a, 'b, _, _, _, _, _, _, _, _, Service.non_ocaml) Service.t ->
  ?hostname:string ->
  ?port:int ->
  ?fragment:string ->
  ?keep_nl_params:[ `All | `None | `Persistent ] ->
  ?nl_params:Parameter.nl_params_set ->
  ?keep_get_na_params:bool ->
  'a ->
  'b ->
  unit
```
Stop current program and load a new page. Note that for string arguments, sole line feed or sole carriage return characters are substituted by the string `"\r\n"`. It fails for PUT and DELETE services, and for raw POST data, as a browser can leave a page only with GET, or with POST from a form: see [`call_service`](./#val-call_service). If `window_name` is specified (for example `"_blank"`), open in new window by calling Javascript function `window.open`. In that case, you can add `window_features` parameter (as in Javascript function `window.open`). Warning: opening in other window may not work on mobile apps if `window.open` is not implemented.

```ocaml
val window_open : 
  window_name:Js_of_ocaml.Js.js_string Js_of_ocaml.Js.t ->
  ?window_features:Js_of_ocaml.Js.js_string Js_of_ocaml.Js.t ->
  ?absolute:bool ->
  ?absolute_path:bool ->
  ?https:bool ->
  service:('a, unit, Service.get, _, _, _, _, _, _, unit, _) Service.t ->
  ?hostname:string ->
  ?port:int ->
  ?fragment:string ->
  ?keep_nl_params:[ `All | `None | `Persistent ] ->
  ?nl_params:Parameter.nl_params_set ->
  ?keep_get_na_params:bool ->
  'a ->
  Js_of_ocaml.Dom_html.window Js_of_ocaml.Js.t Js_of_ocaml.Js.opt
```
Loads an Eliom service in a window (cf. Javascript's `window.open`).

```ocaml
val change_url : 
  ?replace:bool ->
  ?absolute:bool ->
  ?absolute_path:bool ->
  ?https:bool ->
  service:('get, unit, Service.get, _, _, _, _, _, _, unit, _) Service.t ->
  ?hostname:string ->
  ?port:int ->
  ?fragment:string ->
  ?keep_nl_params:[ `All | `None | `Persistent ] ->
  ?nl_params:Parameter.nl_params_set ->
  'get ->
  unit
```
Changes the URL, without doing a request. It takes a GET (co-)service as parameter and its parameters. If the `replace` flag is set, the current page is not saved in the history. Otherwise, the back button displays the page of the previous URL. But a page kept with [`push_history_dom`](./#val-push_history_dom) has a single DOM, for both URLs. Call it once the page is displayed, in a function given to [`onload`](./#val-onload) for example. It does nothing if the user has left the page that calls it: a thread started by a page can still run once another page is displayed.

```ocaml
val call_service : 
  ?absolute:bool ->
  ?absolute_path:bool ->
  ?https:bool ->
  service:('a, 'b, _, _, _, _, _, _, _, _, _) Service.t ->
  ?hostname:string ->
  ?port:int ->
  ?fragment:string ->
  ?keep_nl_params:[ `All | `None | `Persistent ] ->
  ?nl_params:Parameter.nl_params_set ->
  ?keep_get_na_params:bool ->
  ?headers:(string * string) list ->
  ?progress:(int -> int -> unit) ->
  ?upload_progress:(int -> int -> unit) ->
  ?override_mime_type:string ->
  'a ->
  'b ->
  string Lwt.t
```
(low level) Call a server side service and return the content of the resulting HTTP frame as a string.

`~headers` are HTTP headers for this request only: [`Additional_headers`](./Eliom-Client-Additional_headers.md) are sent to all servers, and `~headers` replace the ones with the same name. They are not sent again if Eliom redirects the request to another origin, but the browser can send some of them again when it follows an HTTP redirection (3xx). Raises `Invalid_argument` if they contain the content type, which comes with [`Parameter.raw_post_data`](./Eliom-Parameter.md#type-raw_post_data).

The result is the empty string if the response has no content (204). The call fails with `Request.Failed_request code` if the status code is not a success (2xx).

```ocaml
module Additional_headers : sig ... end
```
Headers to add to each of Eliom's HTTP requests, including the requests to external services. To send a header, such as `Authorization`, to one service only, use the parameter `~headers` of [`call_service`](./#val-call_service).

### Misc

```ocaml
val onload : (unit -> unit) -> unit
```
Registers some code to be executed after loading the client application, or after changing the page the next time. The code registered by the handler of a page waits for this page, even if another one is displayed before. It does not run if the page is not displayed because the user has gone elsewhere. If the handler redirects to another page, or is an action, the code runs with the next page displayed.

It complements as a toplevel expression in the client module with the side effect from client values while creating the response of a service: While the latter are executed each time the service has been called; the former is executed only once; but each at a time where the document is in place:

Beware of using `onload` when using the DOM caching functionality, i.e. [`push_history_dom`](./#val-push_history_dom). When switching to a cached page (e.g. by going back) the onload event is not triggered (as the page is not loaded). To avoid this problem rely on [`Page_status.onactive`](./Eliom-Client-Page_status.md#val-onactive) which is triggered for freshly generated pages as well as pages served from the DOM cache.

```ocaml
[%%shared open Lib]
[%%client
  let () = alert "Once only during initialization of the client, \
                  i.e. before the document is available."
  let () =
    Client.onload
      (fun () -> alert "Once only when the document is put in place.")
]
[%%server
  let _ = My_app.register_service ~path ~get_params
    (fun () () ->
       ignore {unit{
         alert "Each time this service is called and the sent document \
                is put in place."
       }};
       Lwt.return html
]
```
```ocaml
val lwt_onload : unit -> unit Lwt.t
```
Returns a Lwt thread that waits until the next page is loaded. In the handler of a page that is not displayed, it waits forever: see [`onload`](./#val-onload).

```ocaml
type changepage_event = {
  in_cache : bool;
  origin_uri : string;
  target_uri : string;
  origin_id : int;
  target_id : int option;
}
```
`changepage_event` is a record of some parameters related to page changes. `in_cache` is true if the dom of the page is cached by [`push_history_dom`](./#val-push_history_dom): the next page during a navigation in history, the current page otherwise. `origin_uri` is the uri of the current page and `target_uri` is the uri of the next page. `origin_id` is the state\_id of the current page and `target_id` is the state\_id of the next page. `target_id` is not `None` if and only if the onchangepage event takes place during a navigation in history.

```ocaml
val onchangepage : (changepage_event -> unit Lwt.t) -> unit
```
Run some code *before* the next page change. If the server sends the new page, this code runs when the answer has arrived. Just like [`onload`](./#val-onload), handlers registered with onchangepage only apply to the next page change.

If the user refuses to leave the page (see [`onbeforeunload`](./#val-onbeforeunload)), they do not run, and wait for the next page change. There is one exception: when [`change_page`](./#val-change_page), a link or a form calls a service implemented on the client, they have already run, because the question is asked once the page is generated. If one of them calls [`onbeforeunload`](./#val-onbeforeunload), the user can be asked twice.

```ocaml
val outside_page : (unit -> 'a) -> 'a
```
`outside_page f` runs `f`, and the threads that it starts, outside of any page: [`change_url`](./#val-change_url), [`push_history_dom`](./#val-push_history_dom), [`Page_status`](./Eliom-Client-Page_status.md) and the widgets that use them (popups and drawers of Ocsigen Toolkit, for example) then apply to the page displayed. Use it when a page starts a loop for the whole program, on a channel of the server for example:

```ocaml
  [%client
    Eliom.Client.outside_page (fun () ->
        Lwt.async (fun () -> Lwt_stream.iter_s notify ~%channel))]
```
```ocaml
module Page_status : sig ... end
```
```ocaml
val onbeforeunload : (unit -> string option) -> unit
```
`onbeforeunload f` registers `f` as a handler to be called before changing the page the next time. If `f` returns `Some s`, then we ask the user to confirm quitting. We try to use `s` in the confirmation pop-up. `None` means no confirmation needed.

The callback `f` is sometimes triggered by internal service calls, and sometimes by the browser `onbeforeunload` event. In the `onbeforeunload` case, the confirmation pop-up is managed by the browser. For Firefox, the string `s` returned by `f` is ignored: https://bugzilla.mozilla.org/show\_bug.cgi?id=641509

`onbeforeunload` can be used to register multiple callbacks.

```ocaml
val onunload : (unit -> unit) -> unit
```
`onunload f` registers `f` as a handler to be called before page change. The callback `f` is sometimes triggered by internal service calls, and sometimes by the browser `onunload` event. `onunload` can be used to register multiple callbacks.

```ocaml
val wait_load_end : unit -> unit Lwt.t
```
Wait for the initialization phase to terminate

```ocaml
val get_application_name : unit -> string
```
Returns the name of currently running Eliom application, defined while applying `Registration.App` functor.

```ocaml
val persist_document_head : unit -> unit
```
After this function is called, the document head is no longer changed on page change.

### RPC / Server functions

See the [manual](./../clientserver/communication.md#rpc).

```ocaml
type ('a, +'b) server_function = 'a -> 'b Lwt.t
```
A `('a, 'b) server_function` provides transparently access to a server side function which has been created by [`Client.server_function`](./#type-server_function).

See also [the opaque server side representation](./#type-server_function).

The handling of exception on the server corresponds to that of [`Client.call_ocaml_service`](./#val-call_ocaml_service).

```ocaml
val change_page_uri : ?replace:bool -> string -> unit Lwt.t
```
`change_page_uri ?replace uri` identifies and calls the client-side service that implements `uri`.

We fallback to a server service call if the service is not registered on the client.

If the `replace` flag is set to `true`, the current page is not saved in the history.

Like [`change_page`](./#val-change_page), it returns normally if the new page is not displayed because the user has gone elsewhere.

```ocaml
val set_client_html_file : string -> unit
```
Set the name of the HTML file loading our client app. The default is "eliom.html". A wrong value will not allow the app to initialize itself correctly.

### Caching the DOM of pages

```ocaml
val push_history_dom : unit -> unit
```
`push_history_dom ()` keeps the DOM of the current page (only its body after [`persist_document_head`](./#val-persist_document_head)). When the user comes back to this page in the history, it is displayed as they left it, with its scroll position, instead of being reloaded or generated again.

Call it once the page is displayed, in a function given to [`onload`](./#val-onload) for example. It does nothing if the page that calls it is not displayed yet, or if the user has left it.

The functions given to [`onload`](./#val-onload) do not run again when a page kept this way comes back: see [`Page_status.onactive`](./Eliom-Client-Page_status.md#val-onactive).

The DOMs stay in memory. Use [`set_max_dist_history_doms`](./#val-set_max_dist_history_doms) to limit their number.

A typical use case is storing the DOM when loading a page:

```ocaml
let%shared service_handler () () =
  ignore [%client (Eliom.Client.onload Eliom.Client.push_history_dom : unit)];
  Lwt.return
    Eliom.Content.Html.D.(
      html
        (head (title (txt "Hello")) [])
        (body [h1 [txt "Hello"]; p [txt "Blablablabla"]]))
```
To cache all pages, register a global `onload` handler. It runs only once, so it registers itself again for the next page:

```ocaml
let%client () =
  let rec register () =
    Eliom.Client.onload (fun () ->
      Eliom.Client.push_history_dom ();
      register ())
  in
  register ()
```
```ocaml
val set_max_dist_history_doms : int option -> unit
```
`set_max_dist_history_doms (Some n)` keeps at most `n` DOMs stored by [`push_history_dom`](./#val-push_history_dom): the nearest ones in the history, starting with the displayed page. No limit by default (`None`).
