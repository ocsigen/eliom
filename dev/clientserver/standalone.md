# Client programs without Eliom server

Eliom's client library can be used in a program that has no Eliom server: a page served as a static file, a front end for an existing Web API, etc. The program is a plain OCaml executable using the library `eliom.client`, compiled with Js\_of\_ocaml or Wasm\_of\_ocaml. It does not need the syntax extension for client and server sections. It can use [typed HTML](./html.md), reactive nodes, [`Eliom.Content.Html.Manip`](../eliom.client/Eliom/Content/Html/Manip/index.html), the widgets of [Ocsigen Toolkit](https://ocsigen.org/ocsigen-toolkit/latest/), typed links and forms, and services.

## Standalone mode

When the page was not sent by an Eliom server, and does not define the JavaScript variable `__eliom_server` (see [Mobile apps](./../workflow/mobile.md)), the program starts in standalone mode. Then [`Eliom.Client.has_server`](./../eliom.server/Eliom-Client.md#val-has_server) returns `false`. There is nothing to initialise:

```html
<!DOCTYPE html>
<html>
  <head>
    <meta charset="utf-8">
    <title>Hello</title>
    <script src="/main.bc.js" defer></script>
  </head>
  <body></body>
</html>
```
```ocaml
open Eliom.Content.Html

let () = Manip.appendToBody (F.p [F.txt "Hello!"])
```
Two JavaScript variables, defined before loading the program, are optional:

- `__eliom_path` is the directory of the application on the Web server, if it is not the root;
- `__eliom_app_name` is the name of the application.
Features that need an Eliom server are not available: server functions, notifications, sessions, etc. But the program can [call other servers](./#web_apis).

## Calling a Web API

Define the services of the other server with [`Eliom.Service.extern`](./../eliom.server/Eliom-Service.md#val-extern), and call them with [`Eliom.Client.call_service`](../eliom.client/Eliom/Client/index.html#val-call_service), which returns the content of the response:

```ocaml
let get_item =
  Eliom.Service.extern ~prefix:"https://api.example.org" ~path:["items"]
    ~meth:(Eliom.Service.Get (Eliom.Parameter.int "id"))
    ()

let item id = Eliom.Client.call_service ~service:get_item id ()
```
To send JSON, or any other content, use the parameter type `Eliom.Parameter.raw_post_data`. Its value is the content type and the content, or `None` to send no body. The PUT and DELETE services always have a parameter of this type:

```ocaml
let create_item =
  Eliom.Service.extern ~prefix:"https://api.example.org" ~path:["items"]
    ~meth:Eliom.(Service.Post (Parameter.unit, Parameter.raw_post_data))
    ()

let create json =
  Eliom.Client.call_service ~service:create_item ()
    (Some ("application/json", json))

let delete_item =
  Eliom.Service.extern ~prefix:"https://api.example.org" ~path:["items"]
    ~meth:(Eliom.Service.Delete (Eliom.Parameter.int "id"))
    ()

let delete id = Eliom.Client.call_service ~service:delete_item id None
```
If the id is in the path (`/items/12`), use `~path:["items"; ""]` and a suffix: `Eliom.Parameter.(suffix (int "id"))`.

The parameter `~headers` adds HTTP headers to one request, for example to authenticate:

```ocaml
let item token id =
  Eliom.Client.call_service ~service:get_item
    ~headers:["Authorization", "Bearer " ^ token]
    id ()
```
The headers of `Eliom.Client.Additional_headers`, on the contrary, are sent to all servers: do not put credentials there. If the other server answers with an HTTP redirection, the browser follows it, and can send some of the headers to the new address.

If the status code is not a success (2xx), `call_service` fails with `Eliom.Request.Failed_request`. The other server must accept requests from the origin of the page, with their method and headers (CORS).

## Services

In a client-server application, services are created [on the server](./services.md). Without server, use [`Eliom.Standalone.Service`](../eliom.client/Eliom/Standalone/Service/index.html) to create them on the client:

```ocaml
let item =
  Eliom.Standalone.Service.create
    ~path:(Eliom.Service.Path ["item"])
    ~meth:(Eliom.Service.Get (Eliom.Parameter.int "id"))
    ()

let () =
  Eliom.Registration.Html.register ~service:item (fun id () ->
      Lwt.return
        Eliom.Content.Html.F.(
          html
            (head (title (txt "Item")) [])
            (body [h1 [txt (Printf.sprintf "Item %d" id)]])))
```
Links and forms to these services, and `Eliom.Client.change_page`, call the handler and display its result, without leaving the program. The URL in the address bar changes, and the back button works. The result of a POST service has no URL of its own: going back to it displays the page of its path. A link or a form to a service without handler raises an error.

To go to a fragment, use a typed link with `~fragment`. Eliom adds a `<base>` element with the URL of the first page, so a link written by hand such as `<a href="#bottom">` goes back to the first page.

`Eliom.Standalone` exists only on the client: using it in a shared section is a compile-time error. Its functions raise `Eliom.Standalone.Not_standalone` if the program has an Eliom server.

### The first page

Once the services are registered, call `Eliom.Standalone.start`. It displays the page of the service corresponding to the URL, or of a default service if there is none (if the URL has a parameter that the service does not expect, for example). The address bar then shows the URL of the default service.

```ocaml
let () = Lwt.async (fun () -> Eliom.Standalone.start ~default:main)
```

### The Web server

When the user reloads the page of a service, or opens its URL directly, the browser sends that URL to the Web server. Configure the Web server to answer all the URLs of the application with the HTML page of the program. Use an absolute URL for the program in that page, as above, because the page is then served on several paths.

Give a `~name` to the services without path and to the attached services that use the GET method. Otherwise their name is random, and their URLs are not valid anymore once the page is reloaded: the page of the path of the URL is then displayed, or the default page if there is none.

A page can also be opened from the file system, or by a wrapper with its own protocol. Services work, but the URL in the address bar does not change, so reloading the page displays the default page. Browsers do not load WebAssembly programs from the file system.
