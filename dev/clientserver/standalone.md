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
Features that need an Eliom server are not available: server functions, notifications, sessions, etc. To call other servers, define their services with [`Eliom.Service.extern`](./../eliom.server/Eliom-Service.md#val-extern).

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
Links and forms to these services, and `Eliom.Client.change_page`, call the handler and display its result, without leaving the program. The URL in the address bar changes, and the back button works. A link or a form to a service without handler raises an error.

To go to a fragment, use a typed link with `~fragment`. Eliom adds a `<base>` element with the URL of the first page, so a link written by hand such as `<a href="#bottom">` goes back to the first page.

`Eliom.Standalone` exists only on the client: using it in a shared section is a compile-time error. Its functions raise `Eliom.Standalone.Not_standalone` if the program has an Eliom server.

### The first page

Once the services are registered, call `Eliom.Standalone.start`. It displays the page of the service corresponding to the URL, or of a default service if there is none (if the URL has a parameter that the service does not expect, for example). The address bar then shows the URL of the default service.

```ocaml
let () = Lwt.async (fun () -> Eliom.Standalone.start ~default:main)
```

### The Web server

When the user reloads the page of a service, or opens its URL directly, the browser sends that URL to the Web server. Configure the Web server to answer all the URLs of the application with the HTML page of the program. Use an absolute URL for the program in that page, as above, because the page is then served on several paths.

Give a `~name` to the services without path and to the attached services that use the GET method. Otherwise their name is random, and their URLs are not valid anymore once the page is reloaded: the default page is then displayed.

A page can also be opened from the file system, or by a wrapper with its own protocol. Services work, but the URL in the address bar does not change, so reloading the page displays the default page. Browsers do not load WebAssembly programs from the file system.
