# Eliom

Eliom is a full-stack framework for building client/server Web and mobile applications in OCaml.

It can be used both as a traditional server-side Web framework or to implement complex client-server applications.

Eliom transforms OCaml into a multi-tier language, making it possible to implement both the server and client parts of a Web and mobile app as a single program. This simplifies a lot the communication between server and client.

Applications can run on any Web browser or mobile device (iOS, Android), removing the need to develop one version for each platform.

Eliom has support for reactive pages (generated on server or client), an advanced session mechanism, server to client communication, continuation based Web programming, etc.

New to Ocsigen? Start with the `Ocsigen tutorial`. It builds complete applications step by step, server-side or client-server, and is the recommended way to learn Eliom.

## Installation Instructions

```
opam install eliom
```

## A quick tour

Here is a quick overview of what programming with Eliom looks like. The examples use the `let%lwt` syntax of `lwt_ppx` (`opam install lwt_ppx`). In a project made with `eliom-distillery -template app`, add `--preprocess lwt_ppx` to the `ocsigen-dune-rules` command at the top of `lib/dune`, then run `dune runtest --auto-promote` to regenerate the rules.

Defining a service on path `/foo`, taking any GET parameters:

```ocaml
let myservice =
  Eliom.Service.create
    ~path:(Eliom.Service.Path ["foo"])
    ~meth:(Eliom.Service.Get (Eliom.Parameter.any))
    ()

let () =
  Eliom.Registration.Html.register ~service:myservice
    (fun _get_params () ->
      Lwt.return
         Eliom.Content.Html.F.(html (head (title (txt "")) [])
                                    (body [h1 [txt "Hello"]])))
```
Inserting a link towards that service, with parameters:

```ocaml
Eliom.Content.Html.D.a ~service:myservice [txt "Home"] [("param1", "v1"); ("param2", "v2")]
```
Event handlers are written in OCaml:

```ocaml
div ~a:[a_onclick [%client fun ev -> ... ]] [ ... ]
```
The client-side and server programs are written as a single program:

```ocaml
let%server a = ... (* code for the server part of the application *)
```

```ocaml
let%client b = ... (* code for the client part of the application *)
```

```ocaml
let%shared a = ... (* code that will be included in both parts *)
```
Using a server-side value in client-side code:

```ocaml
let%server a = ...
```

```ocaml
let%client f () = print_endline ~%a (* print in browser console *)
```
Calling a server function from the client program (with [ocsigen-ppx-rpc](https://github.com/ocsigen/ocsigen-ppx-rpc)):

```ocaml
let%rpc f (x : int) : unit Lwt.t = ... (* server-side code *)
```

```ocaml
let%client g () =
  let%lwt r = f 4 in
  ...
```
Saving session data on the server using Eliom references:

```ocaml
let%server r = Eliom.Reference.eref ~scope:Eliom.Common.default_session_scope 0

let%server f () =
  let%lwt v = Eliom.Reference.get r in
  let%lwt () = Eliom.Reference.set r (v + 1) in
  ...

```
Where scope can be:

- `Eliom.Common.default_session_scope` (different value for each browser),
- `Eliom.Common.default_process_scope` (different value for each tab),
- `Eliom.Common.default_group_scope` (different value for each user),
- `Eliom.Common.site_scope` (value for the whole site),
- `Eliom.Common.global_scope` (global value for the whole server).
Eliom references are persistent if you add `~persistent:(name, json_codec)` to function `Eliom.Reference.eref`. Their values are then stored with Ocsipersist: give it the location of its database (see [Configuring the database](./server/state.md#ocsipersist_config)).

## Learning Eliom

To learn Eliom, read one of the main documentation pages first: [application development](https://ocsigen.org/tuto/latest/basics.html) (client-server programming) or [website development](https://ocsigen.org/tuto/latest/basics-server.html) (server-side programming).

Write your first Web and mobile application with Eliom using [Ocsigen Start](https://ocsigen.org/ocsigen-start/latest/).

If you want to use Eliom as a traditional server-side Web framework, have a look at these tutorials:

- [A basic Web site in OCaml](https://ocsigen.org/tuto/latest/basics-server.html)
- [Session data: Eliom references](https://ocsigen.org/tuto/latest/how-to-register-session-data.html)
- [Service based Web programming](https://ocsigen.org/tuto/latest/interaction.html)
Read the full [reference manual](./intro.md) for technical details.
