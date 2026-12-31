# Module `Eliom.Standalone`

Client programs without Eliom server.

A client program runs without Eliom server when its page was not sent by an Eliom server and no remote server is given (see [`Client.has_server`](./Eliom-Client.md#val-has_server)): a page served as a static file, for example. See the [manual](./../clientserver/standalone.md).

This module exists only on the client. In a client-server application, create the services on the server, and register their client-side implementations.

```ocaml
exception Not_standalone
```
Raised by the functions of this module when the program has an Eliom server ([`Client.has_server`](./Eliom-Client.md#val-has_server) returns `true`).

```ocaml
val start : 
  default:
    (unit,
      unit,
      Service.get,
      _,
      _,
      Service.non_ext,
      _,
      [ `WithoutSuffix ],
      unit,
      unit,
      Service.non_ocaml)
      Service.t ->
  unit Lwt.t
```
`start ~default` displays the first page of the program: the one of the service whose URL is the URL of the page, or the one of `default`, with its URL, if there is no such service. The page of `default` is also displayed when the user goes back to such a URL. If the URL is the one of an attached service, or of a service without path, that does not exist anymore, the page is the one of its path, with the URL of this page. Call `start` once, after the registration of the services (`default` included). The handler is called once the document is parsed, after the functions that the program gave to [`Client.onload`](./Eliom-Client.md#val-onload).

It displays nothing if a page that the program asked for in these functions is already displayed: the promise is then resolved at once.

The promise is resolved once the page is displayed. It fails if the handler fails.

raises [`Not_standalone`](./#exception-Not_standalone) if the program has an Eliom server.
```ocaml
module Service : sig ... end
```
Creation of services.
