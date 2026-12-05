# Module `Eliom.Client_value`

### Client and shared values

See the [manual](./../clientserver/multitier.md).

```ocaml
type 'a t = 'a
```
An `'a` client value on the client is just an `'a`. See also [the abstract representation on the server](./#type-t).

```ocaml
exception Exception_on_server of string
```
This exception is raised (in Lwt) on the client if a call to a server function [`Client.server_function`](./Eliom-Client.md#type-server_function) fails (in Lwt) on the server side.

The argument is not the original exception, but a random code of six hexadecimal digits. The server logs the exception as an error, with this code between brackets (for instance `"Uncaught exception in service name [1a2b3c]"`), so that you can find it in the server's log.

Event handlers like [`Content.Html.F.a_onclick`](./Eliom-Content-Html-F.md#val-a_onclick) may raise `False` to cancel the event (as if the JavaScript function returned `false`).

```ocaml
exception False
```
