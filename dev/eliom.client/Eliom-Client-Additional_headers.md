# Module `Client.Additional_headers`

Headers to add to each of Eliom's HTTP requests, including the requests to external services. To send a header, such as `Authorization`, to one service only, use the parameter `~headers` of [`call_service`](./Eliom-Client.md#val-call_service).

```ocaml
val add : string -> string -> unit
```
`add name value` adds the header `name`, or replaces its value. The case of `name` does not matter.

```ocaml
val remove : string -> unit
```
`remove name` removes the header `name`.
