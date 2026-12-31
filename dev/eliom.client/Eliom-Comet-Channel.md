# Module `Comet.Channel`

```ocaml
type 'a t = 'a Lwt_stream.t
```
```ocaml
val close : 'a t -> unit
```
`close c` stops receiving the messages of `c`, and ends the stream: a thread that iterates on it returns. The messages received but not read yet are lost. The server frees a channel of a client process once all its readers in this client process have closed it: it cannot be read again. Closing `c` again does nothing. Cancelling a thread that reads `c` does not close it. `c` must be the channel itself, not a stream made from it (with `Lwt_stream.map` or `Lwt_stream.clone`, for example), nor the stream of a bus (use `Bus.close`): otherwise `close` only logs a warning.
