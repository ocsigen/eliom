# Module `Notif.Make_Simple`

Use this functor if you have no need of customising your notifications with client-specific data.

## Parameters

```ocaml
module A : ARG_SIMPLE
```

## Signature

```ocaml
type identity
```
`identity` is the type of values used to differentiate one listener from another. Typically it will be a user, but it could also for instance be a chat window.

```ocaml
type key = A.key
```
`key` is the type of values designating a given resource.

```ocaml
type server_notif = A.notification
```
server notification type; Can be different from `client_notif`.

```ocaml
type client_notif = A.notification
```
client notification type; Can be different from `server_notif`.

```ocaml
val init : unit -> unit Lwt.t
```
Initialise the notification module for the current client. This function needs to be called before using most other functions of this module. It isn't called implicitly during module instantiation because it relies on identity data which might not be available yet.

```ocaml
val deinit : unit -> unit
```
Deinitialise/deactivate the notification module for the current client.

```ocaml
val listen : key -> unit
```
Make client process listen on data whose index is `key`

```ocaml
val unlisten : key -> unit
```
Stop listening on data `key`

```ocaml
module Ext : sig ... end
```
```ocaml
val notify : ?notfor:[ `Me | `Id of identity ] -> key -> server_notif -> unit
```
Call `notify key n` to send a notification `n` to all clients currently listening on data referenced by `key`.

If `~notfor` is ``Me`, notification will not be sent to the tab currently doing the request (the one which caused the notification to happen). Note that if `notify` is called with `~notfor:`Me` outside of a request it will fail. If it is ``Id id` it won't be sent to the destination defined by `id`.

```ocaml
val client_ev : unit -> (key * client_notif) Eliom_react.Down.t
```
Returns the client react event.

`'a Eliom_react.Down.t` \= `'a React.E.t` on client side.

Map a function on this event to react to notifications from the server. React keeps only weak references to the events derived from an event: keep the result of the map alive, for instance with `Eliom.Lib.Dom_reference.retain` (on the client), as long as the window lives. For example:

```ocaml
let%client handle_notification some_stuff ev =
   ...

let%server something some_stuff =
   ignore
     [%client
        (Eliom.Lib.Dom_reference.retain Js_of_ocaml.Dom_html.window
           ~keep:
             (React.E.map
                (handle_notification ~%some_stuff)
                ~%(Notif_module.client_ev ()))
         : unit)
     ]
```
```ocaml
val clean : unit -> unit
```
Call `clean ()` to clear the tables from empty data.
