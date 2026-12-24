val mode : unit -> unit
(** Prints whether the program is a client app, whether it has a server, and
    its application name. *)

val page : unit -> unit
(** Prints the host, port, protocol, site directory and path of the page,
    and the cookies sent to the host. *)

val session : unit -> unit
(** Prints the path and the parameters of the session info. *)
