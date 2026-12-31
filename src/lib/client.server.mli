val is_client_app : unit -> bool
(** Returns whether the client program was started on client side, rather
    than sent with a page by an Eliom server: a mobile app, or a program
    without Eliom server (see {!has_server}). If called on server side, always
    returns [false]. Otherwise, it tests the absence of the JS variables that
    Eliom adds to the pages it sends. *)

val has_server : unit -> bool
(** Returns whether the application has an Eliom server: [false] in
    standalone mode, on client side only, when the page was not sent by an
    Eliom server and no remote server is given. Always [true] on server side.
*)

(** {2 RPC / Server functions}

    See the {{!//clientserver/page-communication.rpc}manual}.*)

type ('a, 'b) server_function
(** A value of type [('a, 'b) server_function] is created on the server from a
    function ['a -> 'b Lwt.t] and provides a given function on the client side.
    See also {{!Client.server_function}the concrete client side representation}. *)

(* BBB This is not in Service because it depends on Registration *)
val server_function :
     ?scope:[< Common.scope]
  -> ?options:unit
  -> ?charset:string
  -> ?code:int
  -> ?content_type:string
  -> ?headers:Ocsigen_http.Header.t
  -> ?secure_session:bool
  -> ?name:string
  -> ?csrf_safe:bool
  -> ?csrf_scope:[< Common.user_scope]
  -> ?csrf_secure:bool
  -> ?max_use:int
  -> ?timeout:float
  -> ?https:bool
  -> ?error_handler:((string * exn) list -> 'b Lwt.t)
  -> 'a Deriving_Json.t
  -> ('a -> 'b Lwt.t)
  -> ('a, 'b) server_function
(** [server_function argument_type f] creates a value of type {!Client.server_function}. This allows
    to call [f] from the client. The first argument [argument_type] is
    an instance of [Deriving_Json] for the type of the argument. It is
    used to safely encode and decode the argument sent to the server.

    The optional parameters correspond directly to the optional
    parameters of {!Registration.Ocaml.register_coservice'}.

    See also the {{!//clientserver/page-communication.rpc}manual}.
*)
