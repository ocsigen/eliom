(* Ocsigen
 * http://www.ocsigen.org
 * Copyright (C) 2026 Vincent Balat
 *
 * This program is free software; you can redistribute it and/or modify
 * it under the terms of the GNU Lesser General Public License as published by
 * the Free Software Foundation, with linking exception;
 * either version 2.1 of the License, or (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU Lesser General Public License for more details.
 *
 * You should have received a copy of the GNU Lesser General Public License
 * along with this program; if not, write to the Free Software
 * Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA 02111-1307, USA.
 *)

(** Client programs without Eliom server.

    A client program runs without Eliom server when its page was not sent by
    an Eliom server and no remote server is given (see {!Client.has_server}):
    a page served as a static file, for example. See the
    {{!//clientserver/page-standalone}manual}.

    This module exists only on the client. In a client-server application,
    create the services on the server, and register their client-side
    implementations. *)

exception Not_standalone
(** Raised by the functions of this module when the program has an Eliom
    server ({!Client.has_server} returns [true]). *)

val start :
     default:
       ( unit
       , unit
       , Service.get
       , _
       , _
       , Service.non_ext
       , _
       , [`WithoutSuffix]
       , unit
       , unit
       , Service.non_ocaml
       )
       Service.t
  -> unit Lwt.t
(** [start ~default] displays the first page of the program: the one of the
    service whose URL is the URL of the page, or the one of [default], with its
    URL, if there is no such service. The page of [default] is also displayed
    when the user goes back to such a URL. If the URL is the one of an attached
    service, or of a service without path, that does not exist anymore, the page
    is the one of its path, with the URL of this page. Call [start] once, after
    the registration of the services ([default] included). The handler is called
    once the document is parsed, after the functions that the program gave to
    {!Client.onload}.

    It displays nothing if a page that the program asked for in these functions
    is already displayed: the promise is then resolved at once.

    The promise is resolved once the page is displayed. It fails if the handler
    fails.

    @raise Not_standalone if the program has an Eliom server. *)

(** Creation of services.

    Register their handlers with {!Registration.Html.register}, or another
    registration module. Links and forms to these services, and
    {!Client.change_page}, call the handler without leaving the page. *)
module Service : sig
  open Service

  val create :
       ?name:string
    -> ?keep_nl_params:[`All | `Persistent | `None]
    -> ?priority:int
    -> meth:('m, 'gp, 'gn, 'pp, 'pn, 'tipo, 'gp_) meth
    -> path:('att, 'co, 'gp_) path_option
    -> unit
    -> ('gp, 'pp, 'm, 'att, 'co, non_ext, reg, 'tipo, 'gn, 'pn, non_ocaml) t
  (** [create ~path ~meth ()] creates a service, as [Eliom.Service.create]
      does on the server. With [Path p], the service has path [p] in the
      directory of the application (the JS variable [__eliom_path], or the
      root). Without [name], a service without path gets a random name: its
      URL is not valid anymore once the page is reloaded.

      As on the server, the services with the highest [priority] (default: 0)
      are tried first, then in the order of their registration, and an exact
      path wins over a suffix. Two services with the same priority cannot be
      on [dir] and under it ([dir/x], or [dir] with a suffix): the registration
      raises [Eliom_page_erasing]. With different priorities, the page [dir] is
      found only if its priority is the highest.

      The parameters of the server that need a session or a state ([csrf_safe],
      [max_use], [timeout]...), and [https], are not available.

      @raise Not_standalone if the program has an Eliom server. *)

  val create_attached_get :
       ?name:string
    -> ?keep_nl_params:[`All | `Persistent | `None]
    -> fallback:
         ( unit
         , unit
         , get
         , att
         , non_co
         , non_ext
         , _
         , [`WithoutSuffix]
         , unit
         , unit
         , non_ocaml
         )
         t
    -> get_params:('gp, [`WithoutSuffix], 'gn) Parameter.params_type
    -> unit
    -> ( 'gp
       , unit
       , get
       , att
       , co
       , non_ext
       , reg
       , [`WithoutSuffix]
       , 'gn
       , unit
       , non_ocaml
       )
       t
  (** [create_attached_get ~fallback ~get_params ()] creates a GET service on
      the path of [fallback], as [Eliom.Service.create_attached_get] does on
      the server. Without [name], it gets a random name (see {!create}).

      @raise Not_standalone if the program has an Eliom server. *)

  val create_attached_post :
       ?name:string
    -> ?keep_nl_params:[`All | `Persistent | `None]
    -> fallback:
         ( 'gp
         , unit
         , get
         , att
         , non_co
         , non_ext
         , _
         , 'suff
         , 'gn
         , unit
         , non_ocaml
         )
         t
    -> post_params:('pp, [`WithoutSuffix], 'pn) Parameter.params_type
    -> unit
    -> ('gp, 'pp, post, att, co, non_ext, reg, 'suff, 'gn, 'pn, non_ocaml) t
  (** [create_attached_post ~fallback ~post_params ()] creates a POST service
      on the path of [fallback], as [Eliom.Service.create_attached_post]
      does on the server.

      @raise Not_standalone if the program has an Eliom server. *)
end
