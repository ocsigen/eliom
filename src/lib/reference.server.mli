(* Ocsigen
 * http://www.ocsigen.org
 * Copyright (C) 2010 Vincent Balat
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

(** {2 Server side state data, a.k.a Eliom references} *)

(** {b Please read the
    {{!//server/page-state}Eliom manual}
    before this page to learn how server side state works. }

*)

type ('a, +'storage) eref'
(** Eliom references come in two flavors: they may be stored persistently or
    the may be volatile.  The module [Volatile] allows creation of
    references which can be, get, set, modify, and unset volatile references
    through {e non-Lwt} functions. *)

type 'a eref = ('a, [`Volatile | `Persistent]) eref'
(** The type of Eliom references whose content is of type ['a].  *)

exception Eref_not_initialized
(** Exception raised when trying to access an eref
    that has not been initaliazed, when we don't want to initialize it. *)

val eref :
     scope:[< Common.all_scope]
  -> ?secure:bool
  -> ?persistent:string * 'a Deriving_Json.t
  -> 'a
  -> 'a eref
(** The function [eref ~scope value] creates an Eliom reference for
    the given [scope] and initialize it with [value]. See the Eliom
    manual for more information about {{!//server/page-state}scopes}.

    Use the optional parameter [?persistent] if you want the data to
    survive after relaunching the server. The data are stored with
    Ocsipersist: link one of its backends and give it the location of its
    database (see the {{!//server/page-state.ocsipersist_config}manual}).
    The argument is a pair [(name, json)] where [name] identifies the
    reference in the database, and [json] is a {!Deriving_Json.t} codec
    (typically [\[%json: t\]] when [t] has [\[@@deriving json\]]).
    Be very careful to use unique names, and to change the name if
    you change the type of the data. This parameter has no effect for
    scope {!Common.request_scope}. With scope {!Common.site_scope}, a
    site is identified by its directory, as for sessions: sites at the
    same path of different virtual hosts share the value.

    Use the optional parameter [~secure:true] if you want the data to
    be available only using HTTPS. This parameter has no effect for
    scopes {!Common.global_scope}, {!Common.site_scope}, and
    {!Common.request_scope}. The default is [false], but this default
    can be changed in configuration file ([<securecookies value="true"/>]).
    This option can be placed as global Eliom option (inside the [<extension>]
    tag which is loading Eliom), or in the local configuration of one site
    (inside the [<eliom>] tag). But in the latter case,
    it will only have effect on the actions performed after in the same [<site>]
    (and NOT on the top-level instructions of the modules loaded before).

    {e Warning: Non-persistent Eliom references may be created at any
    time, also at the top level of a module: with a session, session
    group or client process scope, the table of their values is created
    when they are first used, which must happen during a request or
    during the initialisation of a site. Persistent
    references access the database only when they are read or written,
    which must happen after Ocsipersist is configured, for instance with
    [Ocsipersist_settings.set_db_file] for SQLite. Persistent Eliom
    references of a session, session group or client process scope
    must be created when the site
    information is available to Eliom, that is, either during the
    initialization phase of the server (while reading the configuration
    file) or during a request. Otherwise, it will raise the exception
    {!Common.Site_information_not_available}. If you are
    using static linking, you must delay the call to this function
    until the configuration file is read, using
    {!Service.register_eliom_module}. Otherwise you will also
    get this exception.}
*)

val eref_from_fun :
     scope:[< Common.all_scope]
  -> ?secure:bool
  -> ?persistent:string * 'a Deriving_Json.t
  -> (unit -> 'a)
  -> 'a eref
(** The function [eref_from_fun] works like the above {!Reference.eref},
    but instead of providing a value for the initial content, a function [f] for
    {e creating the initial content} is provided (cf. also {!Lazy.from_fun}).

    In each scope, the function [f] is called for creating the value of the
    reference the first time the reference is read (by {!Reference.get}),
    if the value has not been set explicitly before (by {!Reference.set}).
  *)

val get : 'a eref -> 'a Lwt.t
(** The function [get eref] returns the current value of the Eliom
    reference [eref].

    {e Warning: this function cannot be used outside of a service
    handler when [eref] has been created with a scope different of
    {!Common.global_scope}; it can neither be used outside of an
    Eliom module when [eref] has been created with scope
    {!Common.site_scope}}
  *)

(* That function introduces a Lwt cooperation point only for persistent
   references. *)

val set : 'a eref -> 'a -> unit Lwt.t
(** The function [set eref v] set [v] as current value of the Eliom
    reference [eref].

    {e Warning: this function could not be used outside af a service
    handler when [eref] has been created with a scope different of
    {!Common.global_scope}; it can neither be used outside of an
    Eliom module when [eref] has been created with scope
    {!Common.site_scope}}
  *)

(* That function introduces a Lwt cooperation point only for persistent
   references. *)

val modify : 'a eref -> ('a -> 'a) -> unit Lwt.t
(** The function [modify eref f] modifies the content of the Eliom
    reference [eref] by applying the function [f] on it.

    {e Warning: this function could not be used outside af a service
    handler when [eref] has been created with a scope different of
    {!Common.global_scope}; it can neither be used outside of an
    Eliom module when [eref] has been created with scope
    {!Common.site_scope}}
  *)

(* That function introduces a Lwt cooperation point only for persistent
   references. *)

val unset : 'a eref -> unit Lwt.t
(** The function [unset eref] reset the content of the Eliom reference
    [eref] to its initial value.

    {e Warning: this function could not be used outside af a service
    handler when [eref] has been created with a scope different of
    {!Common.global_scope}; it can neither be used outside of an
    Eliom module when [eref] has been created with scope
    {!Common.site_scope}}
  *)

(* That function introduces a Lwt cooperation point only for persistent
   references. *)

(** Same functions as in [Reference] but a non-Lwt interface
    for non-persistent Eliom references. *)
module Volatile : sig
  type 'a eref = ('a, [`Volatile]) eref'
  (** The type of volatile Eliom references.
      Note that [('a Reference.Volatile.eref :> 'a Reference.eref)], i.e. wherever you can use an ['a
      Reference.eref] you can also use an ['a Reference.Volatile.eref :> 'a Reference.eref].  *)

  val eref : scope:[< Common.all_scope] -> ?secure:bool -> 'a -> 'a eref

  val eref_from_fun :
    scope:[< Common.all_scope] -> ?secure:bool -> (unit -> 'a) -> 'a eref

  val get : 'a eref -> 'a
  val set : 'a eref -> 'a -> unit
  val modify : 'a eref -> ('a -> 'a) -> unit
  val unset : 'a eref -> unit

  module Ext : sig
    (** This module allows access to volatile references for other groups,
        sessions, or client processes.
        Use it in conjunction with functions like
        {!State.Ext.iter_volatile_sub_states}
        to get the sessions from a group (or the processes from a session).
    *)

    val get :
         ( [< `Session_group | `Session | `Client_process]
         , [< `Data]
         )
         State.Ext.state
      -> 'a eref
      -> 'a
    (** get the value of a reference from outside the state.
        If the value has not been set yet for this state,
        it will raise exception [Eref_not_initialized].
    *)

    val set :
         ( [< `Session_group | `Session | `Client_process]
         , [< `Data]
         )
         State.Ext.state
      -> 'a eref
      -> 'a
      -> unit

    val modify :
         ( [< `Session_group | `Session | `Client_process]
         , [< `Data]
         )
         State.Ext.state
      -> 'a eref
      -> ('a -> 'a)
      -> unit
    (** Warning: the function will be executed with the current context *)

    val unset :
         ( [< `Session_group | `Session | `Client_process]
         , [< `Data]
         )
         State.Ext.state
      -> 'a eref
      -> unit
  end
end

(** This module allows access to references for other groups,
    sessions, or client processes.
    Use it in conjunction with functions like
    {!State.Ext.iter_sub_states}
    to get the sessions from a group (or the processes from a session).
*)
module Ext : sig
  val get :
       ( [< `Session_group | `Session | `Client_process]
       , [< `Data | `Pers]
       )
       State.Ext.state
    -> 'a eref
    -> 'a Lwt.t
  (** get the value of a reference from outside the state.
      If the value has not been set yet for this state,
      it will raise exception [Eref_not_initialized].
  *)

  val set :
       ( [< `Session_group | `Session | `Client_process]
       , [< `Data | `Pers]
       )
       State.Ext.state
    -> 'a eref
    -> 'a
    -> unit Lwt.t

  val modify :
       ( [< `Session_group | `Session | `Client_process]
       , [< `Data | `Pers]
       )
       State.Ext.state
    -> 'a eref
    -> ('a -> 'a)
    -> unit Lwt.t
  (** Warning: the function will be executed with the current context *)

  val unset :
       ( [< `Session_group | `Session | `Client_process]
       , [< `Data | `Pers]
       )
       State.Ext.state
    -> 'a eref
    -> unit Lwt.t
end

(**/**)

val open_on_first_use : (unit -> 'a Lwt.t) -> unit -> 'a Lwt.t
(** [open_on_first_use f ()] is the promise of [f ()], run at the first call
    and shared by the later calls while it is pending or fulfilled. A rejected
    promise is replaced by a new call of [f ()]. Exposed for the tests. *)
