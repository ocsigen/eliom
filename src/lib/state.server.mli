(* Ocsigen
 * http://www.ocsigen.org
 * Copyright (C) 2007 Vincent Balat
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

(** Storing server-side values for your applications or sessions. *)

(** {b Please read the
    {{!//server/page-state}Eliom manual}
    before this page to learn how server side state works. }
*)

(*****************************************************************************)
(** {2 Managing the state of an application} *)

(** {3 Closing sessions, removing state data and services} *)

val discard :
     scope:[< Common.user_scope | Common.request_scope]
  -> ?secure:bool
  -> unit
  -> unit Lwt.t
(** Delete server-side (volatile and persistent) state data and services
    for a session,
    a group of sessions, a client process or a request.

    Use that function to close a session
    (using scope [Common.default_session_scope]).

    Closing a group of sessions will close all sessions in the group.

    By default will remove both secure and unsecure data and services, unless
    [~secure] is present.

    {e Warning: you may also want to unset some request-scoped Eliom references
    when discarding a state.}
*)

(* Discard services and (volatile and persistent) data
   for all user and request scopes *)
val discard_all_scopes : ?secure:bool -> unit -> unit Lwt.t

val discard_data :
     ?persistent:bool
  -> scope:[< Common.user_scope | Common.request_scope]
  -> ?secure:bool
  -> unit
  -> unit Lwt.t
(** Remove current state data.

    If the optional parameter [?persistent] is not present, will
    remove both volatile and persistent data. Otherwise only volatile
    or persistent data.
 *)

val discard_services :
  scope:[< Common.user_scope] -> ?secure:bool -> unit -> unit
(** Remove all services registered for the given scope by the current
    client (its browser session, session group or client process), by
    closing its service state. *)

(*****************************************************************************)
(** {3 State status} *)

(** The following functions return the current state of the state for a given
    scope:
    - [Alive_state] means that data has been recorded for this scope
    - [Empty_state] means that there is no data for this scope
    - [Expired_state] means that data for this scope has been removed
    because the timeout has been reached.
*)

type state_status = Alive_state | Empty_state | Expired_state

val service_state_status :
  scope:[< Common.user_scope] -> ?secure:bool -> unit -> state_status

val volatile_data_state_status :
  scope:[< Common.user_scope] -> ?secure:bool -> unit -> state_status

val persistent_data_state_status :
  scope:[< Common.user_scope] -> ?secure:bool -> unit -> state_status Lwt.t

(*****************************************************************************)
(** {3 User cookies}

    If you want to store a client-side state, and ask the browser to
    send it back with each request, you can set manually your own cookies.
    Usual cookies correspond to scope [`Session] (that is, one browser).
    The browser send them with each request to the same Web site.
    But Eliom also implements client-side process cookies
    (scope [`Client_process]), that behave in the same way,
    but for one instance of the client-side Eliom program (if there is one).

    Cookies can be limited to a subsite using the [?path] optional
    parameter. This path is relative to the main path of your Web site.
    (It is not possible to set a cookie for a subsite larger than your current
    Web site).

    Cookies can have an expiration date, specified (in seconds
    since the 1st of January 1970) in the optional parameter [?exp]
    (see how to set default expiration dates below).

    Secure cookies are sent by the browser only with HTTPS (default: [false]).
*)

val set_cookie :
     ?cookie_level:Common.cookie_level
  -> ?path:string list
  -> ?exp:float
  -> ?secure:bool
  -> name:string
  -> value:string
  -> unit
  -> unit
(** Ask the browser to record a cookie. *)

val unset_cookie :
     ?cookie_level:Common.cookie_level
  -> ?path:string list
  -> name:string
  -> unit
  -> unit
(** Ask the browser to remove a cookie. *)

(*****************************************************************************)
(** {2 Session groups} *)

(** If your Web site has users,
    it is a good idea to group together all the sessions for one user.
    Otherwise, you may want to group sessions according to another
    criterion.

    Session groups may be used for example to limit
    the number of sessions one user can open at the same time, or to implement
    a "close all your sessions" feature.
    Usually, the group is the user name.
*)

(** {3 Putting a session in a group, removing a session from a group} *)

val set_service_session_group :
  ?set_max:int -> ?scope:Common.session_scope -> ?secure:bool -> string -> unit
(** sets the group to which belong the service session.

    If the optional [?set_max] parameter is present (a positive number),
    also sets the maximum number of sessions in the group. Default:
    follow current configuration for the group or default configuration
    if the group does not exist.

    If [~secure] is true, it will affect the secure session (secure cookies),
    otherwise (default), the unsecure one (behavior change in Eliom 4).
*)

val unset_service_session_group :
  ?scope:Common.session_scope -> ?secure:bool -> unit -> unit
(** Remove the session from its group.
    Will not close the session if it contains data. *)

val get_service_session_group :
  ?scope:Common.session_scope -> ?secure:bool -> unit -> string option
(** returns the group to which belong the service session.
    If the session does not belong to any group,
    or if no session is opened, return [None].
*)

val get_service_session_group_size :
  ?scope:Common.session_scope -> ?secure:bool -> unit -> int option
(** returns the number of sessions in the group. If he session does not
    belong to any group or if no session is opened, returns [None] *)

val set_volatile_data_session_group :
  ?set_max:int -> ?scope:Common.session_scope -> ?secure:bool -> string -> unit
(** sets the group to which belong the volatile data session.

    If the optional [?set_max] parameter is present (a positive number),
    also sets the maximum number of sessions in the group.
    Default: follow current configuration for the group
    or default configuration if the group does not exist.
*)

val unset_volatile_data_session_group :
  ?scope:Common.session_scope -> ?secure:bool -> unit -> unit
(** Remove the session from its group.
    Will not close the session if it contains data. *)

val get_volatile_data_session_group :
  ?scope:Common.session_scope -> ?secure:bool -> unit -> string option
(** returns the group to which belong the data session.
    If the session does not belong to any group, or if no session is opened,
    return [None].
*)

val get_volatile_data_session_group_size :
  ?scope:Common.session_scope -> ?secure:bool -> unit -> int option
(** returns the number of sessions in the group. If he session does not
    belong to any group or if no session is opened, returns [None] *)

val set_persistent_data_session_group :
     ?set_max:int option
  -> ?scope:Common.session_scope
  -> ?secure:bool
  -> string
  -> unit Lwt.t
(** sets the group to which belong the persistent session.

    If the optional [?set_max] parameter is present (a positive number),
    also sets the maximum number of sessions in the group. When
    [~set_max:None] is present, the number of session is unlimited.
    Default: follow current configuration for the group or default
    configuration if the group does not exist.
*)

val unset_persistent_data_session_group :
  ?scope:Common.session_scope -> ?secure:bool -> unit -> unit Lwt.t
(** Remove the session from its group.
    Will not close the session if it contains data. *)

val get_persistent_data_session_group :
  ?scope:Common.session_scope -> ?secure:bool -> unit -> string option Lwt.t
(** returns the group to which belong the persistent session.
    If the session does not belong to any group, or if no session is opened,
    return [None].
*)

(** {3 Maximum group size} *)

(** The functions of this section set the default maximum number of
    sessions in a session group, for the different kinds of session. When a
    group is full, opening a session in it closes the session of the group
    that has been used least recently. The value is not used for a group
    whose size has been set with the optional parameter [?set_max] of
    {!set_volatile_data_session_group} (and of the other functions that put
    a session in a group) or with {!set_max_volatile_states_in_parent}.
    Otherwise, a volatile group keeps the value it was created with, while a
    persistent group follows the current value. The limit of the sessions
    without a group applies at once.

    This limit bounds the memory that one user can take by opening sessions,
    and a user who floods the server with sessions only closes their own:
    put every session of a user in a group, usually named after the user.
    Sessions without a group are counted together, for the whole site, with
    a much larger limit: a flood of such sessions closes the sessions
    without a group used least recently, those of the other anonymous users
    included. The number of persistent sessions without a group is not
    limited. Each browser session may also hold tab sessions, with their
    own limit: the memory they take must be counted too.

    - Default number of sessions in a group: 50
    - Default number of tab sessions in a browser session: 100
    - Default number of sessions without a group in a site: 1000000

    These defaults can be changed from the configuration file and/or
    using these functions.
    A maximum number must be positive: the functions raise
    [Invalid_argument] otherwise, and the configuration file is rejected.

    If [~override_configfile] is [true] (default ([false]),
    then the function will set the value even if it has been
    modified in the configuration file.
    It means that by default, these functions have no effect
    if there is a value in the configuration file.
    This gives the ability to override the values chosen by the module
    in the configuration file.
    Use [~override_configfile:true] for example if your
    Eliom module wants to change the values afterwards
    (for example in the site configuration Web interface).
*)

val set_default_max_service_sessions_per_group :
  ?override_configfile:bool -> int -> unit
(** Sets the maximum number of service sessions in a session group
    (see above).
*)

val set_default_max_volatile_data_sessions_per_group :
  ?override_configfile:bool -> int -> unit
(** Sets the maximum number of volatile data sessions in a session
    group (see above).
*)

val set_default_max_persistent_data_sessions_per_group :
  ?override_configfile:bool -> int option -> unit
(** Sets the maximum number of persistent data sessions in a session
    group (see above). [None] means "no limitation".
*)

val set_default_max_volatile_sessions_per_group :
  ?override_configfile:bool -> int -> unit
(** Sets the maximum number of volatile sessions (data and service) in a session
    group (see above).
*)

val set_default_max_service_sessions_without_group :
  ?override_configfile:bool -> int -> unit
(** Sets the maximum number of service sessions without a group in the site
    (see above). It applies at once: beyond it, the sessions used least
    recently are closed.

    @raise Invalid_argument if the number is not positive. *)

val set_default_max_volatile_data_sessions_without_group :
  ?override_configfile:bool -> int -> unit
(** Like {!set_default_max_service_sessions_without_group}, for volatile data
    sessions. *)

val set_default_max_volatile_sessions_without_group :
  ?override_configfile:bool -> int -> unit
(** Like {!set_default_max_service_sessions_without_group}, for both service
    and volatile data sessions. *)

val set_default_max_service_tab_sessions_per_group :
  ?override_configfile:bool -> int -> unit
(** Sets the maximum number of tab service sessions in a session group
    (see above).
*)

val set_default_max_volatile_data_tab_sessions_per_group :
  ?override_configfile:bool -> int -> unit
(** Sets the maximum number of volatile data tab sessions in a session
    group (see above).
*)

val set_default_max_persistent_data_tab_sessions_per_group :
  ?override_configfile:bool -> int option -> unit
(** Sets the maximum number of persistent data tab sessions in a session
    group (see above).
*)

val set_default_max_volatile_tab_sessions_per_group :
  ?override_configfile:bool -> int -> unit
(** Sets the maximum number of volatile tab sessions (data and service)
    in a session group (see above).
*)

val set_default_max_anonymous_services_per_site :
  ?override_configfile:bool -> int -> unit
(** Sets the maximum number of anonymous coservices of the global table of
    the site created during requests (500000 by default). It applies at
    once: beyond it, the coservices used least recently are removed. The
    anonymous coservices created during the initialisation of the site are
    not counted.

    @raise Invalid_argument if the number is not positive. *)

val set_max_service_states_in_parent :
  scope:Common.user_scope -> ?secure:bool -> int -> unit
(** [set_max_service_states_in_parent ~scope n] sets to [n] the
    maximum number of service states of the level of [scope] in the state
    that contains the current one:
    - with a client process scope, the number of tab sessions in the
      current browser session;
    - with a session scope, the number of browser sessions in the current
      session group; if the session is not in a group, nothing is changed
      and a warning is logged (the limit of the sessions without a group of
      the site is set by {!set_default_max_service_sessions_without_group});
    - with a session group scope, the number of session groups of the site,
      whether the current session is in a group or not. This limit is shared
      by service and data states: a group with both counts twice.

    If there are more, the ones used least recently are closed. *)

val set_max_volatile_data_states_in_parent :
  scope:Common.user_scope -> ?secure:bool -> int -> unit
(** Like {!set_max_service_states_in_parent}, for volatile data
    states. *)

val set_max_volatile_states_in_parent :
  scope:Common.user_scope -> ?secure:bool -> int -> unit
(** Like {!set_max_service_states_in_parent}, for both service
    and volatile data states. *)

(** {2 Expiration of cookies and timeouts} *)

(** {3 Cookie expiration} *)

(** The functions in this section ask the browser to set the state cookie
    expiration date, for the different kinds of session, in seconds,
    since the 1st of January 1970. [None] means the cookie will expire
    when the browser is closed. There is no way to set cookies
    for an infinite time on browsers.
    By default, Eliom sets default expiration date to
    10 years after opening the session.

    By default, it will affect regular browser cookies (sessions).
    But if you set [~cookie_level:`Client_process],
    it will only affect the client-side Eliom process (if there is one),
    which simulates some kind of "tab cookies".
*)

val set_service_cookie_exp_date :
  cookie_scope:Common.cookie_scope -> ?secure:bool -> float option -> unit
(** Sets the cookie expiration date for the current service state
    (see above).
*)

val set_volatile_data_cookie_exp_date :
  cookie_scope:Common.cookie_scope -> ?secure:bool -> float option -> unit
(** Sets the cookie expiration date for the current data state (see
    above).
*)

val set_persistent_data_cookie_exp_date :
  cookie_scope:Common.cookie_scope -> ?secure:bool -> float option -> unit Lwt.t
(** Sets the cookie expiration date for the persistent state (see
    above).
*)

(** {3 Global configuration of state timeouts} *)

(** The following functions set the timeout for states, for the
    different kinds of states.  States will be closed after
    this amount of time of inactivity from the user. [None] means no
    timeout.

    The optional parameter [?recompute_expdates] is [false] by
    default.  If you set it to [true], the expiration dates for all
    states in the table will be recomputed with the new timeout.
    That is, the difference between the new timeout and the old one
    will be added to their expiration dates (asynchronously,
    by another Lwt thread, as this can take a long time).
    States whose timeout has been set individually with
    functions like
    {!State.set_volatile_data_state_timeout} won't be affected.

    If [~scope_hierarchy] is not present,
    it is the default for all scope hierarchies,
    and in that case [recompute_expdates] is ignored. [~scope_hierarchy:None]
    means the default scope hierarchy.

    If [~override_configfile] is [true] (default ([false]),
    then the function will set the timeout even if it has been
    modified in the configuration file.
    It means that by default, these functions have no effect
    if there is a value in the configuration file.
    This gives the ability to override the values chosen by the module
    in the configuration file.
    Use [~override_configfile:true] for example if your
    Eliom module wants to change the values afterwards
    (for example in the site configuration Web interface).
*)

val set_global_volatile_state_timeout :
     cookie_scope:[< Common.cookie_scope]
  -> ?secure:bool
  -> ?recompute_expdates:bool
  -> ?override_configfile:bool
  -> float option
  -> unit
(** Sets the (server side) timeout for volatile (= "in memory") sessions (both
    service session and volatile data session).
*)

val set_global_service_state_timeout :
     cookie_scope:[< Common.cookie_scope]
  -> ?secure:bool
  -> ?recompute_expdates:bool
  -> ?override_configfile:bool
  -> float option
  -> unit
(** Sets the (server side) timeout for service states. *)

val set_default_global_service_state_timeout :
     cookie_level:[< Common.cookie_level]
  -> ?override_configfile:bool
  -> float option
  -> unit

val set_global_volatile_data_state_timeout :
     cookie_scope:[< Common.cookie_scope]
  -> ?secure:bool
  -> ?recompute_expdates:bool
  -> ?override_configfile:bool
  -> float option
  -> unit
(** Sets the (server side) timeout for volatile (= "in memory") data states.
*)

val set_default_global_volatile_data_state_timeout :
     cookie_level:[< Common.cookie_level]
  -> ?override_configfile:bool
  -> float option
  -> unit

val set_global_persistent_data_state_timeout :
     cookie_scope:[< Common.cookie_scope]
  -> ?secure:bool
  -> ?recompute_expdates:bool
  -> ?override_configfile:bool
  -> float option
  -> unit
(** Sets the (server side) timeout for persistent states.
*)

val set_default_global_persistent_data_state_timeout :
     cookie_level:[< Common.cookie_level]
  -> ?override_configfile:bool
  -> float option
  -> unit

val get_global_service_state_timeout :
  ?secure:bool -> cookie_scope:[< Common.cookie_scope] -> unit -> float option
(** Returns the (server side) timeout for service states.
*)

val get_global_volatile_data_state_timeout :
  ?secure:bool -> cookie_scope:[< Common.cookie_scope] -> unit -> float option
(** Returns the (server side) timeout for "volatile data" states.
*)

val get_global_persistent_data_state_timeout :
  ?secure:bool -> cookie_scope:[< Common.cookie_scope] -> unit -> float option
(** Returns the (server side) timeout for persistent states.
*)

(** {3 Personalizing timeouts for current state} *)

val set_service_state_timeout :
  cookie_scope:Common.cookie_scope -> ?secure:bool -> float option -> unit
(** sets the timeout for service state (server side) for current user,
   in seconds. [None] = no timeout *)

val unset_service_state_timeout :
  cookie_scope:[< Common.cookie_scope] -> ?secure:bool -> unit -> unit
(** remove the service state timeout for current user
   (and turn back to the default). *)

val get_service_state_timeout :
  cookie_scope:[< Common.cookie_scope] -> ?secure:bool -> unit -> float option
(** returns the timeout for current service state.
    [None] = no timeout
 *)

val set_volatile_data_state_timeout :
  cookie_scope:[< Common.cookie_scope] -> ?secure:bool -> float option -> unit
(** sets the (server side) timeout for volatile data state for current user,
   in seconds. [None] = no timeout *)

val unset_volatile_data_state_timeout :
  cookie_scope:[< Common.cookie_scope] -> ?secure:bool -> unit -> unit
(** remove the "volatile data" state timeout for current user
   (and turn back to the default). *)

val get_volatile_data_state_timeout :
  cookie_scope:[< Common.cookie_scope] -> ?secure:bool -> unit -> float option
(** returns the timeout for current volatile data state.
    [None] = no timeout
 *)

val set_persistent_data_state_timeout :
     cookie_scope:[< Common.cookie_scope]
  -> ?secure:bool
  -> float option
  -> unit Lwt.t
(** sets the (server side) timeout for persistent state for current user,
   in seconds. [None] = no timeout *)

val unset_persistent_data_state_timeout :
  cookie_scope:[< Common.cookie_scope] -> ?secure:bool -> unit -> unit Lwt.t
(** remove the persistent state timeout for current user
   (and turn back to the default). *)

val get_persistent_data_state_timeout :
     cookie_scope:[< Common.cookie_scope]
  -> ?secure:bool
  -> unit
  -> float option Lwt.t
(** returns the persistent state timeout for current user.
    [None] = no timeout *)

(*****************************************************************************)
(** {2 Administrating server side state} *)

(** {e Warning: Most these functions must be called when the site
    information is available, that is, either
    during a request or during the initialisation phase of the site.
    Otherwise, it will raise the exception
    {!Common.Site_information_not_available}.
    If you are using static linking, you must delay the call to this function
    until the configuration file is read, using
    {!Service.register_eliom_module}. Otherwise you will also get
    this exception.}
 *)

type 'a volatile_table
(** The type of (volatile) state data tables. *)

val create_volatile_table :
  scope:Common.user_scope -> ?secure:bool -> unit -> 'a volatile_table
(** [create_volatile_table ~scope ()] creates a table in memory, with one value
    for each session group, session or client process, according to [scope].

    This function is low level: you probably want an Eliom reference instead
    (see {!val:Reference.eref}, and {!Reference.Ext} for the data of another
    session). Read and write the table with the functions of {!Ext.Low_level},
    for a state of the same scope (otherwise they raise {!Ext.Wrong_scope}),
    given by {!Ext.current_volatile_data_state} for example. [?secure] has no
    effect on these functions: give it to {!Ext.current_volatile_data_state}.

    Call it once for each table, and not for each request. It raises
    {!Common.Site_information_not_available} if the site information is not
    available: see the warning above. *)

type 'a persistent_table
(** The type of persistent state data tables. *)

val create_persistent_table :
     scope:Common.user_scope
  -> ?secure:bool
  -> json:'a Deriving_Json.t
  -> string
  -> 'a persistent_table Lwt.t
(** [create_persistent_table ~scope ~json name] is like
    {!create_volatile_table}, but the table is stored in the database of
    {!Ocsipersist}, and its values are serialised with [json] (see
    {!Deriving_Json}). Use it with a state given by
    {!Ext.current_persistent_data_state}, for example. You probably want a
    persistent Eliom reference instead.

    The [name] is made of letters, digits and [_]. Be careful to use a name that
    no other table and no persistent Eliom reference uses, and to change it if
    you change the type of the data. *)

val discard_everything : unit -> unit Lwt.t
(** Discard all services and persistent and volatile data for every scopes. *)

(*CCC missing ~secure? *)

val discard_all : scope:Common.user_scope -> ?secure:bool -> unit -> unit Lwt.t
(** [discard_all ~scope ()] discards the services and the persistent and
    volatile data of {e all the clients} of the current site for [scope]:
    all the browser sessions (scope [`Session]) or all the client
    processes (scope [`Client_process]) of the scope hierarchy of [scope],
    not only those of the current request. Use {!discard} to close the
    state of the current client only.

    Only the states that use the global timeout are closed: a state given
    its own timeout (for example with {!set_service_state_timeout}) is
    kept. Scope [`Session_group] is not supported: nothing is closed.
    Without [?secure], it closes the secure states if the site uses
    secure cookies ([<securecookies>]), the others otherwise. *)

(*VVV missing: scope group *)

val discard_all_data :
     ?persistent:bool
  -> scope:Common.user_scope
  -> ?secure:bool
  -> unit
  -> unit Lwt.t
(** Discard server side data for all clients, for the given scope, as
    {!discard_all} does.

    If the optional parameter [?persistent] is not present,
    both the persistent and volatile data will be removed.
 *)

(*VVV missing: scope group *)
(*VVV missing ~secure? *)

val discard_all_services :
  scope:Common.user_scope -> ?secure:bool -> unit -> unit Lwt.t
(** Remove all services registered by all clients for the given scope, as
    {!discard_all} does. *)

(*VVV missing: scope group *)
(*VVV missing ~secure? *)

module Ext : sig
  exception Wrong_scope
  (** Exception raised when you try to access a reference
      belonging to a scope different to the state's scope *)

  (** Type used to describe session timeouts *)
  type timeout =
    | TGlobal  (** see global setting *)
    | TNone  (** explicitly set no timeout *)
    | TSome of float  (** timeout duration in seconds *)

  (** These types are used to get or set information about browser
      or process cookies (like timeouts). *)

  type service_cookie_info
  type data_cookie_info
  type persistent_cookie_info

  type (+'a, +'b) state
  (** The type of states. The first parameter corresponds to the scope level
      and the second one to the kind of state (volatile or persistent data,
      or service state) *)

  val volatile_data_group_state :
       ?scope:Common.session_group_scope
    -> string
    -> ([> `Session_group], [> `Data]) state
  (** [volatile_data_group_state ~scope n] returns the state corresponding to
      the group named [n] in scope [scope]. *)

  val persistent_data_group_state :
       ?scope:Common.session_group_scope
    -> string
    -> ([> `Session_group], [> `Pers]) state
  (** Same for persistent data *)

  val service_group_state :
       ?scope:Common.session_group_scope
    -> string
    -> ([> `Session_group], [> `Service]) state
  (** Same for services *)

  val current_volatile_data_state :
       ?secure:bool
    -> ?scope:Common.user_scope
    -> unit
    -> ([< Common.user_level], [< `Data]) state
  (** [current_volatile_data_state ~scope] returns the state corresponding
      to scope [scope].
      Raises [Not_found] if not connected or if no session group is set,
      or [Common.Eliom_Session_expired] if a cookie was present but
      expired.
  *)

  val current_persistent_data_state :
       ?secure:bool
    -> ?scope:Common.user_scope
    -> unit
    -> ([< Common.user_level], [< `Pers]) state Lwt.t
  (** Same for persistent data *)

  val current_service_state :
       ?secure:bool
    -> ?scope:Common.user_scope
    -> unit
    -> ([< Common.user_level], [< `Service]) state
  (** Same for services *)

  val discard_state :
    ?sitedata:Common.sitedata -> state:('a, 'b) state -> unit -> unit Lwt.t
  (** Discard external states.
      See {!fold_volatile_sub_states} for explanation about the [?sitedata]
      parameter.
  *)

  val fold_volatile_sub_states :
       ?sitedata:Common.sitedata
    -> state:([< `Session_group | `Session], ([< `Data | `Service] as 'k)) state
    -> ('a -> ([< `Session | `Client_process], 'k) state -> 'a)
    -> 'a
    -> 'a
  (** Fold all sessions in a groups, or all client processes in a session.
      If you do not call the function during
      a request or during the initialisation phase of the Eliom module,
      you must provide the extra parameter [?sitedata],
      that you can get by calling {!Request_info.get_sitedata}
      during the initialisation phase of the Eliom module.
  *)

  val iter_volatile_sub_states :
       ?sitedata:Common.sitedata
    -> state:([< `Session_group | `Session], ([< `Data | `Service] as 'k)) state
    -> (([< `Session | `Client_process], 'k) state -> unit)
    -> unit
  (** Iter on all sessions in a groups, or all client processes in a session.
      See {!fold_volatile_sub_states} for explanation about the [?sitedata]
      parameter.
  *)

  val fold_sub_states :
       ?sitedata:Common.sitedata
    -> state:
         ( [< `Session_group | `Session]
         , ([< `Data | `Pers | `Service] as 'k)
         )
         state
    -> ('a -> ([< `Session | `Client_process], 'k) state -> 'a Lwt.t)
    -> 'a
    -> 'a Lwt.t
  (** Fold all sessions in a groups, or all client processes in a session
      (volatile and persistent).
      See {!fold_volatile_sub_states} for explanation about the [?sitedata]
      parameter.
  *)

  val iter_sub_states :
       ?sitedata:Common.sitedata
    -> state:([< `Session_group | `Session], 'k) state
    -> (([< `Session | `Client_process], 'k) state -> unit Lwt.t)
    -> unit Lwt.t
  (** Iter on all sessions in a groups, or all client processes in a session
      (volatile and persistent).
      See {!fold_volatile_sub_states} for explanation about the [?sitedata]
      parameter.
  *)

  module Low_level : sig
    (** Functions to access the data of the tables created by
        {!create_volatile_table} and {!create_persistent_table}.
        Prefer using Eliom references. *)

    val get_volatile_data :
         state:([< `Session_group | `Session | `Client_process], [< `Data]) state
      -> table:'a volatile_table
      -> 'a
    (** Raises [Not_found] if no data in the table for the cookie. *)

    val get_persistent_data :
         state:([< `Session_group | `Session | `Client_process], [< `Pers]) state
      -> table:'a persistent_table
      -> 'a Lwt.t
    (** Fails with lwt exception [Not_found]
        if no data in the table for the cookie. *)

    val set_volatile_data :
         state:([< `Session_group | `Session | `Client_process], [< `Data]) state
      -> table:'a volatile_table
      -> 'a
      -> unit

    val set_persistent_data :
         state:([< `Session_group | `Session | `Client_process], [< `Pers]) state
      -> table:'a persistent_table
      -> 'a
      -> unit Lwt.t
    (** Fails with lwt exception [Not_found]
        if no data in the table for the cookie. *)

    val remove_volatile_data :
         state:([< `Session_group | `Session | `Client_process], [< `Data]) state
      -> table:'a volatile_table
      -> unit

    val remove_persistent_data :
         state:([< `Session_group | `Session | `Client_process], [< `Pers]) state
      -> table:'a persistent_table
      -> unit Lwt.t
  end

  val get_service_cookie_info :
       ?sitedata:Common.sitedata
    -> ([< Common.cookie_level], [`Service]) state
    -> service_cookie_info
  (** Get the infomration about cookies (timeouts, etc.).
      See {!fold_volatile_sub_states} for explanation about the [?sitedata]
      parameter.
  *)

  val get_volatile_data_cookie_info :
       ?sitedata:Common.sitedata
    -> ([< Common.cookie_level], [`Data]) state
    -> data_cookie_info
  (** See {!fold_volatile_sub_states} for explanation about the [?sitedata]
      parameter.
  *)

  val get_persistent_cookie_info :
    ([< Common.cookie_level], [`Pers]) state -> persistent_cookie_info Lwt.t

  val get_service_cookie_scope : cookie:service_cookie_info -> Common.user_scope

  val get_volatile_data_cookie_scope :
    cookie:data_cookie_info -> Common.user_scope

  val get_persistent_data_cookie_scope :
    cookie:persistent_cookie_info -> Common.user_scope

  val set_service_cookie_timeout :
    cookie:service_cookie_info -> float option -> unit

  val set_volatile_data_cookie_timeout :
    cookie:data_cookie_info -> float option -> unit

  val set_persistent_data_cookie_timeout :
    cookie:persistent_cookie_info -> float option -> unit Lwt.t

  val get_service_cookie_timeout : cookie:service_cookie_info -> timeout
  val get_volatile_data_cookie_timeout : cookie:data_cookie_info -> timeout

  val get_persistent_data_cookie_timeout :
    cookie:persistent_cookie_info -> timeout

  val unset_service_cookie_timeout : cookie:service_cookie_info -> unit
  val unset_volatile_data_cookie_timeout : cookie:data_cookie_info -> unit

  val unset_persistent_data_cookie_timeout :
    cookie:persistent_cookie_info -> unit Lwt.t

  val get_session_group_list : unit -> string list
  (** Returns a list containing the names of all session group
      that are available for this site. *)

  val iter_service_cookies : (service_cookie_info -> unit Lwt.t) -> unit Lwt.t
  (** Iterator on all active service cookies.
      [Lwt.pause] is called automatically after each iteration.
   *)

  val iter_volatile_data_cookies :
    (data_cookie_info -> unit Lwt.t) -> unit Lwt.t
  (** Iterator on data cookies. [Lwt.pause] is called automatically
      after each iteration.
   *)

  val iter_persistent_data_cookies :
    (persistent_cookie_info -> unit Lwt.t) -> unit Lwt.t
  (** Iterator on persistent cookies. [Lwt.pause] is called automatically
      after each iteration. *)

  val fold_service_cookies :
    (service_cookie_info -> 'b -> 'b Lwt.t) -> 'b -> 'b Lwt.t
  (** Iterator on service cookies. [Lwt.pause] is called automatically
      after each iteration.
  *)

  val fold_volatile_data_cookies :
    (data_cookie_info -> 'b -> 'b Lwt.t) -> 'b -> 'b Lwt.t
  (** Iterator on data cookies. [Lwt.pause] is called automatically
     after each iteration.
   *)

  val fold_persistent_data_cookies :
    (persistent_cookie_info -> 'b -> 'b Lwt.t) -> 'b -> 'b Lwt.t
  (** Iterator on persistent cookies. [Lwt.pause] is called automatically
     after each iteration. *)

  (**/**)

  val untype_state : ('a, 'b) state -> ('c, 'd) state
end

(*****************************************************************************)
(**/**)

(** {3 Session data (deprecated interface)} *)

(** This is the low level interface (deprecated). Use now Eliom references. *)

(** The type used for getting data from a state. *)
type 'a state_data = No_data | Data_session_expired | Data of 'a

(** {4 In memory state data} *)

val get_volatile_data : table:'a volatile_table -> unit -> 'a state_data
(** gets session data for the current session (if any).  (low level) *)

val set_volatile_data : table:'a volatile_table -> 'a -> unit
(** sets session data for the current session.  (low level) *)

val remove_volatile_data : table:'a volatile_table -> unit -> unit
(** removes session data for the current session
    (but does not close the session).
    If the session does not exist, does nothing.
    (low level)
 *)

(**/**)

(**/**)

(** {4 Persistent state data} *)

val get_persistent_data :
  table:'a persistent_table -> unit -> 'a state_data Lwt.t
(** gets persistent session data for the current persistent session (if any).
    (low level) *)

val set_persistent_data : table:'a persistent_table -> 'a -> unit Lwt.t
(** sets persistent session data for the current persistent session.
    (low level) *)

val remove_persistent_data : table:'a persistent_table -> unit -> unit Lwt.t
(** removes session data for the current persistent session
    (but does not close the session).
    If the session does not exist, does nothing.
    (low level)
 *)

(**/**)

(*
   (** {3 Default timeouts} *)

(** returns the default timeout for service sessions (server side).
    The default timeout is common for all sessions for which no other value
    has been set. At the beginning of the server, it is taken from the
    configuration file, (or set to default value).
    [None] = no timeout.
    *)
val get_default_service_session_timeout : unit -> float option

(** returns the default timeout for "volatile data" sessions (server side).
    The default timeout is common for all sessions for which no other value
    has been set. At the beginning of the server, it is taken from the
    configuration file, (or set to default value).
    [None] = no timeout.
    *)
val get_default_volatile_data_session_timeout : unit -> float option

(** returns the default timeout for sessions (server side).
    The default timeout is common for all sessions for which no other value
    has been set. At the beginning of the server, it is taken from the
    configuration file, (or set to default value).
    [None] = no timeout.
    *)
val get_default_persistent_data_session_timeout : unit -> float option

(** sets the default timeout for volatile (= "in memory")
   sessions (i.e. both service session and volatile data session)
   (server side).
   [None] = no timeout.

   Warning: this function sets the default for all sites. You should
   probably use [set_global_volatile_session_timeout] instead.
    *)
val set_default_volatile_session_timeout : float option -> unit

(** sets the default timeout for service sessions.
    [None] = no timeout.

    Warning: this function sets the default for all sites. You should
    probably use [set_global_service_session_timeout] instead.
    *)
val set_default_service_session_timeout : float option -> unit

(** sets the default timeout for "volatile data" sessions (server side).
    [None] = no timeout.

    Warning: this function sets the default for all sites. You should
    probably use [set_global_volatile_data_session_timeout] instead.
    *)
val set_default_volatile_data_session_timeout : float option -> unit

(** sets the default timeout for sessions (server side).
    [None] = no timeout.

    Warning: this function sets the default for all sites. You should
    probably use [set_global_persistent_data_session_timeout] instead.
    *)
val set_default_persistent_data_session_timeout : float option -> unit
*)

(*****************************************************************************)

(**/**)

(** {3 Other low level functions}
    You probably don't need these functions. *)

val get_persistent_data_cookie :
     cookie_scope:Common.cookie_scope
  -> ?secure:bool
  -> unit
  -> Common.Hashed_cookies.t option Lwt.t
(** returns the hashed value of the Eliom's cookies for one persistent session.
    Returns [None] is no session is active.
 *)

val get_service_cookie :
     cookie_scope:Common.cookie_scope
  -> ?secure:bool
  -> unit
  -> Common.Hashed_cookies.t option
(** returns the value of Eliom's cookies for one service session.
    Returns [None] is no session is active.
 *)

val get_volatile_data_cookie :
     cookie_scope:Common.cookie_scope
  -> ?secure:bool
  -> unit
  -> Common.Hashed_cookies.t option
(** returns the value of Eliom's cookies for one "volatile data" session.
    Returns [None] is no session is active.
 *)

(**/**)

(**/**)

(*****************************************************************************)
val number_of_service_cookies : unit -> int
val number_of_volatile_data_cookies : unit -> int
val number_of_tables : unit -> int
val number_of_table_elements : unit -> int list
val number_of_persistent_data_cookies : unit -> int Lwt.t
val number_of_persistent_tables : unit -> int
val number_of_persistent_table_elements : unit -> (string * int) list Lwt.t
(* Because of Dbm implementation, the result may be less than the expected
   result in some case (with a version of ocsipersist based on Dbm) *)

val get_global_table : unit -> Common.tables

val get_session_service_table :
     sp:Common.server_params
  -> scope:Common.user_scope
  -> ?secure:bool
  -> unit
  -> Common.tables ref

val get_session_service_table_if_exists :
     sp:Common.server_params
  -> scope:Common.user_scope
  -> ?secure:bool
  -> unit
  -> Common.tables ref
