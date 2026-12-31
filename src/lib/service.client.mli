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

(** Creation and manipulation of Eliom services.

    See the Eliom manual for a detailed introduction to the concept of
    {{!//server/services/page-types}Eliom services} and to
    {{!//clientserver/page-services}client-side service implementation}.

    The main functions about services are documented in
    {!Service_sigs.S}. *)

include Service_sigs.S

val set_client_fun :
     ?app:string
  -> service:('a, 'b, _, _, _, _, _, _, _, _, _) t
  -> ('a -> 'b -> result Lwt.t)
  -> unit

(**/**)

val reset_reload_fun : (_, _, _, _, _, _, _, _, _, _, _) t -> unit

val pre_applied_parameters :
     (_, _, _, _, _, _, _, _, _, _, _) t
  -> (string * Mod_parameters.param) list Lib.String.Table.t
     * (string * Mod_parameters.param) list

val reload_fun :
     ('a, _, _, _, _, _, _, _, _, _, _) t
  -> ('a -> unit -> result Lwt.t) Client_value.t option

module Cohttp : sig
  module Header : sig
    type t
  end
end

(* See Standalone *)

exception Not_standalone

val check_standalone : unit -> unit
(* Raises [Not_standalone] if the program has an Eliom server. *)

(* The functions of Standalone.Service *)

val standalone_create :
     ?name:string
  -> ?keep_nl_params:[`All | `Persistent | `None]
  -> ?priority:int
  -> meth:('m, 'gp, 'gn, 'pp, 'pn, 'tipo, 'gp_) meth
  -> path:('att, 'co, 'gp_) path_option
  -> unit
  -> ('gp, 'pp, 'm, 'att, 'co, non_ext, reg, 'tipo, 'gn, 'pn, non_ocaml) t

val standalone_create_attached_get :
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

val standalone_create_attached_post :
     ?name:string
  -> ?keep_nl_params:[`All | `Persistent | `None]
  -> fallback:
       ('gp, unit, get, att, non_co, non_ext, _, 'suff, 'gn, unit, non_ocaml) t
  -> post_params:('pp, [`WithoutSuffix], 'pn) Parameter.params_type
  -> unit
  -> ('gp, 'pp, post, att, co, non_ext, reg, 'suff, 'gn, 'pn, non_ocaml) t
