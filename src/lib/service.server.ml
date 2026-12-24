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

include Service_base

(* Services created during the initialisation of a site must be registered
   then. *)
let on_path path =
  if Common.get_sp_option () = None
  then
    match Common.global_register_allowed () with
    | Some current_site_data ->
        Common.add_unregistered (current_site_data ()) path
    | None -> raise (Common.Site_information_not_available "service")

let on_na na_name =
  match Common.get_sp_option (), Common.global_register_allowed () with
  | None, Some current_site_data ->
      Common.add_unregistered_na (current_site_data ()) na_name
  | _ -> ()

let create
    ?name
    ?csrf_safe
    ?csrf_scope
    ?csrf_secure
    ?max_use
    ?timeout
    ?https
    ?keep_nl_params
    ?priority
    ~meth
    ~path
    () =
  create ~on_path ~on_na ?name ?csrf_safe ?csrf_scope ?csrf_secure ?max_use
    ?timeout ?https ?keep_nl_params ?priority ~meth ~path ()

let create_attached_get_unsafe = create_attached_get
let create_attached_post_unsafe = create_attached_post
let create_unsafe = create
let create_ocaml = create

let attach :
       fallback:
         ( unit
         , unit
         , get
         , att
         , _
         , non_ext
         , 'rg1
         , [< suff]
         , unit
         , unit
         , 'return1
         )
         t
    -> service:
         ( 'get
         , 'post
         , 'gp
         , non_att
         , co
         , non_ext
         , 'rg2
         , ([< `WithoutSuffix] as 'sf)
         , 'gn
         , 'pn
         , 'return
         )
         t
    -> unit
    -> ('get, 'post, 'gp, att, co, non_ext, non_reg, 'sf, 'gn, 'pn, 'return) t =
 fun ~fallback ~service () ->
  let {na_name; _} = non_attached_info service in
  let fallbackkind = attached_info fallback in
  let open Common in
  let error_msg =
    "attach is not implemented for this kind of service. Please report a bug \
     if you need this."
  in
  let get_name =
    match na_name with
    | SNa_get_ s -> SAtt_na_named s
    | SNa_get' s -> SAtt_na_anon s
    | SNa_get_csrf_safe a -> SAtt_na_csrf_safe a
    | SNa_post_ _ -> fallbackkind.get_name (*VVV check *)
    | SNa_post' _ -> fallbackkind.get_name (*VVV check *)
    | SNa_post_csrf_safe _ -> fallbackkind.get_name (*VVV check *)
    | _ -> failwith error_msg
  (*VVV Do we want to make possible to attach POST na coservices
          on GET attached coservices? *)
  and post_name =
    match na_name with
    | SNa_get_ _ -> SAtt_no
    | SNa_get' _ -> SAtt_no
    | SNa_get_csrf_safe _ -> SAtt_no
    | SNa_post_ s -> SAtt_na_named s
    | SNa_post' s -> SAtt_na_anon s
    | SNa_post_csrf_safe a -> SAtt_na_csrf_safe a
    | _ -> failwith error_msg
  in
  { service with
    service_mark = service_mark ()
  ; kind = `AttachedCoservice
  ; pre_applied_parameters = fallback.pre_applied_parameters
  ; info = Attached {fallbackkind with get_name; post_name}
  }

exception Wrong_session_table_for_CSRF_safe_coservice

let eliom_appl_answer_content_type = "application/x-eliom"

(* If there is a client side process, we do an XHR with tab cookies *)
let xhr_with_cookies s =
  if is_external s
  then No_xhr
  else
    match s.send_appl_content with
    | XAlways | XSame_appl (_, None) -> Xhr
    | XNever ->
        No_xhr
        (* actually this will be tested again later in
              get_onload_form_creators *)
    | XSame_appl (_, Some tmpl) -> Xhr_template tmpl

(* Some an = current_page_appl_name *)
(* for now we do not know the current_page_appl_name.  We will know it
   only after calling send.  In case it is not the same name, we will
   not send the onload_form_creator_info. *)

let register_eliom_module name f =
  Ocsigen_base.Loader.set_module_init_function name f

exception Unregistered_CSRF_safe_coservice

let register_delayed_get_or_na_coservice
    ~sp {Common.csrf_id = k; csrf_scope = scope; csrf_secure = secure} =
  let f =
    try
      let table =
        !(State.get_session_service_table_if_exists ~sp
            ~scope:(scope :> Common.user_scope)
            ?secure ()
         )
      in
      Lib.Int.Table.find k table.Common.csrf_get_or_na_registration_functions
    with Not_found -> (
      let table = State.get_global_table () in
      try
        Lib.Int.Table.find k table.Common.csrf_get_or_na_registration_functions
      with Not_found -> raise Unregistered_CSRF_safe_coservice
    )
  in
  f ~sp

let register_delayed_post_coservice
    ~sp {Common.csrf_id = k; csrf_scope = scope; csrf_secure = secure} getname =
  let f =
    try
      let table =
        !(State.get_session_service_table_if_exists ~sp
            ~scope:(scope :> Common.user_scope)
            ?secure ()
         )
      in
      Lib.Int.Table.find k table.Common.csrf_post_registration_functions
    with Not_found -> (
      let table = State.get_global_table () in
      try Lib.Int.Table.find k table.Common.csrf_post_registration_functions
      with Not_found -> raise Unregistered_CSRF_safe_coservice
    )
  in
  f ~sp getname

let set_delayed_get_or_na_registration_function tables k f =
  tables.Common.csrf_get_or_na_registration_functions <-
    Lib.Int.Table.add k f tables.Common.csrf_get_or_na_registration_functions

let set_delayed_post_registration_function tables k f =
  tables.Common.csrf_post_registration_functions <-
    Lib.Int.Table.add k f tables.Common.csrf_post_registration_functions

let remove_service
    table (type m a) (service : (_, _, m, a, _, _, _, _, _, _, _) t) =
  match info service with
  | Attached attser ->
      let key_kind = which_meth_untyped service in
      let attserget = get_name attser in
      let attserpost = post_name attser in
      let sgpt = get_params_type service in
      let sppt = post_params_type service in
      Route.remove_service table (sub_path attser)
        {Common.key_state = attserget, attserpost; Common.key_meth = key_kind}
        ( if attserget = Common.SAtt_no || attserpost = Common.SAtt_no
          then Parameter.(anonymise_params_type sgpt, anonymise_params_type sppt)
          else 0, 0
        )
  | Nonattached naser ->
      let na_name = na_name naser in
      Route.remove_naservice table na_name

let unregister
    ?scope ?secure (type m) (service : (_, _, m, _, _, _, _, _, _, _, _) t) =
  let sp = Common.get_sp_option () in
  match scope with
  | None | Some `Site ->
      let table =
        match sp with
        | None -> (
          match Common.global_register_allowed () with
          | Some get_current_sitedata ->
              let sitedata = get_current_sitedata () in
              sitedata.Common.global_services
          | _ -> raise (Common.Site_information_not_available "unregister")
        )
        | Some _ -> State.get_global_table ()
      in
      remove_service table service
  | Some (#Common.user_scope as scope) -> (
    match sp with
    | None ->
        raise
          (failwith
             "Unregistering service for non global scope must be done during a \
              request"
          )
    | Some sp ->
        let table = !(State.get_session_service_table ~sp ?secure ~scope ()) in
        remove_service table service
  )

let allow_unregistered (type a) (service : (_, _, _, a, _, _, reg, _, _, _, _) t)
    =
  match Common.get_sp_option (), Common.global_register_allowed () with
  | None, Some current_site_data -> (
      let sitedata = current_site_data () in
      match info service with
      | Attached attser when service.kind = `Service ->
          Common.remove_unregistered sitedata (sub_path attser)
      | Attached _ ->
          (* Attached coservices are not recorded: their path is the one of
             their fallback, which must stay recorded. *)
          ()
      | Nonattached naser ->
          Common.remove_unregistered_na sitedata (na_name naser)
    )
  | _ -> ()

let client_fun _ = None
let has_client_fun _ = false
