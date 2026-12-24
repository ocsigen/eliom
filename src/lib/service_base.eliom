(* Ocsigen
 * http://www.ocsigen.org
 * Copyright (C) 2007-2010 Vincent Balat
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

(* Manipulation of services - this code can be use on server or client side. *)

[%%shared.start]

module rec Types : Service_sigs.TYPES = Types
include Types
module Url = Lib.Url

type suff = [`WithSuffix | `WithoutSuffix]

let params_of_meth : type m gp gn pp pn x.
  (m, gp, gn, pp, pn, 'tipo, x) meth
  -> (gp, 'tipo, gn) params * (pp, [`WithoutSuffix], pn) params
  = function
  | Get gp -> gp, Parameter.unit
  | Post (gp, pp) -> gp, pp
  | Put gp -> gp, Parameter.raw_post_data
  | Delete gp -> gp, Parameter.raw_post_data

let which_meth_internal : type m gp gn pp pn tipo x.
  (m, gp, gn, pp, pn, tipo, x) meth -> m which_meth
  = function
  | Get _ -> Get'
  | Post _ -> Post'
  | Put _ -> Put'
  | Delete _ -> Delete'

let is_post : type m gp gn pp pn x. (m, gp, gn, pp, pn, _, x) meth -> bool =
  function
  | Post (_, _) -> true
  | _ -> false

let is_post' : type m. m which_meth -> bool = function
  | Post' -> true
  | _ -> false

type reload_fun = Rf_keep | Rf_client_fun

type att =
  { prefix : string
  ; (* name of the server and protocol for
                                 external links, e.g.,
                                 http://ocsigen.org *)
    subpath : Url.path
  ; (* name of the service without parameters *)
    fullpath : Url.path option ref
  ; (* full path of the service = site_dir@subpath.
       None means the service has been created before site_dir is known.
       In that case, the initialisation is deferred.  *)
    get_name : Common.att_key_serv
  ; post_name : Common.att_key_serv
  ; redirect_suffix : bool
  ; priority : int }

type non_att =
  { na_name : Common.na_key_serv
  ; keep_get_na_params : bool
    (* bool is used only for post and means "keep_get_na_params": do we
     keep GET non-attached parameters in links (if any) (31/12/2007 -
     experimental - WAS: 'a, but may be removed (was not used)) *)
  }

type 'a attached_info =
  | Attached : att -> att attached_info
  | Nonattached : non_att -> non_att attached_info

type send_appl_content =
  | XNever
  | XAlways
  | XSame_appl of string * string option
  (** Whether the service is capable to send application content or not.
    (application content has type Service.eliom_appl_answer:
    content of the application container, or xhr redirection ...).  A
    link towards a service with send_appl_content = XNever will always
    answer a regular http frame (this will stop the application if
    used in a regular link or form, but not with XHR).  XAlways means
    "for all applications" (like redirections/actions).  XSame_appl
    means "only for this application".  If there is a client side
    application, and the service has XAlways or XSame_appl when it is
    the same application, then the link (or form or change_page) will
    expect application content. *)

(* the string is the name of the application to which the service
     belongs and the option is the name of template *)

(** How a client-side program requests a service: [No_xhr], a regular HTTP
    request, which leaves the application; [Xhr], an XHR expecting
    application content; [Xhr_template t], the same with the template [t]. *)
type xhr = No_xhr | Xhr | Xhr_template of string

type service_kind =
  [`Service | `AttachedCoservice | `NonattachedCoservice | `External]

(* 'return is the value returned by the service *)
type ('get
     , 'post
     , 'meth
     , 'attached
     , 'co
     , 'ext
     , 'reg
     , +'tipo
     , 'getnames
     , 'postnames
     , 'rt)
     t =
  { pre_applied_parameters :
      (string * Mod_parameters.param) list Lib.String.Table.t
      (* non localized parameters *)
      * (string * Mod_parameters.param) list
    (* regular parameters *)
  ; get_params_type : ('get, 'tipo, 'getnames) Parameter.params_type
  ; post_params_type :
      ('post, [`WithoutSuffix], 'postnames) Parameter.params_type
  ; max_use : int option
  ; (* Max number of use of this service *)
    timeout : float option
  ; (* Timeout for this service (the service
                             will disappear if it has not been used
                             during this amount of seconds) *)
    meth : 'meth which_meth
  ; kind : service_kind
  ; info : 'attached attached_info
  ; https : bool
  ; (* force https *)
    keep_nl_params : [`All | `Persistent | `None]
  ; mutable send_appl_content : send_appl_content
    (* XNever when we create the service, then changed at registration
     :/ *)
  ; (* If the service has a client-side implementation, we put the
     generating function here: *)
    mutable client_fun :
      ('get -> 'post -> result Lwt.t) option ref Client_value.t option
    (* The function is in a client-side reference, so that it is shared
     by all occurrences of the service sent from the server.
     For some service, we cannot create the client value immediately;
     this is done later on using [internal_set_client_fun].  *)
  ; mutable reload_fun : reload_fun
  ; service_mark :
      (unit, unit, 'meth, 'attached, 'co, 'ext, 'reg, suff, unit, unit, unit) t
        Common.wrapper }
  constraint 'tipo = [< suff]

and result =
  | No_contents
  | Dom of Js_of_ocaml.Dom_html.element Js_of_ocaml.Js.t
  | Redirect :
      (unit, unit, get, _, _, _, _, [`WithoutSuffix], unit, unit, non_ocaml) t
      -> result
  | Reload_action of {hidden : bool; https : bool}

let pre_wrap s =
  { s with
    get_params_type = Parameter.wrap_param_type s.get_params_type
  ; post_params_type = Parameter.wrap_param_type s.post_params_type
  ; service_mark = Common.empty_wrapper () }

type%shared unit_service =
  ( unit
    , unit
    , get
    , att
    , non_co
    , non_ext
    , non_reg
    , [`WithoutSuffix]
    , unit
    , unit
    , non_ocaml )
    t

let service_mark () = Common.make_wrapper pre_wrap
let info {info; _} = info
let pre_applied_parameters s = s.pre_applied_parameters
let get_params_type s = s.get_params_type
let post_params_type s = s.post_params_type
let prefix s = s.prefix
let sub_path s = s.subpath
let redirect_suffix s = s.redirect_suffix

let full_path s =
  match !(s.fullpath) with
  | None ->
      raise (Common.Site_information_not_available "full_path")
  | Some a -> a

let get_name s = s.get_name
let post_name s = s.post_name
let na_name s = s.na_name
let na_keep_get_na_params s = s.keep_get_na_params
let max_use s = s.max_use
let timeout s = s.timeout
let https s = s.https
let priority s = s.priority

let internal_set_client_fun
      ~service
      (f : ('get -> 'post -> result Lwt.t) Client_value.t)
  =
  service.client_fun <- Some [%client.unsafe ref (Some ~%f)]

let is_external = function {kind = `External; _} -> true | _ -> false
let default_priority = 0
let meth {meth; _} = meth

let change_get_num service attser n =
  { service with
    service_mark = service_mark ()
  ; info = Attached {attser with get_name = n} }

(** Static directories **)
let static_dir_ ?(https = false) () =
  { pre_applied_parameters = Lib.String.Table.empty, []
  ; get_params_type =
      Parameter.suffix
        (Parameter.all_suffix Common.eliom_suffix_name)
  ; post_params_type = Parameter.unit
  ; max_use = None
  ; timeout = None
  ; kind = `Service
  ; meth = Get'
  ; info =
      Attached
        { prefix = ""
        ; subpath = [""]
        ; fullpath =
            Common.defer Request_info.get_site_dir_option
              (fun site_dir ->
                 site_dir @ [Common.eliom_suffix_internal_name])
        ; get_name = Common.SAtt_no
        ; post_name = Common.SAtt_no
        ; redirect_suffix = true
        ; priority = default_priority }
  ; https
  ; keep_nl_params = `None
  ; service_mark = service_mark ()
  ; send_appl_content = XNever
  ; client_fun = None
  ; (* It does not make sense to have a client function
                        for this service *)
    reload_fun = Rf_client_fun }

let static_dir () = static_dir_ ()
let https_static_dir () = static_dir_ ~https:true ()

let get_static_dir_ ?(https = false) ?(keep_nl_params = `None) ~get_params () =
  { pre_applied_parameters = Lib.String.Table.empty, []
  ; get_params_type =
      Parameter.suffix_prod
        (Parameter.all_suffix Common.eliom_suffix_name)
        get_params
  ; post_params_type = Parameter.unit
  ; max_use = None
  ; timeout = None
  ; kind = `Service
  ; meth = Get'
  ; info =
      Attached
        { prefix = ""
        ; subpath = [""]
        ; fullpath =
            Common.defer Request_info.get_site_dir_option
              (fun site_dir ->
                 site_dir @ [Common.eliom_suffix_internal_name])
        ; get_name = Common.SAtt_no
        ; post_name = Common.SAtt_no
        ; redirect_suffix = true
        ; priority = default_priority }
  ; https
  ; keep_nl_params
  ; service_mark = service_mark ()
  ; send_appl_content = XNever
  ; client_fun = None
  ; (* It does not make sense to have a client function
                        for this service *)
    reload_fun = Rf_client_fun }

let static_dir_with_params ?keep_nl_params ~get_params () =
  get_static_dir_ ?keep_nl_params ~get_params ()

let https_static_dir_with_params ?keep_nl_params ~get_params () =
  get_static_dir_ ~https:true ?keep_nl_params ~get_params ()

let send_appl_content s = s.send_appl_content
let set_send_appl_content s n = s.send_appl_content <- n

(* will be initialized later (in Content for now), when client
   syntax is available, with: fun f getparams -> {{ fun _ pp -> %f
   %getparams pp }} *)

let rec append_suffix l m =
  match l with
  | [] -> m
  | [a] when a = Common.eliom_suffix_internal_name -> m
  | a :: ll -> a :: append_suffix ll m

let preapply ~service getparams =
  let nlp, preapp = service.pre_applied_parameters in
  let suff, nlp, params =
    Parameter.construct_params_list_raw nlp service.get_params_type
      getparams
  in
  { service with
    service_mark = service_mark ()
  ; pre_applied_parameters = nlp, params @ preapp
  ; get_params_type = Parameter.unit
  ; info =
      (match service.info with
      | Attached k ->
          Attached
            { k with
              subpath =
                (match suff with
                | Some suff -> append_suffix k.subpath suff
                | _ -> k.subpath)
            ; fullpath =
                Common.defer
                  (fun () -> !(k.fullpath))
                  (fun fp ->
                     match suff with
                     | Some suff -> append_suffix fp suff
                     | _ -> fp) })
  ; client_fun =
      Some
        [%client.unsafe
          ref
            (match ~%service.client_fun with
            | Some {contents = Some f} -> Some (fun () pp -> f ~%getparams pp)
            | _ -> None)] }

let reload_action_aux https =
  { max_use = None
  ; timeout = None
  ; pre_applied_parameters = Lib.String.Table.empty, []
  ; get_params_type = Parameter.unit
  ; post_params_type = Parameter.unit
  ; kind = `NonattachedCoservice
  ; meth = Get'
  ; info =
      Nonattached
        {na_name = Common.SNa_void_dontkeep; keep_get_na_params = true}
  ; https
  ; keep_nl_params = `All
  ; service_mark = service_mark ()
  ; send_appl_content = XAlways
  ; client_fun = None
  ; reload_fun = Rf_keep }

let reload_action = reload_action_aux false
let reload_action_https = reload_action_aux true

let reload_action_hidden_aux https =
  let raa = reload_action_aux https in
  { raa
    (* We must create a reference for each one of the for reload
           actions *)
    with
    kind = `NonattachedCoservice
  ; meth = Get'
  ; info =
      Nonattached
        {na_name = Common.SNa_void_keep; keep_get_na_params = true} }

let reload_action_hidden = reload_action_hidden_aux false
let reload_action_https_hidden = reload_action_hidden_aux true

(*VVV Non localized parameters not implemented for client side
  services *)
let add_non_localized_get_parameters ~params ~service =
  { service with
    get_params_type = Parameter.nl_prod service.get_params_type params
  ; client_fun =
      Some
        [%client.unsafe
          ref
            (match ~%service.client_fun with
            | Some {contents = Some f} -> Some (fun (g, _) p -> f g p)
            | _ -> None)] }

let add_non_localized_post_parameters ~params ~service =
  { service with
    post_params_type = Parameter.nl_prod service.post_params_type params
  ; client_fun =
      Some
        [%client.unsafe
          ref
            (match ~%service.client_fun with
            | Some {contents = Some f} -> Some (fun g (p, _) -> f g p)
            | _ -> None)] }

let keep_nl_params s = s.keep_nl_params

let untype s =
  (s
    : ( 'get
        , 'post
        , 'meth
        , 'attached
        , 'co
        , 'ext
        , 'tipo
        , 'getnames
        , 'postnames
        , 'register
        , _ )
        t
    :> ( 'get
         , 'post
         , 'meth
         , 'attached
         , 'co
         , 'ext
         , 'tipo
         , 'getnames
         , 'postnames
         , 'register
         , _ )
         t)

type (_, _, _) path_option =
  | Path : Lib.Url.path -> (att, non_co, _) path_option
  | No_path : (non_att, co, unit) path_option

let eliom_appl_answer_content_type = "application/x-eliom"

let uniqueid =
  let r = ref (-1) in
  fun () ->
    r := !r + 1;
    !r

let new_state () =
  (* FIX: we should directly produce a string of the right length *)
  (* 72bit of entropy is large enough: CSRF-safe services are
     short-lived; with 65536 services, the probability of a collision
     is about 2^-41.  *)
  Lib.make_cryptographic_safe_string ~len:12 ()

let default_csrf_scope = function
  (* We do not use the classical syntax for default value. Otherwise,
     the type for csrf_scope was: [< Common.user_scope >
     `Session] *)
  | None -> `Session Common_base.Default_ref_hier
  | Some c -> (c :> Common.user_scope)

let attached_info = function {info = Attached k; _} -> k
let non_attached_info = function {info = Nonattached k; _} -> k

let%server no_client_fun () : _ ref Client_value.t option =
  (* It only makes sense to create a client value when in a global
     context. *)
  if Syntax.global_context ()
  then Some [%client.unsafe ref None]
  else None

let%client no_client_fun () : _ ref Client_value.t option =
  Some (ref None)

(** Create a main service (not a coservice), internal or external *)
let main_service
      ~https
      ~prefix
      ~(path : Url.path)
      ?force_site_dir
      ~kind
      ~meth
      ?(redirect_suffix = true)
      ?(keep_nl_params = `None)
      ?(priority = default_priority)
      ~get_params
      ~post_params
      ~reload_fun
      ()
  =
  { pre_applied_parameters = Lib.String.Table.empty, []
  ; get_params_type = get_params
  ; post_params_type = post_params
  ; max_use = None
  ; timeout = None
  ; meth
  ; kind
  ; info =
      Attached
        { prefix
        ; subpath = path
        ; fullpath =
            (match force_site_dir with
            | Some site_dir -> ref (Some (site_dir @ path))
            | None ->
                Common.defer Request_info.get_site_dir_option
                  (fun site_dir -> site_dir @ path))
        ; get_name = Common.SAtt_no
        ; post_name = Common.SAtt_no
        ; redirect_suffix
        ; priority }
  ; https
  ; keep_nl_params
  ; service_mark = service_mark ()
  ; send_appl_content = XNever
  ; client_fun = no_client_fun ()
  ; reload_fun }

let extern ?keep_nl_params ~prefix ~path ~meth () =
  let get_params, post_params = params_of_meth meth in
  let suffix = Parameter.contains_suffix get_params in
  let meth = which_meth_internal meth in
  main_service ~https:false (* not used for external links *)
    ~prefix
    ~path:
      (Url.remove_internal_slash
         (match suffix with
         | None -> path
         | _ -> path @ [Common.eliom_suffix_internal_name]))
    ~force_site_dir:[] ~kind:`External ~meth ?keep_nl_params
    ~redirect_suffix:false ~get_params ~post_params ~reload_fun:Rf_keep ()

let which_meth {meth; _} = meth

let which_meth_untyped (type m) (s : (_, _, m, _, _, _, _, _, _, _, _) t) =
  match which_meth s with
  | Get' -> `Get
  | Post' -> `Post
  | Put' -> `Put
  | Delete' -> `Delete

(* Creation of services, on the server and in client programs without Eliom
   server. [on_path] and [on_na] are called with the path or the name of the
   new service, for the server to check that it gets registered. *)

let plain_service
    (type m gp gn pp pn gp')
    ~on_path
    ?(https = false)
    ~path
    ?keep_nl_params
    ?priority
    ~(meth : (m, gp, gn, pp, pn, _, gp') meth)
    () =
  let get_params, post_params = params_of_meth meth
  and meth = which_meth_internal meth in
  let redirect_suffix = Parameter.contains_suffix get_params in
  let path =
    ( match redirect_suffix with
      | None -> path
      | Some _ -> path @ [Common.eliom_suffix_internal_name]
      )
    |> Url.remove_slash_at_beginning |> Url.change_empty_list
    |> Url.remove_internal_slash
  in
  on_path path;
  let reload_fun = Rf_client_fun in
  main_service ~https ~prefix:"" ~path ~kind:`Service ~meth ?redirect_suffix
    ?keep_nl_params ?priority ~get_params ~post_params ~reload_fun ()

let create_attached
    ?name
    ?(csrf_safe = false)
    ?csrf_scope
    ?csrf_secure
    ?max_use
    ?timeout
    ?(https = false)
    ?keep_nl_params
    ~fallback
    ~get_params
    ~post_params
    ~meth
    () =
  let is_post = is_post' meth in
  let csrf_scope = default_csrf_scope csrf_scope
  and get_params_type, post_params_type =
    if is_post
    then
      get_params, Parameter.add_pref_params Common.co_param_prefix post_params
    else
      Parameter.add_pref_params Common.co_param_prefix get_params, post_params
  and k = attached_info fallback in
  { pre_applied_parameters = fallback.pre_applied_parameters
  ; get_params_type
  ; post_params_type
  ; send_appl_content = fallback.send_appl_content
  ; service_mark = service_mark ()
  ; max_use
  ; timeout
  ; meth
  ; kind = `AttachedCoservice
  ; info =
      (let att_name =
         if csrf_safe
         then
           Common.SAtt_csrf_safe
             { Common.csrf_id = uniqueid ()
             ; csrf_scope :> Common.user_scope
             ; csrf_secure
             }
         else
           match name with
           | None -> Common.SAtt_anon (new_state ())
           | Some name -> Common.SAtt_named name
       in
       Attached
         { k with
           get_name = (if is_post then k.get_name else att_name)
         ; post_name = (if not is_post then k.post_name else att_name)
         }
      )
  ; https = https || fallback.https
  ; keep_nl_params =
      (match keep_nl_params with None -> fallback.keep_nl_params | Some k -> k)
  ; client_fun = no_client_fun ()
  ; reload_fun = Rf_client_fun
  }

let create_attached_get = create_attached ~meth:Get' ~post_params:Parameter.unit

let create_attached_post
    ?name
    ?csrf_safe
    ?csrf_scope
    ?csrf_secure
    ?max_use
    ?timeout
    ?https
    ?keep_nl_params
    ~fallback
    ~post_params
    () =
  let get_params = get_params_type fallback in
  create_attached ~meth:Post' ?name ?csrf_safe ?csrf_scope ?csrf_secure ?max_use
    ?timeout ?https ?keep_nl_params ~fallback ~post_params ~get_params ()

let create_attached_get_unsafe = create_attached_get
let create_attached_post_unsafe = create_attached_post

let coservice'
    (type m gp gn pp pn)
    ~on_na
    ?name
    ?(csrf_safe = false)
    ?csrf_scope
    ?csrf_secure
    ?max_use
    ?timeout
    ?(https = false)
    ?(keep_nl_params = `Persistent)
    ~(meth : (m, gp, gn, pp, pn, _, unit) meth)
    () =
  let get_params, post_params = params_of_meth meth in
  let meth = which_meth_internal meth and is_post = is_post meth in
  let csrf_scope = default_csrf_scope csrf_scope in
  let na_name =
    if csrf_safe
    then
      if is_post
      then
        Common.SNa_post_csrf_safe
          { Common.csrf_id = uniqueid ()
          ; csrf_scope :> Common.user_scope
          ; csrf_secure
          }
      else
        Common.SNa_get_csrf_safe
          { Common.csrf_id = uniqueid ()
          ; csrf_scope :> Common.user_scope
          ; csrf_secure
          }
    else
      match name, is_post with
      | None, true -> Common.SNa_post' (new_state ())
      | None, false -> Common.SNa_get' (new_state ())
      | Some name, true -> Common.SNa_post_ name
      | Some name, false -> Common.SNa_get_ name
  in
  on_na na_name;
  { max_use
  ; timeout
  ; pre_applied_parameters = Lib.String.Table.empty, []
  ; get_params_type =
      Parameter.add_pref_params Common.na_co_param_prefix get_params
  ; post_params_type = post_params
  ; meth
  ; kind = `NonattachedCoservice
  ; info = Nonattached {na_name; keep_get_na_params = true}
  ; https
  ; keep_nl_params
  ; send_appl_content = XNever
  ; service_mark = service_mark ()
  ; client_fun = no_client_fun ()
  ; reload_fun = Rf_client_fun
  }

let create
    ~on_path
    ~on_na
    ?name
    ?(csrf_safe = false)
    ?csrf_scope
    ?csrf_secure
    ?max_use
    ?timeout
    ?(https = false)
    ?(keep_nl_params = `Persistent)
    ?priority
    (type m gp gn pp pn gp' att_ co_ ext_ reg_ rr)
    ~(meth : (m, gp, gn, pp, pn, _, gp') meth)
    ~(path : (att_, co_, gp') path_option)
    () : (gp, pp, m, att_, co_, ext_, reg_, _, gn, pn, rr) t =
  match path with
  | Path path ->
      plain_service ~on_path ~https ~keep_nl_params ?priority ~path ~meth ()
  | No_path ->
      coservice' ~on_na ?name ~csrf_safe ?csrf_scope ?csrf_secure ?max_use
        ?timeout ~https ~keep_nl_params ~meth ()
