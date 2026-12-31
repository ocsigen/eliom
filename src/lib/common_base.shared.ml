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

open Lib

exception Site_information_not_available of string

(* Backwards-compatible alias.  The Eliom_ prefix is redundant under
   the Eliom.Common namespace; new code should use
   Site_information_not_available directly. *)
exception Eliom_site_information_not_available = Site_information_not_available

(******************************************************************)

[@@@warning "-39"]

type scope_hierarchy =
  | User_hier of string
  | Default_ref_hier
  | Default_comet_hier
[@@deriving json]

type user_scope =
  [ `Session_group of scope_hierarchy
  | `Session of scope_hierarchy
  | `Client_process of scope_hierarchy ]
[@@deriving json]

[@@@warning "+39"]

type scope = [`Site | user_scope]
type all_scope = [scope | `Global | `Request]
type global_scope = [`Global]
type site_scope = [`Site]
type session_group_scope = [`Session_group of scope_hierarchy]
type session_scope = [`Session of scope_hierarchy]
type client_process_scope = [`Client_process of scope_hierarchy]
type request_scope = [`Request]

(******************************************************************)
type user_level = [`Session_group | `Session | `Client_process]

[@@@warning "-39"]

type cookie_level = [`Session | `Client_process] [@@deriving json]

[@@@warning "+39"]

type cookie_scope =
  [`Session of scope_hierarchy | `Client_process of scope_hierarchy]

let level_of_user_scope : [< user_scope] -> [> user_level] = function
  | `Session _ -> `Session
  | `Session_group _ -> `Session_group
  | `Client_process _ -> `Client_process

let cookie_level_of_user_scope : [< user_scope] -> [> cookie_level] = function
  | `Session _ | `Session_group _ -> `Session
  | `Client_process _ -> `Client_process

let cookie_scope_of_user_scope : [< user_scope] -> [> cookie_scope] = function
  | `Session n | `Session_group n -> `Session n
  | `Client_process n -> `Client_process n

let scope_hierarchy_of_user_scope : [< user_scope] -> scope_hierarchy = function
  | `Session n | `Session_group n | `Client_process n -> n

(* The key in the table of states. For cookies scopes, it is also the
   information in the cookie name, without the kind of session, and with the
   scope level (that is not in the cookie name). *)
[@@@warning "-39"]

type full_state_name =
  {user_scope : user_scope; secure : bool; site_dir_str : string}
[@@deriving json]

[@@@warning "+39"]

module Full_state_name_table = Map.Make (struct
  type t = full_state_name

  let compare = compare
end)

(* The state cookies sent by a request, for each kind of state. The keys of
   the tables are the full state names. *)
type state_cookies =
  { service_cookies : string Full_state_name_table.t
  ; data_cookies : string Full_state_name_table.t
  ; persistent_cookies : string Full_state_name_table.t
  }

let no_state_cookies =
  { service_cookies = Full_state_name_table.empty
  ; data_cookies = Full_state_name_table.empty
  ; persistent_cookies = Full_state_name_table.empty
  }

(******************************************************************)
(* Service kinds: *)
(* A CSRF-safe coservice, whose registration is delayed until a link or a
   form to it is created *)
type csrf_info =
  { csrf_id : int  (** Unique id *)
  ; csrf_scope : user_scope
        (** Scope of the delayed registration, if the service is registered
            in the global table *)
  ; csrf_secure : bool option
        (** [?secure] parameter of the delayed registration, likewise *)
  }

type att_key_serv =
  | SAtt_no (* regular service *)
  | SAtt_named of string (* named coservice *)
  | SAtt_anon of string (* anonymous coservice *)
  | SAtt_csrf_safe of csrf_info (* CSRF safe anonymous coservice *)
  (* The following three are for non-attached coservices
     that have been attached on a service afterwards *)
  | SAtt_na_named of string
  | SAtt_na_anon of string
  | SAtt_na_csrf_safe of csrf_info

type na_key_serv =
  | SNa_no (* no na information *)
  | SNa_void_keep (* void coservice that keeps GET na parameters *)
  | SNa_void_dontkeep (* void coservice that does not keep GET na parameters *)
  | SNa_get_ of string (* named *)
  | SNa_post_ of string (* named *)
  | SNa_get' of string (* anonymous *)
  | SNa_post' of string (* anonymous *)
  | SNa_get_csrf_safe of csrf_info
  (* CSRF safe anonymous coservice *)
  | SNa_post_csrf_safe of csrf_info
(* CSRF safe anonymous coservice *)

(* the same, for incoming requests: *)
type att_key_req =
  | RAtt_no (* no coservice information *)
  | RAtt_named of string (* named coservice *)
  | RAtt_anon of string
(* anonymous coservice *)

type na_key_req =
  | RNa_no (* no na information *)
  | RNa_get_ of string (* named *)
  | RNa_post_ of string (* named *)
  | RNa_get' of string (* anonymous *)
  | RNa_post' of string
(* anonymous *)

let att_key_serv_of_req = function
  | RAtt_no -> SAtt_no
  | RAtt_named s -> SAtt_named s
  | RAtt_anon s -> SAtt_anon s

let na_key_serv_of_req = function
  | RNa_no -> SNa_no
  | RNa_post' s -> SNa_post' s
  | RNa_get' s -> SNa_get' s
  | RNa_post_ s -> SNa_post_ s
  | RNa_get_ s -> SNa_get_ s

(*****************************************************************************)
let defaultpagename = "./"
(* should be "" but this does not work with firefox.
   "index" works but one page may have two different URLs *)

let eliom_suffix_name = "__eliom_suffix"
let eliom_suffix_internal_name = "__(suffix service)__"
let eliom_nosuffix_page = "__eliom_suffix__"
let naservice_num = "__eliom_na__num"
let naservice_name = "__eliom_na__name"
let get_state_param_name = "__eliom__"
let post_state_param_name = "__eliom_p__"
let get_numstate_param_name = "__eliom_n__"
let post_numstate_param_name = "__eliom_np__"
let co_param_prefix = "__co_eliom_"
let na_co_param_prefix = "__na_eliom_"
let nl_param_prefix = "__nl_"
let pnl_param_prefix = nl_param_prefix ^ "p_"
let npnl_param_prefix = nl_param_prefix ^ "n_"
let eliom_internal_nlp_prefix = "__eliom"
let tab_cookies_param_name = "__eliom_P_tab_cookies"
let to_be_considered_as_get_param_name = "__eliom_P_was_GET"
let appl_name_cookie_name = "__eliom_appl_name"
let appl_name_header_name = "X-Eliom-Application"
let full_xhr_redir_header = "X-Eliom-Location-Full"
let half_xhr_redir_header = "X-Eliom-Location-Half"
let response_url_header = "X-Eliom-Url"
let set_tab_cookies_header_name = "X-Eliom-Set-Process-Cookies"
let tab_cookies_header_name = "X-Eliom-Process-Cookies"

(* Cookie substitutes for iOS WKWebView *)
let cookie_substitutes_header_name = "X-Eliom-Cookie-Substitutes"
let set_cookie_substitutes_header_name = "X-Eliom-Set-Cookie-Substitutes"
let tab_cpi_header_name = "X-Eliom-Process-Info"
let expecting_process_page_name = "X-Eliom-Expecting-Process-Page"
let base_elt_id = "eliom_base_elt"
let nl_is_persistent n = n.[0] = 'p'

(*****************************************************************************)

[@@@warning "-39"]

type client_process_info =
  { cpi_ssl : bool
  ; cpi_hostname : string
  ; cpi_server_port : int
  ; cpi_original_full_path : string list
  }
[@@deriving json]

[@@@warning "+39"]

type sess_info =
  { si_other_get_params : (string * string) list
  ; si_all_get_params : (string * string) list
  ; si_all_post_params : (string * string) list option
  ; si_all_file_params : (string * file_info) list option
  ; si_state_cookies : state_cookies (* the state cookies sent by the request *)
  ; si_secure_state_cookies : state_cookies (* the same, for secure cookies *)
  ; si_state_cookies_tab : state_cookies (* the same, for tab cookies *)
  ; si_secure_state_cookies_tab : state_cookies
  ; si_tab_cookies : string Ocsigen_cookie_map.Map_inner.t
  ; si_nonatt_info : na_key_req
  ; si_state_info : att_key_req * att_key_req
  ; si_previous_extension_error : int
        (* HTTP error code sent by previous extension (default: 404) *)
  ; si_na_get_params : (string * string) list Lazy.t
  ; si_nl_get_params : (string * string) list String.Table.t
  ; si_nl_post_params : (string * string) list String.Table.t
  ; si_nl_file_params : (string * file_info) list String.Table.t
  ; si_persistent_nl_get_params : (string * string) list String.Table.t Lazy.t
  ; si_all_get_but_na_nl : (string * string) list Lazy.t
  ; si_all_get_but_nl : (string * string) list
  ; si_ignored_get_params : (string * string) list
  ; si_ignored_post_params : (string * string) list
  ; si_client_process_info : client_process_info option
  ; si_expect_process_data : bool Lazy.t
  }

type eliom_js_page_data =
  { ejs_global_data : (Runtime.global_data * Wrap.unwrapper) option
  ; ejs_request_data : Runtime.request_data
  ; (* Event handlers *)
    ejs_event_handler_table : Runtime.RawXML.event_handler_table
  ; (* Client Attributes *)
    ejs_client_attrib_table : Runtime.RawXML.client_attrib_table
  ; (* Session info *)
    ejs_sess_info : sess_info
  }

(************ unwrapping identifiers *********************)

let tyxml_unwrap_id_int = Runtime.tyxml_unwrap_id_int
let () = assert (tyxml_unwrap_id_int = 1)
let comet_channel_unwrap_id_int = 2
let react_up_unwrap_id_int = 3
let react_down_unwrap_id_int = 4
let signal_down_unwrap_id_int = 5
let bus_unwrap_id_int = 6
let client_value_unwrap_id_int = Runtime.client_value_unwrap_id_int
let () = assert (client_value_unwrap_id_int = 7)
let global_data_unwrap_id_int = Runtime.global_data_unwrap_id_int
let () = assert (global_data_unwrap_id_int = 8)
let server_function_unwrap_id_int = 9

(* Client values created during site initialisation (register_site_init
   callbacks, e.g. set_ignored_params or the Comet fallback services) are
   flushed under this synthetic compilation unit, so that they are not
   attributed to whichever module happens to close the next server section
   (which may not be linked on the client). The client consumes this section
   in do_request_data. *)
let site_init_compilation_unit_id = "__eliom_site_init__"

type node_ref = string

(****** *)

(* CCC take care: this must remain of the same syntax as non localised
   non persistent get parameter name *)
let nl_get_appl_parameter = "__nl_n_eliom-process.p"

(* make a path by going up when there is a '..' *)
let make_actual_path path =
  let rec aux accu path =
    match accu, path with
    | [], ".." :: path' -> aux accu path'
    | _ :: accu', ".." :: path' -> aux accu' path'
    | _, a :: path' -> aux (a :: accu) path'
    | _, [] -> accu
  in
  match path with
  | "" :: path -> "" :: List.rev (aux [] path)
  | _ -> List.rev (aux [] path)

let is_client_app = ref false

(* False when there is no Eliom server at all: standalone mode of client
   programs *)
let has_server = ref true

(* Special version for non localized parameters *)
let prefixlength = String.length nl_param_prefix
let prefixlengthminusone = prefixlength - 1

let split_nl_prefix_param l =
  let rec aux other map = function
    | [] -> map, other
    | ((n, _) as a) :: l ->
        if
          String.first_diff n nl_param_prefix 0 prefixlengthminusone
          = prefixlength
        then
          try
            let last = String.index_from n prefixlength '.' in
            let nl_param_name =
              String.sub n prefixlength (last - prefixlength)
            in
            let previous =
              try String.Table.find nl_param_name map with Not_found -> []
            in
            aux other (String.Table.add nl_param_name (a :: previous) map) l
          with Invalid_argument _ | Not_found -> aux (a :: other) map l
        else aux (a :: other) map l
  in
  aux [] String.Table.empty l

(* Split parameter list, removing those whose name starts with pref *)
let split_prefix_param pref l =
  List.partition (fun (n, _) -> String.starts_with ~prefix:pref n) l

(* Remove all parameters whose name starts with pref *)
let remove_prefixed_param pref l =
  List.filter (fun (n, _) -> not (String.starts_with ~prefix:pref n)) l

let remove_na_prefix_params l =
  remove_prefixed_param na_co_param_prefix l
  |> List.remove_assoc naservice_name
  |> List.remove_assoc naservice_num

let filter_na_get_params =
  List.filter @@ fun (s, (_ : string)) ->
  s = naservice_name || s = naservice_num
  || String.starts_with ~prefix:na_co_param_prefix s

(* The parameters of a request that identify its service *)
type service_params =
  { svc_nonatt_info : na_key_req
  ; svc_state_info : att_key_req * att_key_req  (** GET and POST states *)
  ; svc_get_params : (string * string) list
  ; svc_other_get_params : (string * string) list
  ; svc_na_get_params : (string * string) list Lazy.t
  ; svc_post_params : (string * string) list
  }

(* Removes from the GET and POST parameters of a request the ones that
   identify its non-attached service or its state *)
let get_service_params get_params post_params =
  let post_naservice_name, na_post_params =
    try
      let n, pp = List.assoc_remove naservice_num post_params in
      RNa_post' n, pp
    with Not_found -> (
      try
        let n, pp = List.assoc_remove naservice_name post_params in
        RNa_post_ n, pp
      with Not_found -> RNa_no, []
    )
  in
  match post_naservice_name with
  | RNa_post_ _ | RNa_post' _ ->
      (* POST non attached coservice *)
      { svc_nonatt_info = post_naservice_name
      ; svc_state_info = RAtt_no, RAtt_no
      ; svc_get_params = []
      ; svc_other_get_params = get_params
      ; svc_na_get_params =
          lazy
            ( try
                ( try naservice_name, List.assoc naservice_name get_params
                  with Not_found ->
                    naservice_num, List.assoc naservice_num get_params
                  )
                :: fst (split_prefix_param na_co_param_prefix get_params)
              with Not_found -> []
            )
      ; svc_post_params = na_post_params
      }
  | _ -> (
      let get_naservice_name, na_name_num, (na_get_params, other_get_params) =
        try
          let n, gp = List.assoc_remove naservice_num get_params in
          ( RNa_get' n
          , [naservice_num, n]
          , split_prefix_param na_co_param_prefix gp )
        with Not_found -> (
          try
            let n, gp = List.assoc_remove naservice_name get_params in
            ( RNa_get_ n
            , [naservice_name, n]
            , split_prefix_param na_co_param_prefix gp )
          with Not_found -> RNa_no, [], ([], get_params)
        )
      in
      match get_naservice_name with
      | RNa_get_ _ | RNa_get' _ ->
          (* GET non attached coservice *)
          { svc_nonatt_info = get_naservice_name
          ; svc_state_info = RAtt_no, RAtt_no
          ; svc_get_params = na_get_params
          ; svc_other_get_params = other_get_params
          ; svc_na_get_params = lazy (na_name_num @ na_get_params)
          ; svc_post_params = []
          }
          (* Not possible to have POST parameters
                     without naservice_num
                     if there is a GET naservice_num
            *)
      | _ ->
          let post_state, post_params =
            try
              let s, pp =
                List.assoc_remove post_numstate_param_name post_params
              in
              RAtt_anon s, pp
            with Not_found -> (
              try
                let s, pp =
                  List.assoc_remove post_state_param_name post_params
                in
                RAtt_named s, pp
              with Not_found -> RAtt_no, post_params
            )
          in
          let get_state, (get_params, other_get_params) =
            try
              let s, gp =
                List.assoc_remove get_numstate_param_name get_params
              in
              RAtt_anon s, split_prefix_param co_param_prefix gp
            with Not_found -> (
              try
                let s, gp = List.assoc_remove get_state_param_name get_params in
                RAtt_named s, split_prefix_param co_param_prefix gp
              with Not_found -> RAtt_no, (get_params, [])
            )
          in
          { svc_nonatt_info = RNa_no
          ; svc_state_info = get_state, post_state
          ; svc_get_params = get_params
          ; svc_other_get_params = other_get_params
          ; svc_na_get_params = lazy (na_name_num @ na_get_params)
          ; svc_post_params = post_params
          }
    )

exception Eliom_404

(** Service called with wrong parameter names *)

exception Eliom_Wrong_parameter
exception Eliom_duplicate_registration of string
exception Eliom_page_erasing of string

type 'a dircontent = Empty | Table of 'a direlt ref String.Table.t
and 'a direlt = Dir of 'a dircontent ref | File of 'a ref

let empty_dircontent () = Empty

(* The services of a site registered during one reload of the site, with one
   priority *)
type 'a service_table =
  {st_generation : int; st_priority : int; st_content : 'a dircontent ref}

type meth = [`Get | `Post | `Put | `Delete | `Other]
type page_table_key = {key_state : att_key_serv * att_key_serv; key_meth : meth}
type anon_params_type = int

exception Eliom_Typing_Error of (string * exn) list

type ('params, 'result) service =
  { (* unique_id, computed from parameters type.  must be the same even
     if the actual service reference is different (after reloading the
     site) so that it replaces the former one *)
    s_id : anon_params_type * anon_params_type
  ; mutable s_max_use : int option
  ; s_expire : (float * float ref) option
  ; s_f : bool -> 'params -> 'result Lwt.t
  }

type 'a to_and_of = {of_string : string -> 'a; to_string : 'a -> string}

(* gets backtrace up until the first slot in the backtrace which mentions
     Lwt, which is usually where the backtrace is no longer informative *)
let backtrace_lwt =
  let lwt_slot_re = Re.Str.regexp "Called from Lwt." in
  fun skip ->
    let stack = Printexc.get_callstack 16 in
    let stack_length = Printexc.raw_backtrace_length stack in
    let rec loop acc i =
      if i >= stack_length
      then acc
      else
        match
          let open Printexc in
          Slot.format i @@ convert_raw_backtrace_slot
          @@ get_raw_backtrace_slot stack i
        with
        | Some s ->
            if Re.Str.string_match lwt_slot_re s 0
            then acc
            else loop (s :: acc) (i + 1)
        | None -> loop acc (i + 1)
    in
    List.rev @@ loop [] skip
