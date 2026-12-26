(* Ocsigen
 * http://www.ocsigen.org
 * Copyright (C) 2010 Vincent Balat
 * Copyright (C) 2011 Jérôme Vouillon, Grégoire Henry, Pierre Chambart
 * Copyright (C) 2012 Benedikt Becker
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

open Lwt.Syntax
open Js_of_ocaml

(* == Low-level: call service. *)

type request =
  [ `Get of string * (string * Mod_parameters.param) list
  | `Post of string * (string * Mod_parameters.param) list * Request.contents
  | `Put of string * (string * Mod_parameters.param) list * Request.contents
  | `Delete of string * (string * Mod_parameters.param) list * Request.contents
  ]

let create_request__
    ?absolute
    ?absolute_path
    ?https
    (type m)
    ~(service : (_, _, m, _, _, _, _, _, _, _, _) Service.t)
    ?hostname
    ?port
    ?fragment
    ?keep_nl_params
    ?nl_params
    ?keep_get_na_params
    get_params
    post_params =
  let path, get_params, fragment, contents =
    match
      Parameter.raw_post_data_opt (Service.post_params_type service) post_params
    with
    | None ->
        let path, get_params, fragment, post_params =
          Eliom_uri.make_post_uri_components__ ?absolute ?absolute_path ?https
            ~service ?hostname ?port ?fragment ?keep_nl_params ?nl_params
            ?keep_get_na_params get_params post_params
        in
        path, get_params, fragment, `Form post_params
    | Some data -> (
      match
        Eliom_uri.make_post_uri_components_ ?absolute ?absolute_path ?https
          ~service ?hostname ?port ?fragment ?keep_nl_params ?nl_params
          ?keep_get_na_params get_params ()
      with
      | path, get_params, fragment, [] -> path, get_params, fragment, `Raw data
      | _, _, _, _ :: _ ->
          (* The name of the service would be in the body *)
          invalid_arg "Raw POST data needs a service with a path"
    )
  in
  let uri =
    Eliom_uri.make_string_uri_from_components (path, get_params, fragment)
  in
  uri, get_params, contents

let create_request_
    (type m)
    ?absolute
    ?absolute_path
    ?https
    ~(service : (_, _, m, _, _, _, _, _, _, _, _) Service.t)
    ?hostname
    ?port
    ?fragment
    ?keep_nl_params
    ?nl_params
    ?keep_get_na_params
    get_params
    post_params =
  (* TODO: allow get_get_or_post service to return also the service
     with the correct subtype. Then do use Eliom_uri.make_string_uri
     and Eliom_uri.make_post_uri_components instead of
     Eliom_uri.make_string_uri_ and
     Eliom_uri.make_post_uri_components__ *)
  match Service.which_meth service with
  | Service.Get' ->
      let ((_, get_params, _) as components) =
        Eliom_uri.make_uri_components ?absolute ?absolute_path ?https ~service
          ?hostname ?port ?fragment ?keep_nl_params ?nl_params get_params
      in
      let uri = Eliom_uri.make_string_uri_from_components components in
      `Get (uri, get_params)
  | Service.Post' ->
      `Post
        (create_request__ ?absolute ?absolute_path ?https ~service ?hostname
           ?port ?fragment ?keep_nl_params ?nl_params ?keep_get_na_params
           get_params post_params
        )
  | Service.Put' ->
      `Put
        (create_request__ ?absolute ?absolute_path ?https ~service ?hostname
           ?port ?fragment ?keep_nl_params ?nl_params ?keep_get_na_params
           get_params post_params
        )
  | Service.Delete' ->
      `Delete
        (create_request__ ?absolute ?absolute_path ?https ~service ?hostname
           ?port ?fragment ?keep_nl_params ?nl_params ?keep_get_na_params
           get_params post_params
        )

let send_request
    ?with_credentials
    ?expecting_process_page
    ?cookies_info
    ?headers
    ?progress
    ?upload_progress
    ?override_mime_type
    request
    result =
  let override_method, uri, contents =
    match request with
    | `Get (uri, _) -> None, uri, None
    | `Post (uri, _, contents) -> Some `POST, uri, Some contents
    | `Put (uri, _, contents) -> Some `PUT, uri, Some contents
    | `Delete (uri, _, contents) -> Some `DELETE, uri, Some contents
  in
  Request.send ?with_credentials ?expecting_process_page ?cookies_info ?contents
    ?override_method ?headers ?progress ?upload_progress ?override_mime_type uri
    result

let raw_call_service
    ?absolute
    ?absolute_path
    ?https
    ~service
    ?hostname
    ?port
    ?fragment
    ?keep_nl_params
    ?nl_params
    ?keep_get_na_params
    ?headers
    ?progress
    ?upload_progress
    ?override_mime_type
    get_params
    post_params =
  (* with_credentials = true is necessary for client side apps when
     we want the Eliom server to be different from the server for
     static files (if any). For example when testing a mobile app
     in a browser, with Cordova's Web server.
     Also set with_credentials to true in CORS configuration.
  *)
  let with_credentials = not (Service.is_external service) in
  let request =
    create_request_ ?absolute ?absolute_path ?https ~service ?hostname ?port
      ?fragment ?keep_nl_params ?nl_params ?keep_get_na_params get_params
      post_params
  in
  let cookies_info = Eliom_uri.make_cookies_info (https, service) in
  send_request ~with_credentials ?cookies_info ?headers ?progress
    ?upload_progress ?override_mime_type request Request.string_result

let call_service
    ?absolute
    ?absolute_path
    ?https
    ~service
    ?hostname
    ?port
    ?fragment
    ?keep_nl_params
    ?nl_params
    ?keep_get_na_params
    ?headers
    ?progress
    ?upload_progress
    ?override_mime_type
    get_params
    post_params =
  let* _, content =
    raw_call_service ?absolute ?absolute_path ?https ~service ?hostname ?port
      ?fragment ?keep_nl_params ?nl_params ?keep_get_na_params ?headers
      ?progress ?upload_progress ?override_mime_type get_params post_params
  in
  Lwt.return (Option.value content ~default:"")

(* == Leave an application. *)

let exit_to
    ?window_name
    ?window_features
    ?absolute
    ?absolute_path
    ?https
    ~service
    ?hostname
    ?port
    ?fragment
    ?keep_nl_params
    ?nl_params
    ?keep_get_na_params
    get_params
    post_params =
  match
    create_request_ ?absolute ?absolute_path ?https ~service ?hostname ?port
      ?fragment ?keep_nl_params ?nl_params ?keep_get_na_params get_params
      post_params
  with
  | `Get (uri, _) -> Request.redirect_get ?window_name ?window_features uri
  | `Post (uri, _, `Form post_params) ->
      Request.redirect_post ?window_name uri post_params
  | `Put (uri, _, `Form post_params) ->
      Request.redirect_put ?window_name uri post_params
  | `Delete (uri, _, `Form post_params) ->
      Request.redirect_delete ?window_name uri post_params
  | `Post (_, _, `Raw _) | `Put (_, _, `Raw _) | `Delete (_, _, `Raw _) ->
      Lib.raise_error ~section:Request.section
        "cannot leave the application with raw POST data"

let window_open
    ~window_name
    ?window_features
    ?absolute
    ?absolute_path
    ?https
    ~service
    ?hostname
    ?port
    ?fragment
    ?keep_nl_params
    ?nl_params
    ?keep_get_na_params
    get_params =
  match
    create_request_ ?absolute ?absolute_path ?https ~service ?hostname ?port
      ?fragment ?keep_nl_params ?nl_params ?keep_get_na_params get_params ()
  with
  | `Get (uri, _) ->
      Dom_html.window##(open_ (Js.string uri) window_name
                          (Js.Opt.option window_features)
                       )
  | `Post (_, _, _) -> assert false
  | `Put (_, _, _) -> assert false
  | `Delete (_, _, _) -> assert false
