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

open Js_of_ocaml

exception Looping_redirection
exception Failed_request of int
exception Program_terminated
exception Non_xml_content

val redirect_get :
  ?window_name:string -> ?window_features:string -> string -> unit

val redirect_post :
  ?window_name:string -> string -> (string * Mod_parameters.param) list -> unit

val redirect_put :
  ?window_name:string -> string -> (string * Mod_parameters.param) list -> unit

val redirect_delete :
  ?window_name:string -> string -> (string * Mod_parameters.param) list -> unit

type 'a result

val xml_result : Dom.element Dom.document Js.t result
val string_result : string result
val locked : bool React.signal
val lock : unit -> unit
val unlock : unit -> unit

module Additional_headers : sig
  val add : string -> string -> unit
  val remove : string -> unit
end

val send :
     ?with_credentials:bool
  -> ?expecting_process_page:bool
  -> ?cookies_info:bool * string list
  -> ?get_args:(string * string) list
  -> ?post_args:(string * Mod_parameters.param) list
  -> ?override_method:[`GET | `POST | `HEAD | `PUT | `DELETE | `OPTIONS | `PATCH]
  -> ?progress:(int -> int -> unit)
  -> ?upload_progress:(int -> int -> unit)
  -> ?override_mime_type:string
  -> string
  -> 'a result
  -> (string * 'a option) Lwt.t

val send_get_form :
     ?with_credentials:bool
  -> ?expecting_process_page:bool
  -> ?cookies_info:bool * string list
  -> ?get_args:(string * string) list
  -> ?post_args:(string * Mod_parameters.param) list
  -> ?progress:(int -> int -> unit)
  -> ?upload_progress:(int -> int -> unit)
  -> ?override_mime_type:string
  -> ?submitter:Dom_html.element Js.t
  -> Dom_html.formElement Js.t
  -> string
  -> 'a result
  -> (string * 'a option) Lwt.t
(** [send_get_form form url result] sends the fields of [form] to [url]
    through XHR, in the query string, after [~get_args]. With
    [~post_args], the request is a POST whose body holds [~post_args],
    the fields staying in the query string. [~submitter] is the button
    that submitted [form], the [submitter] of its submit event: its name
    and value are sent, before the fields, as a native submission sends
    them. An image button sends instead the point of the click in the
    image, as [name.x] and [name.y], or [x] and [y] when it has no name.
    This point is the one that the client program recorded for the last
    click on this button, (0, 0) if there is none. *)

val send_post_form :
     ?with_credentials:bool
  -> ?expecting_process_page:bool
  -> ?cookies_info:bool * string list
  -> ?get_args:(string * string) list
  -> ?post_args:(string * Mod_parameters.param) list
  -> ?progress:(int -> int -> unit)
  -> ?upload_progress:(int -> int -> unit)
  -> ?override_mime_type:string
  -> ?submitter:Dom_html.element Js.t
  -> Dom_html.formElement Js.t
  -> string
  -> 'a result
  -> (string * 'a option) Lwt.t
(** [send_post_form form url result] is like {!send_get_form} but sends
    the fields of [form] in the body of a POST request, before
    [~post_args]. [~get_args] go in the query string. *)

val submitter : #Dom_html.event Js.t -> Dom_html.element Js.t option
(** The button that submitted a form, if any, from the submit event. *)

val submitter_args :
     (Js.js_string Js.t -> 'a)
  -> Dom_html.element Js.t option
  -> (string * 'a) list
(** The parameters that a button adds to the form it submits. See
    {!send_get_form}. *)

val forget_image_button_click : unit -> unit
(** Forgets the point of the last click on an image button, once the form is
    submitted. {!send_get_form} and {!send_post_form} do it. *)

val http_get :
     ?with_credentials:bool
  -> ?expecting_process_page:bool
  -> ?cookies_info:bool * string list
  -> ?progress:(int -> int -> unit)
  -> ?upload_progress:(int -> int -> unit)
  -> ?override_mime_type:string
  -> string
  -> (string * string) list
  -> 'a result
  -> (string * 'a option) Lwt.t

val http_post :
     ?with_credentials:bool
  -> ?expecting_process_page:bool
  -> ?cookies_info:bool * string list
  -> ?progress:(int -> int -> unit)
  -> ?upload_progress:(int -> int -> unit)
  -> ?override_mime_type:string
  -> string
  -> (string * Mod_parameters.param) list
  -> 'a result
  -> (string * 'a option) Lwt.t

val http_put :
     ?with_credentials:bool
  -> ?expecting_process_page:bool
  -> ?cookies_info:bool * string list
  -> ?progress:(int -> int -> unit)
  -> ?upload_progress:(int -> int -> unit)
  -> ?override_mime_type:string
  -> string
  -> (string * Mod_parameters.param) list
  -> 'a result
  -> (string * 'a option) Lwt.t

val http_delete :
     ?with_credentials:bool
  -> ?expecting_process_page:bool
  -> ?cookies_info:bool * string list
  -> ?progress:(int -> int -> unit)
  -> ?upload_progress:(int -> int -> unit)
  -> ?override_mime_type:string
  -> string
  -> (string * Mod_parameters.param) list
  -> 'a result
  -> (string * 'a option) Lwt.t

val get_cookie_info_for_uri_js : Js.js_string Js.t -> bool * string list
val max_redirection_level : int

(**/**)

val nl_template :
  ( string
  , [`WithoutSuffix]
  , [`One of string] Parameter.param_name
  )
  Parameter.non_localized_params

val nl_template_string : string
val section : Logs.src

val track_image_button_clicks : unit -> unit
(** [track_image_button_clicks ()] records the point of each click on an
    image button of the document, which the image button sends when it
    submits a form. [Client] calls it once, when the program starts. *)
