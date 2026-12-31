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

include Service_base

let xhr_with_cookies s =
  if is_external s
  then No_xhr
  else
    match s.send_appl_content with
    | XNever -> No_xhr
    | XSame_appl (appl, _) when appl <> Process.get_application_name () ->
        No_xhr
    | XAlways | XSame_appl (_, None) -> Xhr
    | XSame_appl (_, Some tmpl) -> Xhr_template tmpl

let client_fun service =
  match service.client_fun with Some f -> !f | None -> None

let has_client_fun service = client_fun service <> None

let set_client_fun ?app ~service f =
  (* A standalone program is the only application *)
  if !Common.has_server
  then
    Option.iter
      (fun name -> service.send_appl_content <- XSame_appl (name, None))
      app;
  match service.client_fun with
  | Some r -> r := Some f
  | None -> service.client_fun <- Some (ref (Some f))

let reload_fun : type gp pp.
    (gp, pp, _, _, _, _, _, _, _, _, _) t -> (gp -> unit -> result Lwt.t) option
    =
 fun service ->
  match Parameter.is_unit (post_params_type service) with
  | Parameter.U_yes -> (
    match service with
    | {client_fun = Some {contents = Some f}; reload_fun = Rf_client_fun; _} ->
        Some f
    | _ -> None
  )
  | _ -> None

let reset_reload_fun service = service.reload_fun <- Rf_keep

let register_delayed_get_or_na_coservice ~sp:_ _ =
  failwith "CSRF coservice not implemented client side for now"

let register_delayed_post_coservice ~sp:_ _ _getname =
  failwith "CSRF coservice not implemented client side for now"

exception Not_standalone

let check_standalone () = if !Common.has_server then raise Not_standalone

(* Without Eliom server, there is no site to register the services in. Only
   the client program answers them: links and forms must never leave it. *)
let standalone_create ?name ?keep_nl_params ?priority ~meth ~path () =
  check_standalone ();
  let service =
    create ~on_path:ignore ~on_na:ignore ?name ?keep_nl_params ?priority ~meth
      ~path ()
  in
  set_send_appl_content service XAlways;
  service

let standalone_create_attached_get
    ?name ?keep_nl_params ~fallback ~get_params () =
  check_standalone ();
  create_attached_get ?name ?keep_nl_params ~fallback ~get_params ()

let standalone_create_attached_post
    ?name ?keep_nl_params ~fallback ~post_params () =
  check_standalone ();
  create_attached_post ?name ?keep_nl_params ~fallback ~post_params ()

module Cohttp = struct
  module Header = struct
    type t
  end
end
