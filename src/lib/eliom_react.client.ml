(* Ocsigen
 * http://www.ocsigen.org
 * Copyright (C) 2010-2011
 * Raphaël Proust
 * Pierre Chambart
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

(* Module for event unwrapping *)
open Lwt.Syntax
open Js_of_ocaml

let section = Logs.Src.create "eliom:react"

type channel = Channel : _ Comet.Channel.t -> channel

class type finalization_registry = object
  method register : 'a. 'a -> channel -> unit Js.meth
end

(* Closes a channel once a value has been garbage collected. Gc.finalise does
   nothing in JavaScript and in WebAssembly, and Gc.finalise_last does nothing
   in WebAssembly. *)
let close_when_collected =
  let registry : finalization_registry Js.t Js.Optdef.t =
    Js.Optdef.map Js.Unsafe.global##._FinalizationRegistry
      (fun finalization_registry ->
        new%js finalization_registry
          (Js.wrap_callback (fun (Channel channel) ->
               Comet.Channel.close channel
           )
          )
    )
  in
  fun v channel ->
    Js.Optdef.iter registry (fun registry -> registry##register v channel)

(* [push] has its optional argument, otherwise the caller would create a closure *)
let rec read ~(push : ?step:React.step -> _ -> unit) ~on_error channel =
  Lwt.try_bind
    (fun () -> Lwt_stream.get channel)
    (function
      | Some v ->
          (try push v with exn -> !Lwt.async_exception_hook exn);
          read ~push ~on_error channel
      | None -> Lwt.return_unit
      )
    on_error

(* The event of the messages of [channel], which is closed when nothing uses the
   event anymore. Lwt_react.E.of_stream needs Gc.finalise for that, and it only
   cancels the thread that reads the stream, which does not close a channel.

   React keeps the function given to [React.E.map], and so [token], as long as
   something depends on the event. It does not keep the event itself.

   Nothing else must keep [token]. In JavaScript, the closures created by the
   same call of a function keep the variables of each other. So what lasts until
   the channel is closed must use no closure of this function: the registry
   holds the channel, [read] is not a local function, and [on_error] should be
   defined outside of the caller. The closure given to [Lwt.async] is released
   after the pause: [Lwt.async] then waits for the end of [read], but with a
   function of its own.
*)
let event_of_channel ~on_error channel =
  let messages, push = React.E.create () in
  let token = ref 0 in
  close_when_collected token (Channel channel);
  Lwt.async (fun () ->
      (* Let the caller use the event before the first message *)
      let* () = Lwt.pause () in
      read ~push ~on_error channel
  );
  (* [incr] is a use of [token] that no compiler removes *)
  React.E.map (fun v -> incr token; v) messages

module Down = struct
  type 'a t = 'a React.E.t

  let handle_react_exn, set_handle_react_exn_function =
    let pp_exn_option ppf = function
      | Some exn -> Format.fprintf ppf "@\n%s" (Printexc.to_string exn)
      | None -> ()
    in
    let r =
      ref (fun ?exn () ->
          let s =
            "Exception during comet with react. Customize this with \
             Eliom_react.set_handle_react_exn_function. "
          in
          Logs.msg ~src:section Logs.Debug (fun fmt ->
              fmt "%s%a" s pp_exn_option exn
          );
          Lwt.return_unit
      )
    in
    (fun ~exn () -> !r ~exn ()), fun f -> r := f

  (* We want to catch more exceptions here than the usual exceptions caught
     in Comet. For example Channel_full. *)
  let on_error exn =
    let* () = handle_react_exn ~exn () in
    Lwt.fail exn

  let internal_unwrap (channel, _unwrapper) =
    (* The code that reacts to the event can belong to any page *)
    Client_history.outside_page @@ fun () -> event_of_channel ~on_error channel

  let () = Unwrap.register_unwrapper Common.react_down_unwrap_id internal_unwrap
end

module Up = struct
  type 'a t = 'a -> unit Lwt.t

  let internal_unwrap (service, _unwrapper) x =
    Lwt.map ignore (Client.call_service ~service () x)

  let () = Unwrap.register_unwrapper Common.react_up_unwrap_id internal_unwrap
end

module S = struct
  module Down = struct
    type 'a t = 'a React.S.t

    let on_error exn =
      Logs.warn ~src:section (fun fmt ->
          fmt "a signal of the server stops@\n%s" (Printexc.to_string exn)
      );
      Lwt.return_unit

    let internal_unwrap (channel, value, _unwrapper) =
      Client_history.outside_page @@ fun () ->
      event_of_channel ~on_error channel
      |> React.S.hold ~eq:(fun _ _ -> false) value

    let () =
      Unwrap.register_unwrapper Common.signal_down_unwrap_id internal_unwrap
  end
end

let force_link = ()
