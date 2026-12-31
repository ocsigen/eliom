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

(* This file is for client-side comet-programming. *)

open Lwt.Syntax
open Js_of_ocaml
open Lib
module Ecb = Comet_base

let section = Logs.Src.create "eliom:comet"

(* The current time, in milliseconds *)
let now_ms () = Js.to_float (new%js Js.date_now)##getTime

module Configuration = struct
  (* The time between two requests when idle, [slope * t + offset] seconds
     after [t] seconds of idleness, at most [cap] *)
  type idle_policy = {slope : float; offset : float; cap : float}

  let idle_delay {slope; offset; cap} t = min ((slope *. t) +. offset) cap
  let always_active = {slope = 0.; offset = 0.; cap = 0.}

  type configuration_data =
    { active_until_timeout : bool
    ; time_between_request_unfocused : idle_policy list option
    ; (* A list containing [always_active] means always active
           None means: no request
           The list is here if there are several configurations
           (we take the min of all values, for a given t)
      *)
      time_after_unfocus : float
    ; time_between_request : float
    }

  let default_configuration =
    { active_until_timeout = false
    ; time_between_request_unfocused =
        Some [{slope = 0.5; offset = 60.; cap = 600.}]
    ; time_after_unfocus = 180.
    ; time_between_request = 0.
    }

  type t = int

  let configuration_table = Hashtbl.create 1
  let global_configuration = ref default_configuration

  let config_min c1 c2 =
    { active_until_timeout = c1.active_until_timeout || c2.active_until_timeout
    ; time_between_request_unfocused =
        ( match
            c1.time_between_request_unfocused, c2.time_between_request_unfocused
          with
        | Some l1, Some l2 -> Some (l1 @ l2)
        | Some v, None | None, Some v -> Some v
        | None, None -> None
        )
    ; time_after_unfocus = max c1.time_after_unfocus c2.time_after_unfocus
    ; time_between_request = min c1.time_between_request c2.time_between_request
    }

  let get_configuration () =
    Hashtbl.fold
      (fun _ c acc ->
        Some (match acc with None -> c | Some acc -> config_min c acc)
      )
      configuration_table None
    |> Option.value ~default:default_configuration

  let update_configuration_waiter, update_configuration_waker =
    let t, u = Lwt.wait () in
    ref t, ref u

  let update_configuration () =
    global_configuration := get_configuration ();
    let t, u = Lwt.wait () in
    update_configuration_waiter := t;
    let wakener = !update_configuration_waker in
    update_configuration_waker := u;
    Lwt.wakeup wakener ()

  let get () = !global_configuration

  let drop_configuration c =
    Hashtbl.remove configuration_table c;
    update_configuration ()

  let new_configuration : unit -> t =
    let r = ref 0 in
    fun () ->
      incr r;
      Hashtbl.add configuration_table !r default_configuration;
      update_configuration ();
      !r

  let set_fun c f =
    try
      Hashtbl.replace configuration_table c
        (f (Hashtbl.find configuration_table c));
      update_configuration ()
    with Not_found -> ()

  let set_always_active conf v =
    set_fun conf (fun c ->
        { c with
          time_between_request_unfocused =
            (if v then Some [always_active] else None)
        }
    )

  let set_timeout conf v =
    set_fun conf (fun c -> {c with time_after_unfocus = v})

  let set_active_until_timeout conf v =
    set_fun conf (fun c -> {c with active_until_timeout = v})

  let set_time_between_requests conf v =
    set_fun conf (fun c -> {c with time_between_request = v})

  let set_time_between_requests_when_idle conf (slope, offset, cap) =
    set_fun conf (fun c ->
        {c with time_between_request_unfocused = Some [{slope; offset; cap}]}
    )

  let sleep_before_next_request focused is_idle active_waiter =
    let time = Sys.time () in
    let sleep_duration () =
      if is_idle ()
      then
        match (get ()).time_between_request_unfocused, focused () with
        | Some (p :: l), Some start ->
            let now = now_ms () in
            (* time from idle start *)
            let t =
              max 0. (((now -. start) *. 0.001) -. (get ()).time_after_unfocus)
            in
            List.fold_left
              (fun v p -> min v (idle_delay p t))
              (idle_delay p t) l
        | _ -> 0.
        (* Configuration changed.
                     We do not sleep and we'll see later. (?) *)
      else (get ()).time_between_request
    in
    let rec aux t =
      let* () =
        Lwt.pick
          [ Js_of_ocaml_lwt.Lwt_js.sleep t
          ; !update_configuration_waiter
          ; active_waiter ()
          ]
      in
      let remaining_time = sleep_duration () -. (Sys.time () -. time) in
      if remaining_time > 0. then aux remaining_time else Lwt.return_unit
    in
    let sleep_duration = sleep_duration () in
    if sleep_duration <= 0. then Lwt.return_unit else aux sleep_duration
end

exception Restart
exception Channel_closed
exception Channel_full
exception Comet_error of string

let handle_exn, set_handle_exn_function =
  let closed = ref false in
  let r =
    ref (fun ?exn () ->
        let s =
          "Unknown exception during comet. Customize this with \
           Comet.set_handle_exn_function. "
        in
        match exn with
        | Some exn -> raise_error ~section ~exn "%s" s
        | None ->
            Logs.debug ~src:section (fun fmt -> fmt "%s" s);
            Lwt.return_unit
    )
  in
  ( (fun ?exn () ->
      if not !closed
      then (
        closed := true;
        (* The user may have left the page that reads the channel *)
        Client_history.outside_page @@ fun () -> !r ?exn ()
      )
      else Lwt.return_unit
    )
  , fun f -> r := f )

type chan_id = string
type stateless_message = (chan_id * (string * int) Ecb.channel_data) list

(* A message received on a channel, with its index in the channel for
   stateless channels *)
type message =
  { msg_chan_id : chan_id
  ; msg_index : int option
  ; msg_data : string Ecb.channel_data
  }

module Service_handler : sig
  type 'a t
  type 'a kind
  type stateless
  type stateful

  val stateless : stateless kind
  val stateful : stateful kind
  val make : Ecb.comet_service -> 'a kind -> 'a t

  val wait_data : 'a t -> message list Lwt.t
  (** Returns the messages received in the last request. If the
      channel is stateless, it also returns the message number in [msg_index] *)

  val activate : 'a t -> unit
  val is_active : 'a t -> [`Active | `Inactive | `Idle]
  val restart : 'a t -> unit
  val add_channel_stateful : stateful t -> chan_id -> unit

  val add_channel_stateless :
    stateless t -> chan_id -> Ecb.stateless_kind -> unit

  val close : 'a t -> chan_id -> unit
end = struct
  type activity =
    { mutable active : [`Inactive | `Active | `Idle]
          (** [!hd.active] is true when the [hd] channel handler is
            receiving data.
            Idle means that the window is not active but we want to
            keep updated from time to time. *)
    ; mutable focused : float option
          (** [focused] is None when the page is visible and Some [t]
            when the page became hidden at time [t] (in ms) *)
    ; mutable active_waiter : unit Lwt.t
          (** [active_waiter] terminates when the page get visible *)
    ; mutable active_wakener : unit Lwt.u
    ; mutable restart_waiter : Ecb.answer Lwt.t
    ; mutable restart_wakener : Ecb.answer Lwt.u
    ; mutable active_channels : int Lib.String.Table.t
          (** The number of readers of each channel *)
    }

  type stateful_state = int ref (* id of the next request *)

  type stateless_channel =
    { position : Ecb.position  (** The next message to receive *)
    ; history : Ecb.position option
          (** The last messages, for a new reader: the other readers have already
              received them *)
    }

  type stateless_state = stateless_channel Lib.String.Table.t ref

  type channel_state =
    | Stateful_state of stateful_state
    | Stateless_state of stateless_state

  type kind' = Stateful | Stateless
  type 'a kind = kind'
  type stateless
  type stateful

  let stateless : stateless kind = Stateless
  let stateful : stateful kind = Stateful

  type 'a t =
    { hd_service : Ecb.comet_service
    ; hd_state : channel_state
    ; hd_activity : activity
    }

  let add_listener target event f =
    let listener = Dom_html.handler (fun _ -> f (); Js._true) in
    (* Note: no [Dom_html.(...)] local open here: since js_of_ocaml 6.4 it
       would resolve [listener] to [Dom_html.listener] instead of the local
       binding. *)
    ignore (Dom_html.addEventListener target event listener Js._false)

  let add_visibility_change_listener f =
    Dom_html.(add_listener document (Event.make "visibilitychange") f)

  let set_activity hd v =
    if Lib.String.Table.is_empty hd.hd_activity.active_channels
    then hd.hd_activity.active <- `Inactive
    else if v <> hd.hd_activity.active
    then
      match v with
      | `Inactive -> hd.hd_activity.active <- `Inactive
      | _ ->
          hd.hd_activity.active <- v;
          let t, u = Lwt.wait () in
          hd.hd_activity.active_waiter <- t;
          let wakener = hd.hd_activity.active_wakener in
          hd.hd_activity.active_wakener <- u;
          Lwt.wakeup wakener ()

  let is_active hd = hd.hd_activity.active

  let document_hidden () =
    Js.Optdef.case
      Js.Unsafe.global##.document##.hidden
      (fun () -> false)
      Js.to_bool

  (** register callbacks to 'visibility' events of the root
      window. That way, we can tell when the client is active or not and do
      calls to the server only if it is active *)
  let handle_visibility handler =
    let resume_activity () =
      if handler.hd_activity.focused <> None
      then (
        handler.hd_activity.focused <- None;
        set_activity handler `Active
      )
    in
    let suspend_activity () =
      if handler.hd_activity.focused = None
      then handler.hd_activity.focused <- Some (now_ms ())
    in
    let visibility_change_callback () =
      if document_hidden () then suspend_activity () else resume_activity ()
    in
    add_visibility_change_listener visibility_change_callback

  let expected_activity hd =
    match hd.hd_activity.focused with
    | None -> `Active
    | Some t ->
        let tbru =
          (Configuration.get ()).Configuration.time_between_request_unfocused
        in
        (* The combined configuration holds the idle policies of all the
           configurations, and the most active one applies *)
        let always_active =
          match tbru with
          | Some l -> List.mem Configuration.always_active l
          | None -> false
        in
        if always_active
        then `Active
        else
          let now = now_ms () in
          if
            now -. t
            < (Configuration.get ()).Configuration.time_after_unfocus *. 1000.
          then `Active
          else if tbru = None (* Always inactive when idle *)
          then `Inactive
          else `Idle

  let activate hd =
    (* Make sure visibility status is up to date *)
    if document_hidden ()
    then (
      if hd.hd_activity.focused = None
      then
        hd.hd_activity.focused <-
          Some
            (now_ms ()
            -. ((Configuration.get ()).Configuration.time_after_unfocus *. 1000.)
            )
    )
    else hd.hd_activity.focused <- None;
    set_activity hd (expected_activity hd)

  let restart hd =
    let act = hd.hd_activity in
    let t, u = Lwt.wait () in
    act.restart_waiter <- t;
    let wakener = act.restart_wakener in
    act.restart_wakener <- u;
    Lwt.wakeup_exn wakener Restart;
    activate hd

  let max_retries = 10
  let initial_delay = 0.5 (* seconds *)
  let jitter = 0.25
  let multiplier = sqrt 2.
  let max_delay = 4. (* seconds *)

  let delay i =
    min max_delay (initial_delay *. (multiplier ** float i))
    *. (1. +. (jitter *. (Random.float 2. -. 1.)))

  let call_service_after_load_end service queue p =
    match p with
    | _, Ecb.Stateful (Ecb.Commands commands) ->
        queue := List.rev_append (Array.to_list commands) !queue;
        (* Close together the channels that are closed at the same time. The
           other commands do not wait: a reader needs them. *)
        let is_close = function
          | Ecb.Close _ -> true
          | Ecb.Register _ -> false
        in
        let* () =
          if Array.for_all is_close commands
          then Lwt.pause ()
          else Lwt.return_unit
        in
        let* () = Client.wait_load_end () in
        let q = !queue in
        if q <> []
        then (
          queue := [];
          Client.call_service ~service ()
            (false, Ecb.Stateful (Ecb.Commands (Array.of_list (List.rev q))))
        )
        else Lwt.return ""
    | _ ->
        let* () = Client.wait_load_end () in
        Client.call_service ~service () p

  let make_request hd =
    match hd.hd_state with
    | Stateful_state count -> Ecb.Stateful (Ecb.Request_data !count)
    | Stateless_state map ->
        let l =
          Lib.String.Table.fold
            (fun channel {position; history} l ->
              let l = (channel, position) :: l in
              (* First, as a new reader begins with the first message that it
                 receives *)
              match history with
              | Some history -> (channel, history) :: l
              | None -> l
            )
            !map []
        in
        Ecb.Stateless (Array.of_list l)

  let stop_waiting hd chan_id =
    hd.hd_activity.active_channels <-
      Lib.String.Table.remove chan_id hd.hd_activity.active_channels;
    if Lib.String.Table.is_empty hd.hd_activity.active_channels
    then set_activity hd `Inactive

  let update_stateful_state hd message =
    match hd.hd_state with
    | Stateful_state r ->
        incr r;
        List.iter
          (function
            | _chan_id, Ecb.Data _ -> ()
            | _chan_id, Ecb.Closed ->
                Logs.warn ~src:section (fun fmt ->
                    fmt
                      "update_stateful_state: received Closed: should not \
                       happen, this is an eliom bug, please report it"
                )
            | chan_id, Ecb.Full -> stop_waiting hd chan_id
            )
          message
    | Stateless_state _ ->
        raise (Comet_error "update_stateful_state on stateless one")

  let set_position pos value =
    match pos with
    | Ecb.Newest _ -> Ecb.Newest value
    | Ecb.After _ -> Ecb.After value
    | Ecb.Last None -> Ecb.Newest value
    | Ecb.Last (Some _) -> Ecb.After value

  let position_value pos =
    match pos with Ecb.Newest i | Ecb.After i -> i | Ecb.Last _ -> 0

  let close_all_channels hd =
    let s = hd.hd_activity.active_channels in
    Lib.String.Table.iter (fun chan_id _ -> stop_waiting hd chan_id) s;
    Lib.String.Table.fold
      (fun chan_id _ l ->
        {msg_chan_id = chan_id; msg_index = None; msg_data = Ecb.Closed} :: l
      )
      s []

  let update_stateless_state hd (message : stateless_message) =
    match hd.hd_state with
    | Stateless_state r ->
        let table =
          List.fold_left
            (fun table -> function
              | chan_id, Ecb.Data (_, index) -> (
                try
                  let channel = Lib.String.Table.find chan_id table in
                  let position =
                    if position_value channel.position < index + 1
                    then set_position channel.position (index + 1)
                    else channel.position
                  in
                  Lib.String.Table.add chan_id {position; history = None} table
                with Not_found -> table
              )
              | chan_id, Ecb.Closed | chan_id, Ecb.Full ->
                  stop_waiting hd chan_id;
                  Lib.String.Table.remove chan_id table
            )
            !r message
        in
        r := table
    | Stateful_state _ ->
        raise (Comet_error "update_stateless_state on stateful one")

  let call_service
      ({hd_activity; hd_service = Ecb.Comet_service (srv, queue); _} as hd) =
    let* () =
      Configuration.sleep_before_next_request
        (fun () -> hd_activity.focused)
        (fun () -> hd_activity.active = `Idle)
        (fun () -> hd_activity.active_waiter)
    in
    (* The last channel may have been closed during the sleep *)
    if hd_activity.active = `Inactive
    then Lwt.fail Restart
    else
      let request = make_request hd in
      let* s =
        call_service_after_load_end srv queue
          (hd_activity.active = `Idle, request)
      in
      Lwt.return (Deriving_Json.from_string Ecb.answer_json s)

  let drop_message_index =
    let aux = function
      | chan, Ecb.Data (m, i) ->
          {msg_chan_id = chan; msg_index = Some i; msg_data = Ecb.Data m}
      | chan, ((Ecb.Closed | Ecb.Full) as m) ->
          {msg_chan_id = chan; msg_index = None; msg_data = m}
    in
    List.map aux

  let add_no_index =
    List.map (fun (chan, m) ->
        {msg_chan_id = chan; msg_index = None; msg_data = m}
    )

  let update_activity ?(timeout = false) hd =
    if
      hd.hd_activity.active <> `Inactive
      && (timeout
         || not (Configuration.get ()).Configuration.active_until_timeout
         )
    then set_activity hd (expected_activity hd)

  let wait_data hd : message list Lwt.t =
    let rec aux retries =
      if hd.hd_activity.active = `Inactive
      then
        let* () = hd.hd_activity.active_waiter in
        aux 0
      else
        Lwt.try_bind
          (fun () -> Lwt.pick [call_service hd; hd.hd_activity.restart_waiter])
          (fun s ->
            match s with
            | Ecb.Timeout ->
                update_activity ~timeout:true hd;
                aux 0
            | Ecb.State_closed -> Lwt.return (close_all_channels hd)
            | Ecb.Comet_error e -> Lwt.fail (Comet_error e)
            | Ecb.Stateless_messages l ->
                let l = Array.to_list l in
                update_stateless_state hd l;
                Lwt.return (drop_message_index l)
            | Ecb.Stateful_messages l ->
                let l = Array.to_list l in
                update_stateful_state hd l;
                Lwt.return (add_no_index l)
          )
          (fun e ->
            match e with
            | Request.Failed_request (0 | 502 | 504) ->
                if retries > max_retries
                then (
                  Logs.warn ~src:section (fun fmt -> fmt "connection failure");
                  set_activity hd `Inactive;
                  aux 0
                )
                else
                  let* () = Js_of_ocaml_lwt.Lwt_js.sleep (delay retries) in
                  aux (retries + 1)
            | Restart ->
                Logs.info ~src:section (fun fmt -> fmt "restart");
                aux 0
            | exn ->
                Logs.warn ~src:section (fun fmt ->
                    fmt "connection failure@\n%s" (Printexc.to_string exn)
                );
                let* () = handle_exn ~exn () in
                Lwt.fail exn
          )
    in
    update_activity hd; aux 0

  let call_commands {hd_service = Ecb.Comet_service (srv, queue); _} command =
    ignore
      (Lwt.catch
         (fun () ->
           call_service_after_load_end srv queue
             (false, Ecb.Stateful (Ecb.Commands command))
         )
         (fun exn ->
           Logs.warn ~src:section (fun fmt ->
               fmt "request failed@\n%s" (Printexc.to_string exn)
           );
           Lwt.return ""
         )
      )

  let number_of_readers hd chan_id =
    Option.value ~default:0
      (Lib.String.Table.find_opt chan_id hd.hd_activity.active_channels)

  let set_number_of_readers hd chan_id n =
    hd.hd_activity.active_channels <-
      Lib.String.Table.add chan_id n hd.hd_activity.active_channels

  let add_reader hd chan_id =
    set_number_of_readers hd chan_id (number_of_readers hd chan_id + 1)

  let close hd chan_id =
    let readers = number_of_readers hd chan_id in
    if readers > 1
    then set_number_of_readers hd chan_id (readers - 1)
    else (
      stop_waiting hd chan_id;
      match hd.hd_state with
      | Stateful_state _ ->
          (* Even without reader: the server keeps the messages of a channel
             until the client closes it *)
          call_commands hd [|Ecb.Close chan_id|]
      | Stateless_state map ->
          if readers = 0
          then
            Logs.info ~src:section (fun fmt ->
                fmt "trying to close a non existent channel: %s" chan_id
            );
          map := Lib.String.Table.remove chan_id !map
    )

  let add_channel_stateful hd chan_id =
    add_reader hd chan_id;
    call_commands hd [|Comet_base.Register chan_id|]

  let min_pos = function
    | Ecb.Newest i, Ecb.Newest j -> Ecb.Newest (min i j)
    | Ecb.After i, Ecb.After j -> Ecb.After (min i j)
    | Ecb.Last i, Ecb.Last j -> Ecb.Last (max i j)
    | Ecb.Last _, p -> p
    | _ -> raise_error ~section "not corresponding position"

  let add_channel_stateless hd chan_id kind =
    let pos =
      match kind with
      | Ecb.Newest_kind i -> Ecb.Newest i
      | Ecb.After_kind i -> Ecb.After i
      | Ecb.Last_kind i -> Ecb.Last i
    in
    add_reader hd chan_id;
    match hd.hd_state with
    | Stateful_state _ -> assert false
    | Stateless_state map ->
        let channel =
          match Lib.String.Table.find_opt chan_id !map with
          | None -> {position = pos; history = None}
          | Some channel -> (
            match channel, pos with
            | {position = Ecb.Newest _ | Ecb.After _; history}, Ecb.Last _ ->
                let history =
                  Option.fold ~none:pos
                    ~some:(fun history -> min_pos (history, pos))
                    history
                in
                {channel with history = Some history}
            | {position; _}, _ ->
                {channel with position = min_pos (position, pos)}
          )
        in
        map := Lib.String.Table.add chan_id channel !map;
        restart hd

  let init_activity () =
    let active_waiter, active_wakener = Lwt.wait () in
    let restart_waiter, restart_wakener = Lwt.wait () in
    { active = `Inactive
    ; focused = None
    ; active_waiter
    ; active_wakener
    ; restart_waiter
    ; restart_wakener
    ; active_channels = Lib.String.Table.empty
    }

  let make hd_service hd_kind =
    let hd_state =
      match hd_kind with
      | Stateless -> Stateless_state (ref Lib.String.Table.empty)
      | Stateful -> Stateful_state (ref 0)
    in
    let hd = {hd_service; hd_state; hd_activity = init_activity ()} in
    handle_visibility hd; hd
end

(* The answers of the server to come. Each reader of the channels follows them
   at its own speed, and the handler keeps only the next one: an answer is
   garbage collected once all the readers have read it. *)
type answers = answer Lwt.t Lazy.t
and answer = Messages of message list * answers | End

type 'a handler =
  {hd_service_handler : 'a Service_handler.t; mutable hd_answers : answers}

let rec next_answers hd =
  lazy
    (Lwt.try_bind
       (fun () -> Service_handler.wait_data hd.hd_service_handler)
       (fun messages ->
         let answers = next_answers hd in
         hd.hd_answers <- answers;
         Lwt.return (Messages (messages, answers))
       )
       (fun exn ->
         Logs.warn ~src:section (fun fmt ->
             fmt "the channels stop@\n%s" (Printexc.to_string exn)
         );
         Lwt.return End
       )
    )

let stateful_handler_table :
    (Ecb.comet_service, Service_handler.stateful handler) Hashtbl.t =
  Hashtbl.create 1

let stateless_handler_table :
    (Ecb.comet_service, Service_handler.stateless handler) Hashtbl.t =
  Hashtbl.create 1

(* Two services are the same whatever their queues of commands: the queue
   changes, and each answer of the server comes with a new one *)
let handler_key (Ecb.Comet_service (service, _)) =
  Ecb.Comet_service (service, ref [])

let init (service : Ecb.comet_service) kind table =
  let hd_service_handler = Service_handler.make service kind in
  let hd = {hd_service_handler; hd_answers = lazy (Lwt.return End)} in
  hd.hd_answers <- next_answers hd;
  Hashtbl.add table (handler_key service) hd;
  hd

let get_stateful_hd (service : Ecb.comet_service) :
    Service_handler.stateful handler =
  try Hashtbl.find stateful_handler_table (handler_key service)
  with Not_found ->
    init service Service_handler.stateful stateful_handler_table

let get_stateless_hd (service : Ecb.comet_service) :
    Service_handler.stateless handler =
  try Hashtbl.find stateless_handler_table (handler_key service)
  with Not_found ->
    init service Service_handler.stateless stateless_handler_table

let activate () =
  let f _ {hd_service_handler; _} =
    Service_handler.activate hd_service_handler
  in
  Hashtbl.iter f stateless_handler_table;
  Hashtbl.iter f stateful_handler_table

let restart () =
  let f _ {hd_service_handler; _} =
    Service_handler.restart hd_service_handler
  in
  Hashtbl.iter f stateless_handler_table;
  Hashtbl.iter f stateful_handler_table

let close = function
  | Ecb.Stateful_channel (chan_service, chan_id) ->
      let {hd_service_handler; _} = get_stateful_hd chan_service in
      Service_handler.close hd_service_handler (Ecb.string_of_chan_id chan_id)
  | Ecb.Stateless_channel (chan_service, chan_id, _kind) ->
      let {hd_service_handler; _} = get_stateless_hd chan_service in
      Service_handler.close hd_service_handler (Ecb.string_of_chan_id chan_id)

let unmarshal s : 'a = Unwrap.unwrap (Lib.Url.decode s) 0

type position_relation =
  | Equal
  (* stateless after channels *)
  | Greater
(* stateless newest channels *)

type position =
  | No_position (* stateful channels*)
  | Position of position_relation * int option ref
(* stateless channels *)

let position_of_kind = function
  | Ecb.After_kind i -> Position (Equal, ref (Some i))
  | Ecb.Newest_kind i -> Position (Greater, ref (Some i))
  | Ecb.Last_kind None -> Position (Greater, ref None)
  | Ecb.Last_kind (Some _) -> Position (Equal, ref None)

let check_and_update_position position msg_pos data =
  match position, msg_pos, data with
  | No_position, None, _ -> true
  | No_position, Some _, _ | Position _, None, Ecb.Data _ ->
      raise_error ~section
        "check_position: channel kind and message do not match"
  | Position _, None, (Ecb.Full | Ecb.Closed) -> true
  | Position (relation, r), Some j, _ -> (
    match !r with
    | None ->
        r := Some (j + 1);
        true
    | Some i ->
        if match relation with Equal -> j = i | Greater -> j >= i
        then (
          r := Some (j + 1);
          true
        )
        else false
  )

(* The function that closes each channel, as long as the channel is alive *)
class type closers = object
  method set : 'a. 'a Lwt_stream.t -> (unit -> unit) -> unit Js.meth
  method get : 'a. 'a Lwt_stream.t -> (unit -> unit) Js.Optdef.t Js.meth
end

let closers : closers Js.t =
  let weak_map = Js.Unsafe.global##._WeakMap in
  new%js weak_map

(* stateless channels are registered with a position: when a channel
   is registered more than one time, it is possible to receive old
   messages: the position is used to filter them out. *)
let register' hd position (_ : Ecb.comet_service) (chan_id : 'a Ecb.chan_id) =
  let chan_id = Ecb.string_of_chan_id chan_id in
  (* What remains to read. Each step replaces it, otherwise it would keep all
     the next answers. *)
  let rest = ref ([], hd.hd_answers) in
  let is_open = ref true in
  let stop () =
    is_open := false;
    rest := [], lazy (Lwt.return End)
  in
  let rec next () =
    match !rest with
    | [], answers -> (
        (* The other readers wait for the same answer *)
        let* answer = Lwt.protected (Lazy.force answers) in
        match answer with
        | Messages (messages, answers) ->
            rest := messages, answers;
            next ()
        | End -> Lwt.return_none
      )
    | {msg_chan_id; msg_index; msg_data} :: messages, answers ->
        rest := messages, answers;
        if
          msg_chan_id = chan_id
          && check_and_update_position position msg_index msg_data
        then
          match msg_data with
          | Ecb.Full -> stop (); Lwt.fail Channel_full
          | Ecb.Closed -> stop (); Lwt.fail Channel_closed
          | Ecb.Data x -> Lwt.return_some (unmarshal x : 'a)
        else next ()
  in
  (* A stream does not tell that the thread that reads it is cancelled: [close]
     wakes it up *)
  let closed, set_closed = Lwt.wait () in
  let close () =
    if !is_open
    then (
      stop ();
      Service_handler.close hd.hd_service_handler chan_id;
      Lwt.wakeup set_closed None
    )
  in
  let stream = Lwt_stream.from (fun () -> Lwt.pick [next (); closed]) in
  closers##set stream close;
  stream

let register_stateful ?(wake = true) service chan_id =
  let hd = get_stateful_hd service in
  let stream = register' hd No_position service chan_id in
  let chan_id = Ecb.string_of_chan_id chan_id in
  Service_handler.add_channel_stateful hd.hd_service_handler chan_id;
  if wake then Service_handler.activate hd.hd_service_handler;
  stream

let register_stateless ?(wake = true) service chan_id kind =
  let hd = get_stateless_hd service in
  let stream = register' hd (position_of_kind kind) service chan_id in
  let chan_id = Ecb.string_of_chan_id chan_id in
  Service_handler.add_channel_stateless hd.hd_service_handler chan_id kind;
  if wake then Service_handler.activate hd.hd_service_handler;
  stream

let register ?(wake = true) (wrapped_chan : 'a Ecb.wrapped_channel) =
  match wrapped_chan with
  | Ecb.Stateful_channel (s, c) -> register_stateful ~wake s c
  | Ecb.Stateless_channel (s, c, kind) -> register_stateless ~wake s c kind

let internal_unwrap (wrapped_chan, _unwrapper) = register wrapped_chan

let () =
  Unwrap.register_unwrapper Common.comet_channel_unwrap_id internal_unwrap

let is_active () =
  (*VVV Check. Isn't it the contrary? (fold from `Inactive?) *)
  let max a b =
    match a with
    | `Inactive -> `Inactive
    | `Idle ->
        let b = b () in
        if b = `Active then `Idle else b
    | `Active -> b ()
  in
  let f _ hd active =
    max active (fun () -> Service_handler.is_active hd.hd_service_handler)
  in
  max (Hashtbl.fold f stateless_handler_table `Active) (fun () ->
      Hashtbl.fold f stateful_handler_table `Active
  )

module Channel = struct
  type 'a t = 'a Lwt_stream.t

  let close channel =
    Js.Optdef.case
      (closers##get channel)
      (fun () ->
        Logs.warn ~src:section (fun fmt ->
            fmt "Channel.close: this stream is not a channel of the server"
        )
      )
      (fun close -> close ())
end

let force_link = ()
