(* Volatile data sessions are collected every second. Once /timeout is called,
   each request of a session makes it expire 1 s later. *)

open Eliom
open Eliom_test_services

let () = Config.set_data_session_gc_frequency (Some 1)

let () =
  string (get ["timeout"] Parameter.unit) (fun () () ->
      State.set_default_global_volatile_data_state_timeout
        ~cookie_level:`Session ~override_configfile:true (Some 1.);
      text "set"
  )

let () = Services.start ()
