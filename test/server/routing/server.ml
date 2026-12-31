(* The services of ../../routing/services.ml *)

module _ = Services

let () = Eliom_test_server.Server_harness.start [Eliom.App.run ()]
