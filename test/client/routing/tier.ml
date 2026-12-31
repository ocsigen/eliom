include Eliom.Standalone.Service

let register service answer =
  Eliom.Registration.Unit.register ~service (fun get post ->
      Printf.printf "  -> %s\n%!" (answer get post);
      Lwt.return_unit
  )
