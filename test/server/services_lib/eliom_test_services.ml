open Eliom
open Lwt.Syntax

let text s = Lwt.return (s, "text/plain")

let get ?priority path params =
  Service.create ?priority ~path:(Service.Path path) ~meth:(Service.Get params)
    ()

let string ?options ?code ?headers service f =
  Registration.String.register ?options ?code ?headers ~service f

let register_persistent_expiry () =
  string
    (get ["persistent"; "expiry"] Parameter.unit)
    (fun () () ->
      let now = Unix.gettimeofday () in
      let* expiries =
        Mod_cookies.Persistent_cookies.Cookies.fold
          (fun _ {Mod_cookies.expiry; _} l -> Lwt.return (expiry :: l))
          []
      in
      let far = function Some t -> t > now +. 50. | None -> true in
      text
        ( match expiries with
        | [] -> "none"
        | l -> if List.exists far l then "far" else "near"
        )
    )
