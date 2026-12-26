(* What the client knows about its process. *)

let mode () =
  Printf.printf "client app: %b\nserver: %b\napplication: %s\n"
    (Eliom.Client.is_client_app ())
    (Eliom.Client.has_server ())
    (Eliom.Client.get_application_name ())

let page () =
  let info = Eliom.Process.get_info () in
  let cookies =
    Eliom.Mod_cookies.get_cookies_to_send (Some info.cpi_hostname) info.cpi_ssl
      []
    |> List.map fst |> List.sort compare |> String.concat " "
  in
  Printf.printf
    "host: %s\nport: %d\nssl: %b\nsite: /%s\npage: /%s\ncookies: %s\n"
    info.cpi_hostname info.cpi_server_port info.cpi_ssl
    (String.concat "/" (Eliom.Request_info.get_site_dir ()))
    (String.concat "/" info.cpi_original_full_path)
    cookies

let session () =
  let params l =
    String.concat "" (List.map (fun (n, v) -> Printf.sprintf " %s=%s" n v) l)
  in
  Printf.printf "current path: /%s\nparameters:%s\n"
    (Eliom.Request_info.get_original_full_path_string ())
    (params (Eliom.Request_info.get_si ()).si_all_get_params);
  Eliom.Lib.String.Table.iter
    (fun name l -> Printf.printf "non-localized %s:%s\n" name (params l))
    (Eliom.Request_info.get_nl_get_params ())
