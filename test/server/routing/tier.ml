let create ?name ?priority ~path ~meth () =
  Eliom.Service.create ?name ?priority ~path ~meth ()

let create_attached_get ~name ~fallback ~get_params () =
  Eliom.Service.create_attached_get ~name ~fallback ~get_params ()

let create_attached_post ~name ~fallback ~post_params () =
  Eliom.Service.create_attached_post ~name ~fallback ~post_params ()

let register service answer =
  Eliom.Registration.String.register ~service (fun get post ->
      Lwt.return (answer get post, "text/plain")
  )
