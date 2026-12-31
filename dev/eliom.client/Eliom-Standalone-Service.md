# Module `Standalone.Service`

Creation of services.

Register their handlers with [`Registration.Html.register`](./Eliom-Registration-Html.md#val-register), or another registration module. Links and forms to these services, and [`Client.change_page`](./Eliom-Client.md#val-change_page), call the handler without leaving the page.

```ocaml
val create : 
  ?name:string ->
  ?keep_nl_params:[ `All | `Persistent | `None ] ->
  ?priority:int ->
  meth:('m, 'gp, 'gn, 'pp, 'pn, 'tipo, 'gp_) Service.meth ->
  path:('att, 'co, 'gp_) Service.path_option ->
  unit ->
  ('gp,
    'pp,
    'm,
    'att,
    'co,
    Service.non_ext,
    Service.reg,
    'tipo,
    'gn,
    'pn,
    Service.non_ocaml)
    Service.t
```
`create ~path ~meth ()` creates a service, as `Eliom.Service.create` does on the server. With `Path p`, the service has path `p` in the directory of the application (the JS variable `__eliom_path`, or the root). Without `name`, a service without path gets a random name: its URL is not valid anymore once the page is reloaded.

As on the server, the services with the highest `priority` (default: 0\) are tried first, then in the order of their registration, and an exact path wins over a suffix. Two services with the same priority cannot be on `dir` and under it (`dir/x`, or `dir` with a suffix): the registration raises `Eliom_page_erasing`. With different priorities, the page `dir` is found only if its priority is the highest.

The parameters of the server that need a session or a state (`csrf_safe`, `max_use`, `timeout`...), and `https`, are not available.

raises [`Not_standalone`](./Eliom-Standalone.md#exception-Not_standalone) if the program has an Eliom server.
```ocaml
val create_attached_get : 
  ?name:string ->
  ?keep_nl_params:[ `All | `Persistent | `None ] ->
  fallback:
    (unit,
      unit,
      Service.get,
      Service.att,
      Service.non_co,
      Service.non_ext,
      _,
      [ `WithoutSuffix ],
      unit,
      unit,
      Service.non_ocaml)
      Service.t ->
  get_params:('gp, [ `WithoutSuffix ], 'gn) Parameter.params_type ->
  unit ->
  ('gp,
    unit,
    Service.get,
    Service.att,
    Service.co,
    Service.non_ext,
    Service.reg,
    [ `WithoutSuffix ],
    'gn,
    unit,
    Service.non_ocaml)
    Service.t
```
`create_attached_get ~fallback ~get_params ()` creates a GET service on the path of `fallback`, as `Eliom.Service.create_attached_get` does on the server. Without `name`, it gets a random name (see [`create`](./#val-create)).

raises [`Not_standalone`](./Eliom-Standalone.md#exception-Not_standalone) if the program has an Eliom server.
```ocaml
val create_attached_post : 
  ?name:string ->
  ?keep_nl_params:[ `All | `Persistent | `None ] ->
  fallback:
    ('gp,
      unit,
      Service.get,
      Service.att,
      Service.non_co,
      Service.non_ext,
      _,
      'suff,
      'gn,
      unit,
      Service.non_ocaml)
      Service.t ->
  post_params:('pp, [ `WithoutSuffix ], 'pn) Parameter.params_type ->
  unit ->
  ('gp,
    'pp,
    Service.post,
    Service.att,
    Service.co,
    Service.non_ext,
    Service.reg,
    'suff,
    'gn,
    'pn,
    Service.non_ocaml)
    Service.t
```
`create_attached_post ~fallback ~post_params ()` creates a POST service on the path of `fallback`, as `Eliom.Service.create_attached_post` does on the server.

raises [`Not_standalone`](./Eliom-Standalone.md#exception-Not_standalone) if the program has an Eliom server.
