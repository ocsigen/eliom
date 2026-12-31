# Module `Eliom.Service`

Creation and manipulation of Eliom services.

See the Eliom manual for a detailed introduction to the concept of [Eliom services](./../server/services/types.md).

See [`create`](./#val-create) for the main service creation function.

### Services

See [`Service.create`](./#val-create) (on the server) for how to create services.

### Auxiliary service-related types

```ocaml
type get = 
  | Get_method
```
```ocaml
type put = 
  | Put_method
```
```ocaml
type post = 
  | Post_method
```
```ocaml
type delete = 
  | Delete_method
```
```ocaml
type co = 
  | Co
```
```ocaml
type non_co = 
  | Non_co
```
```ocaml
type ext = 
  | Ext
```
```ocaml
type non_ext = 
  | Non_ext
```
```ocaml
type http = 
  | Http_ret
```
```ocaml
type 'a ocaml = 
  | Ocaml of 'a
```
```ocaml
type non_ocaml = 
  | Non_ocaml
```
```ocaml
type reg = 
  | Reg
```
```ocaml
type non_reg = 
  | Non_reg
```
```ocaml
type ('get, 'tipo, 'gn) params = ('get, 'tipo, 'gn) Parameter.params_type constraint 'tipo = [< `WithSuffix | `WithoutSuffix ]
```

### Method specification

```ocaml
type ('m, _, _, _, _, _, _) meth = 
  | Get : ('gp, 'tipo, 'gn) params -> (get, 'gp, 'gn, unit, unit, 'tipo, unit) meth
  | Post : ('gp, 'tipo, 'gn) params
    * ('pp, [ `WithoutSuffix ], 'pn) params -> (post,
                                                 'gp,
                                                 'gn,
                                                 'pp,
                                                 'pn,
                                                 'tipo,
                                                 'gp)
                                                 meth
  | Put : ('gp, 'tipo, 'gn) params -> (put,
                                      'gp,
                                      'gn,
                                      Parameter.raw_post_data,
                                      Parameter.no_param_name,
                                      'tipo,
                                      unit)
                                      meth
  | Delete : ('gp, 'tipo, 'gn) params -> (delete,
                                         'gp,
                                         'gn,
                                         Parameter.raw_post_data,
                                         Parameter.no_param_name,
                                         'tipo,
                                         unit)
                                         meth
```
**Method specification datatype**

An Eliom service (see [`Service_sigs.S.t`](./Eliom-Service_sigs-module-type-S.md#type-t)) can respond to one of the following HTTP methods:

- GET (`Get g`)
- POST (`Post (g, p)`)
- PUT (`Put g`)
- DELETE (`Delete g`)
In all cases, the service parameters need to be provided (see [`Parameter_sigs.S`](./Eliom-Parameter_sigs-module-type-S.md)). POST (`Post (g, p)`) services accept both GET (`g`) and POST (`p`) parameters. For the other methods, only GET (`g`) parameters apply.

The type parameters are used to impose various type constraints, and are not necessarily of interest to the programmer. Their technical meaning is as follows.

- 0-th param : method
- params 1-4 : GET and POST parameter types and names
- param 5 : suffix parameters permitted or not
- param 6 : non-unit only for the `Post (g, p)` case when `g` is not unit ; used to force unit GET parameters when needed
```ocaml
type 'm which_meth = 
  | Get' : get which_meth
  | Post' : post which_meth
  | Put' : put which_meth
  | Delete' : delete which_meth
```
Like [`meth`](./#type-meth) but without the parameters

#### Auxiliary types

```ocaml
type att
```
```ocaml
type non_att
```
```ocaml
type 'a attached_info = 
  | Attached : att -> att attached_info
  | Nonattached : non_att -> non_att attached_info
```
```ocaml
type ('get, 'post, 'meth, 'attached, 'co, 'ext, 'reg, +'tipo, 'gn, 'pn, 'ret) t constraint 'tipo = [< `WithSuffix | `WithoutSuffix ]
```
**Type of services**

For a service `('get, 'post, 'meth, 'attached, 'co, 'ext, 'reg, 'tipo, 'gn, 'pn, 'ret) t`:

- `'get` is the type of GET parameters expected by the service.
- `'post` is the type of POST parameters expected by the service.
- `'meth` the HTTP method
- `'attached` attached or non-attached
- `'co` co-service or regular service
- `'ext` external or internal
- `'reg`: possible to register a handler on this service
- `'tipo` the type parameter of subtype `suff` states the kind of parameters it uses: suffix or not.
- `'gn` is the type of GET parameters names. See [`Parameter.param_name`](./Eliom-Parameter.md#type-param_name) and form generation functions (e. g. `Content.Html.D.get_form` ).
- `'pn` is the type of POST parameters names. See [`Parameter.param_name`](./Eliom-Parameter.md#type-param_name) and form generation functions (e. g. `Content.Html.D.post_form` ).
- ` 'ret` is an information on what the service returns. See [`Registration.kind`](./Eliom-Registration.md#type-kind).
```ocaml
and result = 
  | No_contents
  | Dom of Js_of_ocaml.Dom_html.element Js_of_ocaml.Js.t
  | Redirect : (unit,
               unit,
               get,
               _,
               _,
               _,
               _,
               [ `WithoutSuffix ],
               unit,
               unit,
               non_ocaml)
               t -> result
  | Reload_action of {
    hidden : bool;
    https : bool;
  }
```
```ocaml
type unit_service =
  (unit,
    unit,
    get,
    att,
    non_co,
    non_ext,
    non_reg,
    [ `WithoutSuffix ],
    unit,
    unit,
    non_ocaml)
    t
```
```ocaml
type (_, _, _) path_option = 
  | Path : Lib.Url.path -> (att, non_co, _) path_option
  | No_path : (non_att, co, unit) path_option
```
**Optional service path**

#### Predefined services

##### Reload actions

```ocaml
val reload_action : 
  (unit,
    unit,
    get,
    non_att,
    co,
    non_ext,
    non_reg,
    [ `WithoutSuffix ],
    unit,
    unit,
    non_ocaml)
    t
```
The service `reload_action` is a predefined non-attached action with special behaviour: it has no parameter at all, even non-attached parameters. Use it if you want to make a link to the current page without non-attached parameters. It is almost equivalent to a POST non-attached service without POST parameters, on which you register an action that does nothing, but you can use it with \<a\> links, not only forms. It does not keep non attached GET parameters.

```ocaml
val reload_action_https : 
  (unit,
    unit,
    get,
    non_att,
    co,
    non_ext,
    non_reg,
    [ `WithoutSuffix ],
    unit,
    unit,
    non_ocaml)
    t
```
Like [`reload_action`](./#val-reload_action), but forces HTTPS

```ocaml
val reload_action_hidden : 
  (unit,
    unit,
    get,
    non_att,
    co,
    non_ext,
    non_reg,
    [ `WithoutSuffix ],
    unit,
    unit,
    non_ocaml)
    t
```
Like [`reload_action`](./#val-reload_action), but keeps non-attached GET parameters.

```ocaml
val reload_action_https_hidden : 
  (unit,
    unit,
    get,
    non_att,
    co,
    non_ext,
    non_reg,
    [ `WithoutSuffix ],
    unit,
    unit,
    non_ocaml)
    t
```
Like [`reload_action_hidden`](./#val-reload_action_hidden), but forces HTTPS

#### Static files

```ocaml
val static_dir : 
  unit ->
  (string list,
    unit,
    get,
    att,
    non_co,
    non_ext,
    non_reg,
    [ `WithSuffix ],
    [ `One of string list ] Parameter.param_name,
    unit,
    non_ocaml)
    t
```
The predefined service `static_dir` allows one to create links to static files. This service takes the name of a static file as a parameter (a string list, slash separated). The actual directory in filesystem where static pages will be found must be set up in the configuration file with the staticmod extension.

```ocaml
val https_static_dir : 
  unit ->
  (string list,
    unit,
    get,
    att,
    non_co,
    non_ext,
    non_reg,
    [ `WithSuffix ],
    [ `One of string list ] Parameter.param_name,
    unit,
    non_ocaml)
    t
```
Like [`static_dir`](./#val-static_dir), but forces HTTPS link

```ocaml
val static_dir_with_params : 
  ?keep_nl_params:[ `All | `Persistent | `None ] ->
  get_params:('a, [ `WithoutSuffix ], 'an) Parameter.params_type ->
  unit ->
  (string list * 'a,
    unit,
    get,
    att,
    non_co,
    non_ext,
    non_reg,
    [ `WithSuffix ],
    [ `One of string list ] Parameter.param_name * 'an,
    unit,
    non_ocaml)
    t
```
Like [`static_dir`](./#val-static_dir), but allows one to put GET parameters

```ocaml
val https_static_dir_with_params : 
  ?keep_nl_params:[ `All | `Persistent | `None ] ->
  get_params:('a, [ `WithoutSuffix ], 'an) Parameter.params_type ->
  unit ->
  (string list * 'a,
    unit,
    get,
    att,
    non_co,
    non_ext,
    non_reg,
    [ `WithSuffix ],
    [ `One of string list ] Parameter.param_name * 'an,
    unit,
    non_ocaml)
    t
```
Like [`static_dir_with_params`](./#val-static_dir_with_params), but forces HTTPS link

#### Miscellaneous

```ocaml
val preapply : 
  service:('a, 'b, 'meth, att, 'co, 'ext, 'reg, _, 'e, 'f, 'return) t ->
  'a ->
  (unit,
    'b,
    'meth,
    att,
    'co,
    'ext,
    non_reg,
    [ `WithoutSuffix ],
    unit,
    'f,
    'return)
    t
```
The function `preapply ~service parameters` creates a new service by preapplying `service` to the GET `parameters`. It is not possible to register a handler on an preapplied service; preapplied services may be used in links or as fallbacks.

```ocaml
val add_non_localized_get_parameters : 
  params:('p, [ `WithoutSuffix ], 'pn) Parameter.non_localized_params ->
  service:('a, 'b, 'meth, 'attach, 'co, 'ext, 'reg, 'd, 'e, 'f, 'return) t ->
  ('a * 'p, 'b, 'meth, 'attach, 'co, 'ext, 'reg, 'd, 'e * 'pn, 'f, 'return) t
```
The function `add_non_localized_get_parameters ~params ~service` Adds non localized GET parameters `params` to `service`. See the Eliom manual for more information about [non localized parameters](./../server/services/parameters.md#nonlocalizedparameters).

```ocaml
val add_non_localized_post_parameters : 
  params:('p, [ `WithoutSuffix ], 'pn) Parameter.non_localized_params ->
  service:('a, 'b, 'meth, 'attach, 'co, 'ext, 'g, 'd, 'e, 'f, 'return) t ->
  ('a, 'b * 'p, 'meth, 'attach, 'co, 'ext, 'g, 'd, 'e, 'f * 'pn, 'return) t
```
Like [`add_non_localized_get_parameters`](./#val-add_non_localized_get_parameters) but with POST parameters.

```ocaml
val extern : 
  ?keep_nl_params:[ `All | `Persistent | `None ] ->
  prefix:string ->
  path:Lib.Url.path ->
  meth:('m, 'gp, 'gn, 'pp, 'pn, 'tipo, _) meth ->
  unit ->
  ('gp, 'pp, 'm, att, non_co, ext, non_reg, 'tipo, 'gn, 'pn, non_ocaml) t
```
`extern ~prefix ~path ~meth ()` creates an external service, i.e., a service implemented by a remote server (not necessarily running Ocsigen/Eliom).

```ocaml
val create : 
  ?name:string ->
  ?csrf_safe:bool ->
  ?csrf_scope:[< Common.user_scope ] ->
  ?csrf_secure:bool ->
  ?max_use:int ->
  ?timeout:float ->
  ?https:bool ->
  ?keep_nl_params:[ `All | `Persistent | `None ] ->
  ?priority:int ->
  meth:('m, 'gp, 'gn, 'pp, 'pn, 'tipo, 'gp_) meth ->
  path:('att, 'co, 'gp_) path_option ->
  unit ->
  ('gp, 'pp, 'm, 'att, 'co, non_ext, reg, 'tipo, 'gn, 'pn, non_ocaml) t
```
**Service definition**

The function `create ~path ~meth ()` creates a service ([`Service_sigs.S.t`](./Eliom-Service_sigs-module-type-S.md#type-t)) identified as per `path` and accepting parameters as per `meth`. See [`Service_sigs.S.path_option`](./Eliom-Service_sigs-module-type-S.md#type-path_option) and [`Service_sigs.TYPES.meth`](./Eliom-Service_sigs-module-type-TYPES.md#type-meth) for the respective arguments.

If `path = Path p`, the service appears on path `p`. Otherwise (`No_path`), the service doesn't have its own path. Rather, the service responds on any path as long as an internal automatically-generated parameter is provided.

In addition to `~path` and `~meth`, `create` accepts a series of optional arguments described below.

If `~https:true` is provided, all links towards that service will use HTTPS. By default, links will keep the current protocol.

The optional argument `~priority` allows one to change the priority order between services that share the same path. The default priority is 0\. If you want the service to be tried before (resp. after) other services, put a higher (resp. lower) priority.

If the optional argument `~keep_nl_params:`Persistent` (resp. `~keep_nl_params:`All`) is given, all links towards that service will keep persistent (resp. all) non localized GET arguments of the current service. The default is ``Persistent`. For [`create_attached_get`](./#val-create_attached_get) and [`create_attached_post`](./#val-create_attached_post), it is the value of `fallback`. See the eliom manual for more information about [non localized parameters](./../server/services/parameters.md#nonlocalizedparameters).

The remaining arguments are ignored for services identified by a path (constructor `Path`).

The optional `~timeout` argument specifies a timeout (in seconds) after which the coservice will disappear. This amount of time is computed from the creation or from the last call to the service. The default is "no timeout". The optional `~max_use` argument specifies that the service can be used only a fixed number of times. The default is "no limitation".

The optional `~name` argument provides a name for the service; otherwise, it will be anonymous (with an auto-generated internal name).

If the optional `~csrf_safe` argument is `true`, we create a ["CSRF-safe" service](./../server/security.md#csrf). In that case the `~name` argument is ignored. The default is `false`.

The `~csrf_scope` and `~csrf_secure`, if present, should respectively correspond to the `~scope` and `~secure` arguments that will be given to the associated `register` function. Otherwise the registration will fail with `Service.Wrong_session_table_for_CSRF_safe_coservice`. See [`Registration.Html.register`](./Eliom-Registration-Html.md#val-register), [`Registration.App.register`](./Eliom-Registration-App.md#val-register) or any other [`Registration`](./Eliom-Registration.md)`.*.register` functions for a description of these arguments.

*Warning: `create` must be called when the site information is available, that is, either during a request or during the initialisation phase of the site. Otherwise, it will raise the exception [`Common.Site_information_not_available`](./Eliom-Common.md#exception-Site_information_not_available). If you are using static linking, you must delay the call to this function until the configuration file is read, using [`Service.register_eliom_module`](./#val-register_eliom_module). Otherwise you will also get this exception.*

```ocaml
val create_attached_get : 
  ?name:string ->
  ?csrf_safe:bool ->
  ?csrf_scope:[< Common.user_scope ] ->
  ?csrf_secure:bool ->
  ?max_use:int ->
  ?timeout:float ->
  ?https:bool ->
  ?keep_nl_params:[ `All | `Persistent | `None ] ->
  fallback:
    (unit,
      unit,
      get,
      att,
      non_co,
      non_ext,
      _,
      [ `WithoutSuffix ],
      unit,
      unit,
      non_ocaml)
      t ->
  get_params:('gp, [ `WithoutSuffix ], 'gn) Parameter.params_type ->
  unit ->
  ('gp,
    unit,
    get,
    att,
    co,
    non_ext,
    reg,
    [ `WithoutSuffix ],
    'gn,
    unit,
    non_ocaml)
    t
```
`create_attached_get ~fallback ~get_params ()` attaches a new service on the path of `fallback`. The new service implements the GET method and accepts `get_params`, in addition to an automatically-generated parameter that is used to identify the service and does not need to be provided by the programmer. `fallback` remains available. For a description of the optional parameters see [`create`](./#val-create).

```ocaml
val create_attached_post : 
  ?name:string ->
  ?csrf_safe:bool ->
  ?csrf_scope:[< Common.user_scope ] ->
  ?csrf_secure:bool ->
  ?max_use:int ->
  ?timeout:float ->
  ?https:bool ->
  ?keep_nl_params:[ `All | `Persistent | `None ] ->
  fallback:
    ('gp, unit, get, att, non_co, non_ext, _, 'suff, 'gn, unit, non_ocaml) t ->
  post_params:('pp, [ `WithoutSuffix ], 'pn) Parameter.params_type ->
  unit ->
  ('gp, 'pp, post, att, co, non_ext, reg, 'suff, 'gn, 'pn, non_ocaml) t
```
`create_attached_post ~fallback ~post_params ()` attaches a new service on the path of `fallback`. The new service implements the POST method and accepts the GET parameters of `fallback`, in addition to the POST parameters `post_params`. An automatically-generated parameter is used to identify the service and does not need to be provided by the programmer. `fallback` remains available. For a description of the optional parameters see [`create`](./#val-create).

```ocaml
val attach : 
  fallback:(unit, unit, get, att, _, non_ext, _, _, unit, unit, 'return1) t ->
  service:
    ('get,
      'post,
      'meth,
      non_att,
      co,
      non_ext,
      _,
      [< `WithoutSuffix ] as 'sf,
      'gn,
      'pn,
      'return)
      t ->
  unit ->
  ('get, 'post, 'meth, att, co, non_ext, non_reg, 'sf, 'gn, 'pn, 'return) t
```
`attach ~fallback ~service ()` attaches the preexisting pathless service `service` on the URL of `fallback`. This allows creating a link to a pathless service but with another URL than the current one. It is not possible to register something on the service returned by this function.

### Static loading of Eliom modules

This functionality allows one to register initialization functions for Eliom modules which will be executed when the corresponding module is loaded in `ocsigenserver.conf`. If the module is loaded dynamically, you probably don't need this. But if the module is linked statically, some computations, like service registrations must be delayed.

```ocaml
val register_eliom_module : string -> (unit -> unit) -> unit
```
The function `register_eliom_module mod f` is used to register the initialization function `f` to be executed when then module `mod` is loaded by Ocsigen server. The module `mod` could either be a dynamically loaded module or linked statically into the server: in each case, the `f` function will be invoked when the module is initialized in the configuration file using `<eliommodule ...> ... </eliommodule>`. If `register_eliom_module` is called twice with the same module name, the second initialization function will replace the previous one.

```ocaml
val unregister : 
  ?scope:[< Common.scope ] ->
  ?secure:bool ->
  (_, _, _, _, _, non_ext, _, _, _, _, _) t ->
  unit
```
The function `unregister service` unregister the service handler previously associated to `service` with [`Registration.Html.register`](./Eliom-Registration-Html.md#val-register), [`Registration.App.register`](./Eliom-Registration-App.md#val-register) or any other [`Registration`](./Eliom-Registration.md)`.*.register` functions. See the documentation of those functions for a description of the `~scope` and `~secure` optional parameters.

```ocaml
val allow_unregistered : (_, _, _, _, _, _, reg, _, _, _, _) t -> unit
```
`allow_unregistered service` tells that `service`, created during the initialisation of a site, may be left unregistered at the end of the initialisation: a service with a path does not prevent the server from starting, and a non-attached coservice is not reported by a warning. The service may still be registered, during the initialisation or later, during requests. This is for a service registered for each request or client process, or for a service that a library creates for a feature that applications may not use. Attached coservices are never checked, so it has no effect on them, nor outside the initialisation of a site.

Services are checked by path, or by name for non-attached coservices: if `service` is registered as well, another service with the same path or name left unregistered is not reported either.

```ocaml
val is_external : (_, _, _, _, _, _, _, _, _, _, _) t -> bool
```
Returns whether it is an external service or not.
