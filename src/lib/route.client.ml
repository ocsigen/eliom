type info =
  { i_subpath : string list
  ; i_meth : Common.meth
  ; i_get_params : (string * string) list
  ; i_post_params : (string * string) list
  }

(* The path of a directory, without slash at the end: the server redirects it,
   [Client.route] adds the slash. *)
exception Is_directory

module A = struct
  type site_data = unit
  type info' = info
  type info = info'

  (* the suffix is the only thing we seem to need *)
  type params = string list option
  type result = Service.result

  let site_data _ = ()
  let sess_info_of_info _ = Request_info.get_sess_info ()
  let subpath_of_info {i_subpath; _} = i_subpath
  let meth_of_info {i_meth; _} = i_meth
  let make_params _ _ suffix _ = suffix

  (* The services of the client program are never reloaded *)
  let get_number_of_reloads () = 0

  module Raw_table = Map.Make (struct
    type t = Common.page_table_key

    let compare = compare
  end)

  type table_content =
    [`Ptc of unit option * (params, result) Common.service list]

  type service =
    (table ref * Common.page_table_key, Common.na_key_serv) Either.t

  and node = service list
  and table = table_content Raw_table.t

  module Table = struct
    type t = table

    let add key p m = Raw_table.add key (`Ptc p) m

    let find key m =
      let (`Ptc v) = Raw_table.find key m in
      v

    let empty () = Raw_table.empty
    let remove = Raw_table.remove
  end

  (* FIXME: dummy *)
  module Node = struct
    type t = unit

    let up _ = ()
    let remove _ = ()
  end

  module Container = struct
    type t =
      { mutable t_services : Table.t Common.service_table list
      ; mutable t_contains_timeout : bool
      ; mutable t_na_services :
          (Common.na_key_serv, bool -> params -> result Lwt.t) Hashtbl.t
      }

    let get {t_services; _} = t_services
    let set_contains_timeout a b = a.t_contains_timeout <- b
    let set tables l = tables.t_services <- l
    let dlist_add ?sp:_ _tables _srv = ()
  end

  let handle_directory _ = Lwt.fail Is_directory
end

include Route_base.Make (A)

let global_tables =
  A.Container.
    { t_services = []
    ; t_contains_timeout = false
    ; t_na_services = Hashtbl.create 256
    }

let add_naservice k f {A.Container.t_na_services; _} =
  Hashtbl.add t_na_services k f

let call_naservice k {A.Container.t_na_services; _} =
  try (Hashtbl.find t_na_services k) true None
  with Not_found -> Lwt.fail Common.Eliom_404

let rec remove_site_dir p p' =
  match p, p' with
  | h :: t, h' :: t' when h = h' -> remove_site_dir t t'
  | [], t -> Some t
  | _ -> None

let path_in_site path =
  Option.value ~default:path
    (remove_site_dir (Request_info.get_site_dir ()) path)

(* To be called with the session information of the request *)
let call_service info =
  match (Request_info.get_sess_info ()).si_nonatt_info with
  | Common.RNa_no ->
      find_service 0. global_tables None ()
        {info with i_subpath = path_in_site info.i_subpath}
  | na -> call_naservice (Common.na_key_serv_of_req na) global_tables

(* When the server does not find the service without path, or the attached
   service, that a request asks for (its URL is too old, for example), it tries
   again without this service and its parameters. This is the new request,
   if any. *)
let without_unknown_service ({i_get_params; i_post_params; _} as info) =
  let get i_get_params =
    Some {info with i_meth = `Get; i_get_params; i_post_params = []}
  and {Common.svc_nonatt_info; svc_state_info; svc_other_get_params; _} =
    Common.get_service_params i_get_params i_post_params
  in
  match svc_nonatt_info, svc_state_info with
  | Common.RNa_no, (Common.RAtt_no, Common.RAtt_no) -> None
  | Common.RNa_no, (_, Common.RAtt_no) -> get svc_other_get_params
  | Common.RNa_no, _ -> get i_get_params
  | na, _ ->
      if
        Hashtbl.mem global_tables.A.Container.t_na_services
          (Common.na_key_serv_of_req na)
      then None
      else get svc_other_get_params
