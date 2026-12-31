type info =
  { i_sess_info : Common.sess_info
  ; i_subpath : string list
  ; i_meth : Common.meth
  ; i_get_params : (string * string) list
  ; i_post_params : (string * string) list
  }

module A = struct
  type site_data = unit
  type info' = info
  type info = info'

  (* the suffix is the only thing we seem to need *)
  type params = string list option
  type result = Service.result

  let site_data _ = ()
  let sess_info_of_info {i_sess_info; _} = i_sess_info
  let subpath_of_info {i_subpath; _} = i_subpath
  let meth_of_info {i_meth; _} = i_meth
  let make_params _ _ suffix _ = suffix

  let get_number_of_reloads =
    let count = ref 0 in
    fun () ->
      count := !count + 1;
      !count

  module Raw_table = Map.Make (struct
    type t = Common.meth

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

    let add {Common.key_meth; _} p m = Raw_table.add key_meth (`Ptc p) m

    let find {Common.key_meth; _} m =
      let (`Ptc v) = Raw_table.find key_meth m in
      v

    let empty () = Raw_table.empty
    let remove {Common.key_meth; _} = Raw_table.remove key_meth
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

  (* Another table can have a service for this path. If none has,
     [Client.route] tries again with a slash at the end. *)
  let handle_directory _ = Lwt.fail Common.Eliom_404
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

let rec na_key_of_params ~get = function
  | (k, v) :: _ when k = Common.naservice_name ->
      Some (if get then Common.SNa_get_ v else Common.SNa_post_ v)
  | (k, v) :: _ when k = Common.naservice_num ->
      Some (if get then Common.SNa_get' v else Common.SNa_post' v)
  | _ :: l -> na_key_of_params ~get l
  | [] -> None

let rec remove_site_dir p p' =
  match p, p' with
  | h :: t, h' :: t' when h = h' -> remove_site_dir t t'
  | [], t -> Some t
  | _ -> None

let path_in_site path =
  Option.value ~default:path
    (remove_site_dir (Request_info.get_site_dir ()) path)

(* Whether there are services under this path, given without slash at the
   end *)
let is_directory path =
  let rec aux dircontent path =
    match dircontent, path with
    | _, [] -> true
    | Common.Empty, _ -> false
    | Common.Table t, name :: path -> (
      match Lib.String.Table.find_opt name t with
      | Some {contents = Common.Dir dircontent} -> aux !dircontent path
      | Some {contents = Common.File _} | None -> false
    )
  in
  match path_in_site path with
  | [] -> false
  | path ->
      List.exists
        (fun {Common.st_content; _} -> aux !st_content path)
        (A.Container.get global_tables)

let call_service ({i_get_params; i_post_params; i_subpath; _} as info) =
  let info = {info with i_subpath = path_in_site i_subpath} in
  match na_key_of_params ~get:true i_get_params with
  | Some k -> call_naservice k global_tables
  | None -> (
    match na_key_of_params ~get:false i_post_params with
    | Some k -> call_naservice k global_tables
    | None -> find_service 0. global_tables None () info
  )
