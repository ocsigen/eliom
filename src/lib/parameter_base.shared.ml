(* Ocsigen
 * http://www.ocsigen.org
 * Copyright (C) 2007 Vincent Balat
 *
 * This program is free software; you can redistribute it and/or modify
 * it under the terms of the GNU Lesser General Public License as published by
 * the Free Software Foundation, with linking exception;
 * either version 2.1 of the License, or (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU Lesser General Public License for more details.
 *
 * You should have received a copy of the GNU Lesser General Public License
 * along with this program; if not, write to the Free Software
 * Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA 02111-1307, USA.
 *)

open Lwt.Syntax
open Lib

let section = Logs.Src.create "eliom:parameter"

type params = (string * Mod_parameters.param) list

type +'a param_name = string
(** Type of names in a form *)

type no_param_name
(** empty type used when it is not possible to use the parameter in a form *)

type ('a, 'b) binsum = Inj1 of 'a | Inj2 of 'b

type 'an listnames =
  {it : 'el 'a. ('an -> 'el -> 'a -> 'a) -> 'el list -> 'a -> 'a}

type coordinates = {abscissa : int; ordinate : int}
type 'a setoneradio = [`Set of 'a | `One of 'a | `Radio of 'a]
type 'a oneradio = [`One of 'a | `Radio of 'a]
type 'a setone = [`Set of 'a | `One of 'a]

type 'a to_and_of = 'a Common.to_and_of =
  {of_string : string -> 'a; to_string : 'a -> string}

type _ atom =
  | TFloat : float atom
  | TInt : int atom
  | TInt32 : int32 atom
  | TInt64 : int64 atom
  | TNativeint : nativeint atom
  | TBool : bool atom
  | TString : string atom

let string_of_atom (type a) (p : a atom) : a -> string =
  match p with
  | TFloat -> string_of_float
  | TInt -> string_of_int
  | TInt32 -> Int32.to_string
  | TInt64 -> Int64.to_string
  | TNativeint -> Nativeint.to_string
  | TBool -> string_of_bool
  | TString -> fun s -> s

let atom_of_string (type a) (p : a atom) : string -> a =
  match p with
  | TFloat -> float_of_string
  | TInt -> int_of_string
  | TInt32 -> Int32.of_string
  | TInt64 -> Int64.of_string
  | TNativeint -> Nativeint.of_string
  | TBool -> bool_of_string
  | TString -> fun s -> s

let to_from_of_atom x =
  {to_string = string_of_atom x; of_string = atom_of_string x}

type 'a filter = ('a -> unit) option
type raw = Request_info.raw_post_data
type 'a ocaml = string (* marshaled values of type 'a *)
type suff = [`WithoutSuffix | `WithSuffix | `Endsuffix]

type (_, _) params_type_ =
  | TProd :
      (('a, 'an) params_type_ * ('b, 'bn) params_type_)
      -> ('a * 'b, 'an * 'bn) params_type_
  | TOption : (('a, 'an) params_type_ * bool) -> ('a option, 'an) params_type_
  | TList :
      (string * ('a, 'an) params_type_)
      -> ('a list, 'an listnames) params_type_
  | TSet :
      ('a, [`One of 'an] param_name) params_type_
      -> ('a list, [`Set of 'an] param_name) params_type_
  | TSum :
      (('a, 'an) params_type_ * ('b, 'bn) params_type_)
      -> (('a, 'b) binsum, 'an * 'bn) params_type_
  | TAtom : (string * 'a atom) -> ('a, [`One of 'a] param_name) params_type_
  | TCoord :
      string
      -> (coordinates, [`One of coordinates] param_name) params_type_
  | TFile : string -> (file_info, [`One of file_info] param_name) params_type_
  | TUserType :
      (string * 'a Common.To_and_of_shared.t)
      -> ('a, [`One of 'a] param_name) params_type_
  | TTypeFilter : (('a, 'an) params_type_ * 'a filter) -> ('a, 'an) params_type_
  (* remove TCoord *)
  | TESuffix :
      string
      -> (string list, [`One of string list] param_name) params_type_
  | TESuffixs : string -> (string, [`One of string] param_name) params_type_
  | TESuffixu :
      (string * 'a Common.To_and_of_shared.t)
      -> ('a, [`One of 'a] param_name) params_type_
  | TSuffix : (bool * ('s, 'sn) params_type_) -> ('s, 'sn) params_type_
    (* bool = redirect the version without suffix to the suffix version *)
  | TUnit : (unit, unit) params_type_
  | TAny : ((string * string) list, unit) params_type_
  | TConst : string -> (unit, [`One of unit] param_name) params_type_
  | TNLParams : ('a, 'names) non_localized_params_ -> ('a, 'names) params_type_
  | TJson :
      (string * 'a Deriving_Json.t option)
      -> ('a, [`One of 'a ocaml] param_name) params_type_
  (* custom *)
  | TRaw_post_data : (raw, no_param_name) params_type_

and ('a, 'names) non_localized_params_ =
  { name : string
  ; persistent : bool
  ; get : 'a option Polytables.key
  ; post : 'a option Polytables.key
  ; param : ('a, 'names) params_type_
  }

type ('a, +'suff, 'an) non_localized_params = ('a, 'an) non_localized_params_
  constraint 'suff = [< suff]

type ('a, +'suff, 'an) params_type = ('a, 'an) params_type_
  constraint 'suff = [< suff]

let int (n : string) = TAtom (n, TInt)
let int32 (n : string) = TAtom (n, TInt32)
let int64 (n : string) = TAtom (n, TInt64)
let float (n : string) = TAtom (n, TFloat)
let bool (n : string) = TAtom (n, TBool)
let string (n : string) = TAtom (n, TString)
let file (n : string) = TFile n
let unit = TUnit
let coordinates n = TCoord n
let type_checker check t = TTypeFilter (t, Some check)
let sum t1 t2 = TSum (t1, t2)
let prod t1 t2 = TProd (t1, t2)
let ( ** ) = prod
let opt t = TOption (t, false)
let neopt t = TOption (t, true)
let radio f (n : string) = TOption (f n, false)
let list (n : string) t = TList (n, t)
let set f (n : string) = TSet (f n)
let any = TAny
let suffix_const (v : string) = TConst v
let all_suffix (n : string) = TESuffix n
let all_suffix_string (n : string) = TESuffixs n

(* [check_suffix fn s] rejects the parameters that the suffix [s] given to
   the function [fn] cannot contain: a service taking them would fail at
   each request. A list or a set takes the segments up to the end of the
   path, so nothing can follow it ([last] is false when something does). *)
let check_suffix fn s =
  let invalid msg = invalid_arg ("Eliom.Parameter." ^ fn ^ ": " ^ msg) in
  let rec check : type a an. last:bool -> (a, an) params_type_ -> unit =
   fun ~last -> function
     | TProd (t1, t2) -> check ~last:false t1; check ~last t2
     | TSum (t1, t2) -> check ~last t1; check ~last t2
     | TOption (t, _) -> check ~last t
     | TTypeFilter (t, _) -> check ~last t
     | (TList _ | TSet _) when not last ->
         invalid "a list or a set must end the path"
     | TList (_, t) -> check ~last:false t
     | TSet t -> check ~last:false t
     | TAny -> invalid "it cannot contain Parameter.any (use all_suffix)"
     | TUnit -> invalid "it cannot contain unit"
     | TSuffix _ -> invalid "it cannot contain another suffix"
     | TNLParams _ -> invalid "it cannot contain non-localised parameters"
     | TFile _ -> invalid "it cannot contain a file"
     | TRaw_post_data -> invalid "it cannot contain raw POST data"
     | TAtom _ | TCoord _ | TUserType _ | TESuffix _ | TESuffixs _ | TESuffixu _
     | TConst _ | TJson _ ->
         ()
  in
  check ~last:true s

let suffix ?(redirect_if_not_suffix = true) s =
  check_suffix "suffix" s;
  TSuffix (redirect_if_not_suffix, s)

let suffix_prod
    ?(redirect_if_not_suffix = true)
    (s : ('s, [< `WithoutSuffix | `Endsuffix], 'sn) params_type)
    (t : ('a, [`WithoutSuffix], 'an) params_type) :
    ('s * 'a, [`WithSuffix], 'sn * 'an) params_type =
  check_suffix "suffix_prod" s;
  TProd (TSuffix (redirect_if_not_suffix, s), t)

let ocaml (n : string) typ = TJson (n, Some typ)
let raw_post_data = TRaw_post_data

(******************************************************************)
let make_list_suffix i = "[" ^ string_of_int i ^ "]"

let rec make_suffix : type a c. (a, 'b, c) params_type -> a -> string list =
 fun typ params ->
  match typ with
  | TNLParams {param; _} -> make_suffix param params
  | TProd (t1, t2) -> make_suffix t1 (fst params) @ make_suffix t2 (snd params)
  | TAtom (_, a) -> [string_of_atom a params]
  | TCoord _ ->
      make_suffix (TAtom ("", TInt)) params.abscissa
      @ make_suffix (TAtom ("", TInt)) params.ordinate
  | TUnit -> [""]
  | TConst v -> [v]
  | TOption (t, _) -> (
    match params with None -> [""] | Some v -> make_suffix t v
  )
  | TList (_, t) -> (
    match params with
    | [] -> [""]
    | a :: l -> make_suffix t a @ make_suffix typ l
  )
  | TSet t -> (
    match params with
    | [] -> [""]
    | a :: l -> make_suffix t a @ make_suffix typ l
  )
  | TUserType (_, tao) -> [Common.To_and_of_shared.to_string tao params]
  | TTypeFilter (t, _check) -> make_suffix t params
  | TSum (t1, t2) -> (
    match params with Inj1 p -> make_suffix t1 p | Inj2 p -> make_suffix t2 p
  )
  | TESuffixs _ -> [params]
  | TESuffix _ -> (
    match params with [] -> [""] | p -> p
  )
  | TESuffixu (_, tao) -> [Common.To_and_of_shared.to_string tao params]
  | TJson (_, typ) ->
      (* server or client side *)
      [to_json ?typ params]
  | _ -> raise (Eliom_Internal_Error "Bad parameter type in suffix")

let rec construct_params_aux : type a c.
       (a, 'b, c) params_type
    -> string list option
    -> 'y
    -> a
    -> pref:string
    -> suff:string
    -> 'z
    -> 'x * 'y * (string * Mod_parameters.field) list =
 fun typ psuff nlp params ~pref ~suff l ->
  let open Mod_parameters in
  match typ with
  | TNLParams {name; param = t; _} ->
      let psuff, nlp, nl =
        construct_params_aux t psuff nlp params ~pref ~suff []
      in
      psuff, String.Table.add name nl nlp, l
  | TProd (t1, t2) ->
      let psuff, nlp, l1 =
        construct_params_aux t1 psuff nlp (fst params) ~pref ~suff l
      in
      construct_params_aux t2 psuff nlp (snd params) ~pref ~suff l1
  | TOption (t, _) -> (
    match params with
    | None -> psuff, nlp, l
    | Some v -> construct_params_aux t psuff nlp v ~pref ~suff l
  )
  | TList (list_name, t) ->
      let pref2 = pref ^ list_name ^ suff ^ "." in
      fst
        (List.fold_left
           (fun ((psuff, nlp, s), i) p ->
             ( construct_params_aux t psuff nlp p ~pref:pref2
                 ~suff:(make_list_suffix i) s
             , i + 1 )
           )
           ((psuff, nlp, l), 0)
           params
        )
  | TSet t ->
      List.fold_left
        (fun (psuff, nlp, l) v ->
          construct_params_aux t psuff nlp v ~pref ~suff l
        )
        (psuff, nlp, l) params
  | TAtom (name, TBool) ->
      ( psuff
      , nlp
      , if params then (pref ^ name ^ suff, insert_string "on") :: l else l )
  | TAtom (name, a) ->
      ( psuff
      , nlp
      , (pref ^ name ^ suff, insert_string (string_of_atom a params)) :: l )
  | TCoord name ->
      ( psuff
      , nlp
      , let coord = params in
        (pref ^ name ^ suff ^ ".x", insert_string (string_of_int coord.abscissa))
        :: ( pref ^ name ^ suff ^ ".y"
           , insert_string (string_of_int coord.ordinate)
           )
        :: l )
  | TSum (t1, t2) -> (
    match params with
    | Inj1 v -> construct_params_aux t1 psuff nlp v ~pref ~suff l
    | Inj2 v -> construct_params_aux t2 psuff nlp v ~pref ~suff l
  )
  | TFile name -> psuff, nlp, (pref ^ name ^ suff, insert_file params) :: l
  | TUserType (name, tao) ->
      ( psuff
      , nlp
      , ( pref ^ name ^ suff
        , insert_string (Common.To_and_of_shared.to_string tao params)
        )
        :: l )
  | TTypeFilter (t, _check) ->
      construct_params_aux t psuff nlp params ~pref ~suff l
  | TUnit -> psuff, nlp, l
  | TAny -> psuff, nlp, l @ List.map (fun (x, v) -> x, insert_string v) params
  | TConst _ -> psuff, nlp, l
  | TESuffix _ -> raise (Eliom_Internal_Error "Bad use of suffix")
  | TESuffixs _ -> raise (Eliom_Internal_Error "Bad use of suffix")
  | TESuffixu _ -> raise (Eliom_Internal_Error "Bad use of suffix")
  | TSuffix (_, s) -> Some (make_suffix s params), nlp, l
  | TJson (name, typ) ->
      (* server or client side *)
      psuff, nlp, (pref ^ name ^ suff, insert_string (to_json ?typ params)) :: l
  | TRaw_post_data ->
      failwith "Constructing an URL with raw POST data not possible"

(******************************************************************)
(* The following function takes a 'a params_type and a 'a and
   constructs the list of parameters (GET or POST)
   (This is a marshalling function towards HTTP parameters format) *)
let construct_params_list_raw nlp typ params =
  construct_params_aux typ None nlp params ~pref:"" ~suff:"" []

(** Given a parameter type, get the two functions
    that converts from and to strings. You should
    only use this function on
    - options ;
    - basic types : int, int32, int64, float, string
    - marshal
    - unit
    - string
    - bool
 *)
let rec get_to_and_of : type a c. (a, 'b, c) params_type -> a to_and_of =
  function
  | TOption (o, _) ->
      let {to_string; of_string} = get_to_and_of o in
      { of_string = (fun s -> try Some (of_string s) with _ -> None)
      ; to_string = (function Some alpha -> to_string alpha | None -> "")
      }
  | TUserType (_, tao) -> Common.To_and_of_shared.to_and_of tao
  | TESuffixu (_, tao) -> Common.To_and_of_shared.to_and_of tao
  | TAtom (_, a) -> to_from_of_atom a
  | TJson (_, typ) ->
      (* server or client side *)
      { of_string = (fun s -> of_json ?typ s)
      ; to_string = (fun d -> to_json ?typ d)
      }
  | TUnit -> {of_string = (fun _ -> ()); to_string = (fun () -> "")}
  | _ -> failwith "get_to_and_of: not implemented"

(** Walk the parameter tree to search for a parameter, given its name *)
let rec walk_parameter_tree : type a c.
    string -> (a, 'b, c) params_type -> a to_and_of option =
 fun name x ->
  let get name' = if name = name' then Some (get_to_and_of x) else None in
  match x with
  | TUserType (name', _) -> get name'
  | TCoord name' -> get name'
  | TAtom (name', _) -> get name'
  | TFile name' -> get name'
  | TConst name' -> get name'
  | TESuffix name' -> get name'
  | TESuffixs name' -> get name'
  | TJson (name', _) -> get name'
  | TESuffixu (name', _) -> get name'
  | TTypeFilter (t, _) -> walk_parameter_tree name t
  | TSuffix (_, o) -> walk_parameter_tree name o
  | TAny -> None
  | TNLParams _ -> None
  | TUnit -> None
  | TOption (_, _) -> failwith "walk_parameter_tree with option"
  | TSet _ -> failwith "walk_parameter_tree with set"
  | TList (_, _) -> failwith "walk_parameter_tree with list"
  | TProd (_, _) -> failwith "walk_parameter_tree with tuple"
  | TSum (_, _) -> failwith "walk_parameter_tree with sum"
  | TRaw_post_data -> failwith "walk_parameter_tree with raw post data"

(* construct the string of parameters (& separated) for GET and POST *)
let construct_params_string l =
  Url.make_encoded_parameters (Mod_parameters.get_param_list l)

let construct_params_list nonlocparams typ p =
  let suff, nonlocparams, pl = construct_params_list_raw nonlocparams typ p in
  let nlp = String.Table.fold (fun _ l s -> l @ s) nonlocparams [] in
  let pl = pl @ nlp in
  (* pl at beginning *)
  suff, pl

let construct_params nonlocparams typ p =
  let suff, pl = construct_params_list nonlocparams typ p in
  suff, construct_params_string pl

let make_params_names params =
  let rec aux : type a c.
      bool -> string -> string -> (a, 'b, c) params_type -> bool * c =
   fun issuffix prefix suffix x ->
    match x with
    | TNLParams {param = t; _} -> aux issuffix prefix suffix t
    | TProd (t1, t2) ->
        let issuffix, a = aux issuffix prefix suffix t1 in
        let issuffix, b = aux issuffix prefix suffix t2 in
        issuffix, (a, b)
    | TAtom (name, _) -> issuffix, prefix ^ name ^ suffix
    | TCoord name -> issuffix, prefix ^ name ^ suffix
    | TFile name -> issuffix, prefix ^ name ^ suffix
    | TUserType (name, _) -> issuffix, prefix ^ name ^ suffix
    | TJson (name, _) -> issuffix, prefix ^ name ^ suffix
    | TUnit -> issuffix, ()
    | TAny -> issuffix, ()
    | TConst _ -> issuffix, ""
    | TSet t -> aux issuffix prefix suffix t
    | TESuffix n -> issuffix, n
    | TESuffixs n -> issuffix, n
    | TESuffixu (n, _) -> issuffix, n
    | TSuffix (_, t) -> aux true prefix suffix t
    | TOption (t, _) -> aux issuffix prefix suffix t
    | TSum (t1, t2) ->
        let _, a = aux issuffix prefix suffix t1 in
        let _, b = aux issuffix prefix suffix t2 in
        issuffix, (a, b)
    (* TSuffix cannot be inside TSum *)
    | TList (name, t1) ->
        ( issuffix
        , { it =
              (fun f l init ->
                let length = List.length l in
                snd
                  (List.fold_right
                     (fun el (i, l2) ->
                       let i' = i - 1 in
                       ( i'
                       , f
                           (snd
                              (aux issuffix
                                 (prefix ^ name ^ suffix ^ ".")
                                 (make_list_suffix i') t1
                              )
                           )
                           el l2 )
                     )
                     l (length, init)
                  )
              )
          } )
    (* TSuffix cannot be inside TList *)
    | TTypeFilter (t, _) -> aux issuffix prefix suffix t
    | TRaw_post_data -> failwith "Not possible with raw post data"
  in
  aux false "" "" params

let string_of_param_name = Fun.id

(* Add a prefix to parameters *)
let rec add_pref_params : type a c.
    string -> (a, 'b, c) params_type -> (a, 'b, c) params_type =
 fun pref x ->
  match x with
  | TNLParams t -> TNLParams {t with param = add_pref_params pref t.param}
  | TProd (t1, t2) -> TProd (add_pref_params pref t1, add_pref_params pref t2)
  | TOption (t, b) -> TOption (add_pref_params pref t, b)
  | TAtom (name, a) -> TAtom (pref ^ name, a)
  | TList (list_name, t) -> TList (pref ^ list_name, t)
  | TSet t -> TSet (add_pref_params pref t)
  | TSum (t1, t2) -> TSum (add_pref_params pref t1, add_pref_params pref t2)
  | TFile name -> TFile (pref ^ name)
  | TUserType (name, to_of) -> TUserType (pref ^ name, to_of)
  | TCoord name -> TCoord (pref ^ name)
  | TUnit -> TUnit
  | TAny -> TAny
  | TConst v -> TConst v (* ??? no recursive call ??? *)
  | TESuffix n -> TESuffix n
  | TESuffixs n -> TESuffixs n
  | TESuffixu a -> TESuffixu a
  | TSuffix s -> TSuffix s
  | TJson (name, typ) -> TJson (pref ^ name, typ)
  | TTypeFilter a -> TTypeFilter a (* ??? no recursive call ??? *)
  | TRaw_post_data ->
      failwith
        "Eliom_parameters: add_pref_params not possible with raw post data"

(*****************************************************************************)
(* Non localized parameters *)

let nl_prod
    (t : ('a, 'su, 'an) params_type)
    (s : ('s, [`WithoutSuffix], 'sn) non_localized_params) :
    ('a * 's, 'su, 'an * 'sn) params_type =
  TProd (t, TNLParams s)

(* removes from nlp set the nlp parameters that are present in param
   specification *)
let rec remove_from_nlp : type a c. 's -> (a, 'b, c) params_type -> 's =
 fun nlp x ->
  match x with
  | TNLParams {name = n; _} -> String.Table.remove n nlp
  | TProd (t1, t2) ->
      let nlp = remove_from_nlp nlp t1 in
      remove_from_nlp nlp t2
  | _ -> nlp

type nl_params_set = (string * Mod_parameters.param) list String.Table.t

let empty_nl_params_set = String.Table.empty

let add_nl_parameter (s : nl_params_set) t v =
  (fun (_, a, _) -> a) (construct_params_list_raw s (TNLParams t) v)

let table_of_nl_params_set = Fun.id
let list_of_nl_params_set nlp = snd (construct_params_list nlp unit ())

let string_of_nl_params_set nlp =
  Url.make_encoded_parameters
    (Mod_parameters.get_param_list (list_of_nl_params_set nlp))

let get_nl_params_names t = snd (make_params_names (TNLParams t))

let make_nlp_name persistent prefix name =
  let pr = if persistent then "p_" else "n_" in
  pr ^ prefix ^ "-" ^ name

let make_non_localized_parameters
    ~prefix
    ~name
    ?(persistent = false)
    (p : ('a, [`WithoutSuffix], 'b) params_type) :
    ('a, [`WithoutSuffix], 'b) non_localized_params =
  let name = make_nlp_name persistent prefix name in
  if String.contains name '.'
  then failwith "Non localized parameters names cannot contain dots."
  else
    { name
    ; persistent
    ; get = Polytables.make_key ()
    ; post = Polytables.make_key ()
    ; param = add_pref_params (Common.nl_param_prefix ^ name ^ ".") p
    }

(*****************************************************************************)
let rec contains_suffix : type a c. (a, 'b, c) params_type -> bool option =
  function
  | TProd (a, b) -> (
    match contains_suffix a with None -> contains_suffix b | c -> c
  )
  | TSuffix (b, _) -> Some b
  | _ -> None

(*****************************************************************************)

let rec wrap_param_type : type a c.
    (a, 'b, c) params_type -> (a, 'b, c) params_type = function
  | TNLParams t -> TNLParams {t with param = wrap_param_type t.param}
  | TProd (t1, t2) -> TProd (wrap_param_type t1, wrap_param_type t2)
  | TOption (t, b) -> TOption (wrap_param_type t, b)
  | TList (list_name, t) -> TList (list_name, t)
  | TSet t -> TSet (wrap_param_type t)
  | TSum (t1, t2) -> TSum (wrap_param_type t1, wrap_param_type t2)
  | TUserType (name, tao) ->
      (* Common.To_and_of_shared.wrapper will take care of tao *)
      TUserType (name, tao)
  (* We remove the type information here: not possible to send a
     closure.  marshaling is just basic json marshaling on client
     side. *)
  | TJson (name, _) -> TJson (name, None)
  (* the filter is only on server side (at least for now) *)
  | TTypeFilter (t, _) -> TTypeFilter (t, None)
  | t -> t

type _ is_unit = U_not : _ is_unit | U_yes : unit is_unit

let is_unit : type a c. (a, _, c) params_type -> a is_unit = function
  | TUnit -> U_yes
  | _ -> U_not

type anon_params_type = int

let anonymise_params_type (t : ('a, 'b, 'c) params_type) : anon_params_type =
  Hashtbl.hash_param 1000 1000 t

(* The parameters, or the files, of a request that are still to be decoded.
   Persistent: decoding can go back to a previous state. *)
module Remaining : sig
  type 'a t

  val empty : 'a t
  val is_empty : 'a t -> bool
  val of_list : (string * 'a) list -> 'a t

  val to_list : 'a t -> (string * 'a) list
  (** In the order of the list given to {!of_list} *)

  val take : string -> 'a t -> 'a * 'a t
  (** The first value with this name, and the others.
      @raise Not_found if there is none *)

  val same : 'a t -> 'a t -> bool
  (** Whether nothing was taken, if one of the states comes from the other *)

  val names : prefix:string -> 'a t -> string Seq.t
  (** The names that start with [prefix], without duplicates *)
end = struct
  (* The values of each name (at least one), in the order of the list. The rank
     of a value is the number of parameters after it in the list. *)
  type 'a t =
    {values : ((int * 'a) * (int * 'a) list) String.Table.t; length : int}

  let empty = {values = String.Table.empty; length = 0}
  let is_empty t = t.length = 0

  let of_list l =
    let add t (name, v) =
      let first = t.length, v in
      let add_first = function
        | None -> Some (first, [])
        | Some (next, others) -> Some (first, next :: others)
      in
      { values = String.Table.update name add_first t.values
      ; length = t.length + 1
      }
    in
    List.fold_left add empty (List.rev l)

  let to_list t =
    let add name (first, others) acc =
      List.fold_left
        (fun acc (rank, v) -> (rank, (name, v)) :: acc)
        acc (first :: others)
    in
    String.Table.fold add t.values []
    |> List.sort (fun (r1, _) (r2, _) -> Stdlib.Int.compare r1 r2)
    |> List.rev_map snd

  let take name t =
    let (_, v), others = String.Table.find name t.values in
    let values =
      match others with
      | [] -> String.Table.remove name t.values
      | next :: others -> String.Table.add name (next, others) t.values
    in
    v, {values; length = t.length - 1}

  (* Parameters are only removed: the length is enough *)
  let same t1 t2 = t1.length = t2.length

  let names ~prefix t =
    String.Table.to_seq_from prefix t.values
    |> Seq.map fst
    |> Seq.take_while (String.starts_with ~prefix)
end

type +'a res_reconstr_param =
  | Res_ of 'a * string Remaining.t * file_info Remaining.t
  | Errors_ of
      ((string * string * exn) list * string Remaining.t * file_info Remaining.t)

let same_state (params1, files1) (params2, files2) =
  Remaining.same params1 params2 && Remaining.same files1 files2

let end_of_list lp pref = Seq.is_empty (Remaining.names ~prefix:pref lp)

(* An element without parameter (a box not checked) is known only from the index
   of the next one, which the client chooses: their number must be limited. *)
let max_absent_elements = 10_000

(* The index of the list element that parameter [name], which starts with [pref],
   belongs to: the first "[digits]" after [pref] that ends the name or is
   followed by a dot. *)
let list_index name ~pref =
  let length = String.length name in
  let rec end_of_digits i =
    if i < length && name.[i] >= '0' && name.[i] <= '9'
    then end_of_digits (i + 1)
    else i
  in
  let rec find start =
    match String.index_from_opt name start '[' with
    | None -> None
    | Some bracket ->
        let start = bracket + 1 in
        let stop = end_of_digits start in
        if
          stop > start && stop < length
          && name.[stop] = ']'
          && (stop + 1 = length || name.[stop + 1] = '.')
        then int_of_string_opt (String.sub name start (stop - start))
        else find stop
  in
  find (String.length pref)

module Int_set = Set.Make (Stdlib.Int)

let list_indexes params files ~pref =
  let indexes l =
    Remaining.names ~prefix:pref l |> Seq.filter_map (list_index ~pref)
  in
  Int_set.of_seq (Seq.append (indexes params) (indexes files))

(* The end of a path taken as a whole (all_suffix...): the segments are split
   again on the slashes they contain after decoding, and the ".." segments are
   removed, so that joining them cannot walk up a tree. *)
let split_suffix l =
  Url.remove_dotdot (List.concat_map (String.split_on_char '/') l)

(* The following function reconstructs the value of parameters from
   expected type and GET or POST parameters *)
let reconstruct_params_ typ params files nosuffixversion urlsuffix : 'a =
  let absent_left = ref max_absent_elements in
  let take_absent n =
    if n > !absent_left then raise Common.Eliom_Wrong_parameter;
    absent_left := !absent_left - n
  in
  let rec parse_suffix : type a c.
      (a, 'b, c) params_type -> string list -> a * string list =
   fun typ suff ->
    match typ, suff with
    | TESuffix _, l -> split_suffix l, []
    | TESuffixs _, l ->
        Url.string_of_url_path ~encode:false (split_suffix l), []
    | TESuffixu (_, tao), l -> (
      try
        ( Common.To_and_of_shared.of_string tao
            (Url.string_of_url_path ~encode:false (split_suffix l))
        , [] )
      with e -> raise (Common.Eliom_Typing_Error ["<suffix>", e])
    )
    | TOption (_, _), [] -> None, []
    | TOption (_, _), "" :: l -> None, l
    | TOption (t, _), l ->
        let r, ll = parse_suffix t l in
        Some r, ll
    | TList _, [] -> [], []
    | TList (_, t), l -> (
        let b, l = parse_suffix t l in
        match l with
        | [] -> raise Common.Eliom_Wrong_parameter
        | [""] -> [b], []
        | _ ->
            let c, l = parse_suffix typ l in
            b :: c, l
      )
    | TSet (TAtom (_, TBool) as y), l ->
        let b, l = parse_suffix y l in
        [b], l
    | TSet t, l -> (
        let b, l = parse_suffix t l in
        match l with
        | [] -> raise Common.Eliom_Wrong_parameter
        | [""] -> [b], []
        | _ ->
            let c, l = parse_suffix typ l in
            b :: c, l
      )
    | TProd (t1, t2), l -> (
      match parse_suffix t1 l with
      | _, [] -> raise Common.Eliom_Wrong_parameter
      | r, l ->
          let rr, ll = parse_suffix t2 l in
          (r, rr), ll
    )
    | TAtom (_name, t), v :: l -> (
      try atom_of_string t v, l
      with e -> raise (Common.Eliom_Typing_Error ["<suffix>", e])
    )
    | TUserType (_name, tao), v :: l -> (
      try Common.To_and_of_shared.of_string tao v, l
      with e -> raise (Common.Eliom_Typing_Error ["<suffix>", e])
    )
    | TTypeFilter (_, None), _ -> failwith "Type filter without filter"
    | TTypeFilter (t, Some check), l ->
        let ((v, _) as a) = parse_suffix t l in
        check v; a
    | TConst value, v :: l ->
        if v = value then (), l else raise Common.Eliom_Wrong_parameter
    | TSum (t1, t2), l -> (
      try
        let x, l = parse_suffix t1 l in
        Inj1 x, l
      with Common.Eliom_Wrong_parameter ->
        let x, l = parse_suffix t2 l in
        Inj2 x, l
    )
    | TCoord _, l -> (
      match parse_suffix (TAtom ("", TInt)) l with
      | _, [] -> raise Common.Eliom_Wrong_parameter
      | r, l ->
          let rr, ll = parse_suffix (TAtom ("", TInt)) l in
          {abscissa = r; ordinate = rr}, ll
    )
    | TNLParams _, _ ->
        failwith "It is not possible to have non localized parameters in suffix"
    | TJson (_, Some typ), v :: l -> Deriving_Json.from_string typ v, l
    | TJson (_, None), _ :: _ -> assert false (* client side only *)
    | TAny, _ ->
        failwith
          "It is not possible to use any in suffix. May be try with all_suffix \
           ?"
    | TFile _, _ -> assert false
    | TRaw_post_data, _ -> assert false
    | TUnit, _ -> failwith "It is not possible to use TUnit in suffix."
    | TSuffix _, _ -> failwith "It is not possible to use TSuffix in suffix."
    | _, [] -> raise Common.Eliom_Wrong_parameter
  in
  let rec aux_list : type a c.
         (a, 'b, c) params_type
      -> string Remaining.t
      -> file_info Remaining.t
      -> string
      -> string
      -> string
      -> a list res_reconstr_param =
   fun t params files name pref suff ->
    let pref = pref ^ name ^ suff ^ "." in
    let indexes = lazy (list_indexes params files ~pref) in
    let add elements = function
      | Res_ (l, lp, fl) -> Res_ (elements @ l, lp, fl)
      | err -> err
    in
    let element i lp fl = aux t lp fl pref (make_list_suffix i) in
    let rec loop_list i lp fl =
      if
        match t with TFile _ -> end_of_list fl pref | _ -> end_of_list lp pref
      then Res_ ([], lp, fl)
      else
        match element i lp fl with
        | Res_ (absent, lp2, fl2) when same_state (lp, fl) (lp2, fl2) -> (
          match
            Int_set.find_first_opt (fun j -> j > i) (Lazy.force indexes)
          with
          | None -> Res_ ([], lp, fl)
          | Some j -> (
            match element j lp fl with
            | Res_ (_, lp2, fl2) when same_state (lp, fl) (lp2, fl2) ->
                (* A parameter that no element takes ends the list *)
                Res_ ([], lp, fl)
            | res ->
                take_absent (j - i);
                add (List.init (j - i) (fun _ -> absent)) (next j res)
          )
        )
        | res -> next i res
    and next i = function
      | Res_ (v, lp, fl) -> add [v] (loop_list (i + 1) lp fl)
      | Errors_ _ as err -> err
    in
    loop_list 0 params files
  and aux : type a c.
         (a, 'b, c) params_type
      -> string Remaining.t
      -> file_info Remaining.t
      -> string
      -> string
      -> a res_reconstr_param =
   fun typ params files pref suff ->
    match typ with
    | TNLParams {param = t; _} -> aux t params files pref suff
    | TProd (t1, t2) -> (
      match aux t1 params files pref suff with
      | Res_ (v1, l1, f) -> (
        match aux t2 l1 f pref suff with
        | Res_ (v2, l2, f2) -> Res_ ((v1, v2), l2, f2)
        | Errors_ (err, params, files) -> Errors_ (err, params, files)
      )
      | Errors_ (errs, l, f) -> (
        match aux t2 l f pref suff with
        | Res_ (_, ll, ff) -> Errors_ (errs, ll, ff)
        | Errors_ (errs2, ll, ff) -> Errors_ (errs2 @ errs, ll, ff)
      )
    )
    | TOption ((TAtom (_, TString) as t), b) -> (
      try
        match aux t params files pref suff with
        | Res_ (v, l, f) ->
            if b && String.length v = 0 (* Is the value an empty string? *)
            then Res_ (None, l, f)
            else Res_ (Some v, l, f)
        | Errors_ (errs, ll, ff)
          when List.for_all (fun (_, s, _) -> s = "") errs ->
            Res_ (None, ll, ff)
        | Errors_ err -> Errors_ err
      with Not_found -> Res_ (None, params, files)
    )
    | TOption (t, _) -> (
      try
        match aux t params files pref suff with
        | Res_ (v, l, f) -> Res_ (Some v, l, f)
        | Errors_ (errs, ll, ff)
          when List.for_all (fun (_, s, _) -> s = "") errs ->
            Res_ (None, ll, ff)
        | Errors_ err -> Errors_ err
      with Not_found -> Res_ (None, params, files)
    )
    | TList (n, t) -> aux_list t params files n pref suff
    | TSet (TAtom (_, TBool) as y) -> (
      match aux y params files pref suff with
      | Res_ (vv, ll, ff) -> Res_ ([vv], ll, ff)
      | Errors_ (err, ll, ff) -> Errors_ (err, ll, ff)
    )
    | TSet t ->
        let rec aux_set params files =
          try
            match aux t params files pref suff with
            | Res_ (_, ll, ff) when same_state (params, files) (ll, ff) ->
                (* An absent element, such as an option: stop *)
                Res_ ([], params, files)
            | Res_ (vv, ll, ff) -> (
              match aux_set ll ff with
              | Res_ (vv2, ll2, ff2) -> Res_ (vv :: vv2, ll2, ff2)
              | err -> err
            )
            | Errors_ (_errs, ll, ff) when same_state (params, files) (ll, ff)
              ->
                Res_ ([], params, files)
            | Errors_ (errs, ll, ff) -> (
              match aux_set ll ff with
              | Res_ (_, ll2, ff2) -> Errors_ (errs, ll2, ff2)
              | Errors_ (errs2, ll2, ff2) -> Errors_ (errs @ errs2, ll2, ff2)
            )
          with Not_found -> Res_ ([], params, files)
        in
        aux_set params files
    | TSum (t1, t2) -> (
      (* We try to decode both cases, if both succeed,
               we choose the one that consumes parameters
               (or the 1st one if none consumes) *)
      try
        match aux t1 params files pref suff with
        | Res_ (v1, l1, files1) ->
            if Remaining.same l1 params
            then
              try
                match aux t2 params files pref suff with
                | Res_ (v2, l2, files2) when not (Remaining.same l2 params) ->
                    Res_ (Inj2 v2, l2, files2)
                | _ -> Res_ (Inj1 v1, l1, files1)
              with Not_found -> Res_ (Inj1 v1, l1, files1)
            else Res_ (Inj1 v1, l1, files1)
        | Errors_ err -> Errors_ err
      with Not_found -> (
        match aux t2 params files pref suff with
        | Res_ (v, l, files) -> Res_ (Inj2 v, l, files)
        | Errors_ err -> Errors_ err
      )
    )
    | TAtom (name, TBool) -> (
      try
        let _, l = Remaining.take (pref ^ name ^ suff) params in
        Res_ (true, l, files)
      with Not_found -> Res_ (false, params, files)
    )
    | TAtom (name, a) -> (
        let v, l = Remaining.take (pref ^ name ^ suff) params in
        try Res_ (atom_of_string a v, l, files)
        with e -> Errors_ ([pref ^ name ^ suff, v, e], l, files)
      )
    | TFile name -> (
      try
        let v, f = Remaining.take (pref ^ name ^ suff) files in
        Res_ (v, params, f)
      with e -> Errors_ ([pref ^ name ^ suff, "", e], Remaining.empty, files)
    )
    | TCoord name -> (
        let r1 =
          let v, l = Remaining.take (pref ^ name ^ suff ^ ".x") params in
          try Res_ (int_of_string v, l, files)
          with e -> Errors_ ([pref ^ name ^ suff ^ ".x", v, e], l, files)
        in
        match r1 with
        | Res_ (x1, l1, f) -> (
            let v, l = Remaining.take (pref ^ name ^ suff ^ ".y") l1 in
            try Res_ ({abscissa = x1; ordinate = int_of_string v}, l, f)
            with e -> Errors_ ([pref ^ name ^ suff ^ ".y", v, e], l, f)
          )
        | Errors_ (errs, l1, f) -> (
            let v, l = Remaining.take (pref ^ name ^ suff ^ ".y") l1 in
            try
              ignore (int_of_string v);
              Errors_ (errs, l, f)
            with e -> Errors_ ((pref ^ name ^ suff ^ ".y", v, e) :: errs, l, f)
          )
      )
    | TUserType (name, tao) -> (
        let v, l = Remaining.take (pref ^ name ^ suff) params in
        try Res_ (Common.To_and_of_shared.of_string tao v, l, files)
        with e -> Errors_ ([pref ^ name ^ suff, v, e], l, files)
      )
    | TTypeFilter (_, None) -> failwith "Type filter without filter"
    | TTypeFilter (t, Some check) -> (
      match aux t params files pref suff with
      | Res_ (v, l, files) as a -> (
        try check v; a with e -> Errors_ (["<type_check>", "<>", e], l, files)
      )
      | a -> a
    )
    | TUnit -> Res_ ((), params, files)
    | TAny -> Res_ (Remaining.to_list params, Remaining.empty, files)
    | TConst _ -> Res_ ((), params, files)
    | TESuffix n ->
        let v, l = Remaining.take n params in
        (* cannot have prefix or suffix *)
        Res_ (split_suffix (Url.split_path v), l, files)
    | TESuffixs n ->
        let v, l = Remaining.take n params in
        (* cannot have prefix or suffix *)
        Res_
          ( Url.string_of_url_path ~encode:false
              (split_suffix (Url.split_path v))
          , l
          , files
          )
    | TESuffixu (n, tao) -> (
        let v, l = Remaining.take n params in
        (* cannot have prefix or suffix *)
        let v =
          Url.string_of_url_path ~encode:false (split_suffix (Url.split_path v))
        in
        try Res_ (Common.To_and_of_shared.of_string tao v, l, files)
        with e -> Errors_ ([pref ^ n ^ suff, v, e], l, files)
      )
    | TSuffix (_, s) -> (
      match urlsuffix with
      | None ->
          if nosuffixversion (* the special page name "nosuffix" is present *)
          then aux s params files pref suff
          else raise Common.Eliom_Wrong_parameter
      | Some urlsuffix -> (
        match parse_suffix s urlsuffix with
        | p, [] -> Res_ (p, params, files)
        | _ -> raise Common.Eliom_Wrong_parameter
      )
    )
    | TJson (name, Some typ) -> (
        let n = pref ^ name ^ suff in
        let v, l = Remaining.take n params in
        try Res_ (of_json ~typ v, l, files)
        with Failure _ as e -> Errors_ ([n, v, e], l, files)
      )
    | TJson (_name, None) -> assert false
    (* Never unmarshal server side without type! *)
    | TRaw_post_data -> raise Common.Eliom_Wrong_parameter
  in
  try
    match
      aux typ (Remaining.of_list params) (Remaining.of_list files) "" ""
    with
    | Res_ (v, l, files) ->
        if Remaining.is_empty l && Remaining.is_empty files
        then v
        else (
          if not (Remaining.is_empty l)
          then
            Logs.debug ~src:section (fun fmt ->
                fmt "Eliom_Wrong_parameter: params non-empty (ERROR): %s"
                  (String.concat ", "
                     (List.map (fun (x, k) -> x ^ "=" ^ k) (Remaining.to_list l))
                  )
            );
          if not (Remaining.is_empty files)
          then
            Logs.debug ~src:section (fun fmt ->
                fmt "Eliom_Wrong_parameter: files non-empty (ERROR): %s"
                  (String.concat ", " (List.map fst (Remaining.to_list files)))
            );
          raise Common.Eliom_Wrong_parameter
        )
    | Errors_ (errs, l, files) ->
        if Remaining.is_empty l && Remaining.is_empty files
        then
          raise
            (Common.Eliom_Typing_Error (List.map (fun (v, _, e) -> v, e) errs))
        else raise Common.Eliom_Wrong_parameter
  with Not_found -> raise Common.Eliom_Wrong_parameter

let reconstruct_params
    ~sp
    (type a c)
    (typ : (a, 'b, c) params_type)
    params
    files
    nosuffixversion
    urlsuffix : a Lwt.t =
  match typ, params, files with
  (* FIXME *)
  | TRaw_post_data, None, None -> Request_info.raw_post_data sp
  | typ, None, None ->
      Lwt.wrap (fun () ->
          reconstruct_params_ typ [] [] nosuffixversion urlsuffix
      )
  | typ, _, _ ->
      let* params = Option.value params ~default:Lwt.return_nil in
      let* files = Option.value files ~default:Lwt.return_nil in
      Lwt.wrap (fun () ->
          reconstruct_params_ typ params files nosuffixversion urlsuffix
      )
