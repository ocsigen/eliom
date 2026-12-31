(* Ocsigen
 * http://www.ocsigen.org
 * Copyright (C) 2016 Vasilis Papavasileiou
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

open Js_of_ocaml
include Parameter_base

type raw_post_data = Request_info.raw_post_data

let raw_post_data_opt : type a c. (a, _, c) params_type -> a -> raw option =
 fun typ v -> match typ with TRaw_post_data -> Some v | _ -> None

module M : sig
  type 'a t

  val remove : 'a t -> string -> ('a * 'a t) option
  val of_assoc_list : (string * 'a) list -> 'a t
end = struct
  module Raw = Map.Make (struct
    type t = string

    let compare = compare
  end)

  type 'a t = 'a list Raw.t

  let remove m id =
    try
      match Raw.find id m with
      | [h] -> Some (h, Raw.remove id m)
      | h :: t -> Some (h, Raw.add id t m)
      | [] -> None
    with Not_found -> None

  let of_assoc_list l =
    let f acc (id, v) =
      try
        let l = Raw.find id acc in
        Raw.add id (v :: l) acc
      with Not_found -> Raw.add id [v] acc
    in
    List.fold_left f Raw.empty l
end

let reconstruct_atom ~f m name =
  try
    match M.remove m name with
    | Some (`String v, m) ->
        let v = f (Js.to_string v) in
        Some (v, m)
    | _ -> None
  with _ -> None

let ( let* ) = Option.bind

(* An empty or wrong value of an option is consumed: a set would find it
   again *)
let remove_value : type a c.
    Form.form_elt M.t -> (a, _, c) params_type -> Form.form_elt M.t =
 fun m y ->
  let remove m name = Option.fold ~none:m ~some:snd (M.remove m name) in
  match y with
  | TAtom (name, _) | TUserType (name, _) -> remove m name
  | TCoord name -> remove (remove m (name ^ ".x")) (name ^ ".y")
  | _ -> m

let rec reconstruct_set : type a c.
       a list * Form.form_elt M.t
    -> (a, _, c) params_type
    -> a list * Form.form_elt M.t =
 fun ((acc, m) as p) y ->
  match reconstruct_params_form m y with
  | Some (v, m2) when m2 != m -> reconstruct_set (v :: acc, m2) y
  | _ ->
      (* An absent element, such as an option, would be found forever *)
      p

and reconstruct_params_form : type a c.
       Form.form_elt M.t
    -> (a, [`WithoutSuffix], c) params_type
    -> (a * Form.form_elt M.t) option =
 fun m -> function
  | TAtom (name, TBool) -> (
    match M.remove m name with
    | Some (_, m) -> Some (true, m)
    | None -> Some (false, m)
  )
  | TAtom (name, y) -> reconstruct_atom ~f:(atom_of_string y) m name
  | TList _ ->
      failwith "Lists are not supported in forms for client-side services"
  | TProd (y1, y2) ->
      let* x1, m = reconstruct_params_form m y1 in
      let* x2, m = reconstruct_params_form m y2 in
      Some ((x1, x2), m)
  | TUnit -> Some ((), m)
  | TOption ((TAtom (_, TString) as y), _) -> (
    match reconstruct_params_form m y with
    | Some ("", m) -> Some (None, m)
    | Some (s, m) -> Some (Some s, m)
    | None -> Some (None, m)
  )
  | TOption (y, _) -> (
    match reconstruct_params_form m y with
    | Some (x, m) -> Some (Some x, m)
    | None -> Some (None, remove_value m y)
  )
  | TSet (TAtom (_, TBool) as y) ->
      let* x, m = reconstruct_params_form m y in
      Some ([x], m)
  | TSet y -> Some (reconstruct_set ([], m) y)
  | TSum (y1, y2) -> (
    match reconstruct_params_form m y1 with
    | Some (x, m) -> Some (Inj1 x, m)
    | None ->
        let* x, m = reconstruct_params_form m y2 in
        Some (Inj2 x, m)
  )
  | TCoord name ->
      let f = int_of_string in
      let* abscissa, m = reconstruct_atom ~f m (name ^ ".x") in
      let* ordinate, m = reconstruct_atom ~f m (name ^ ".y") in
      Some ({abscissa; ordinate}, m)
  | TUserType (name, {of_string = f; _}) -> reconstruct_atom ~f m name
  | _ -> None

let user_type ~of_string ~to_string n = TUserType (n, {of_string; to_string})

let all_suffix_user ~of_string ~to_string n =
  TESuffixu (n, {of_string; to_string})

let reconstruct_params_form l y =
  let* v, _ = reconstruct_params_form (M.of_assoc_list l) y in
  Some v

let get_non_localized_get_parameters {name; param; _} =
  (* Simplified version of the server-side code that
     - only deals with GET params
     - doesn't cache the result
     - doesn't deal with files *)
  try
    Some
      (reconstruct_params_ param
         ( try
             Lib.String.Table.find name
               (Request_info.get_sess_info ()).si_nl_get_params
           with Not_found -> []
         )
         [] false None
      )
  with Common.Eliom_Wrong_parameter | Not_found -> None
