(* Ocsigen
 * Copyright (C) 2005-2008 Vincent Balat, Stéphane Glondu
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
include Ocsigen_lib_base

include (
  Lib_base :
    module type of Lib_base
      with type 'a Int64_map.t = 'a Lib_base.Int64_map.t
      with type 'a String_map.t = 'a Lib_base.String_map.t
      with type 'a Int_map.t = 'a Lib_base.Int_map.t
)

(*****************************************************************************)

module Url = struct
  include Url
  include Url_base

  let decode = Url.urldecode
  let encoded_space = Regexp.regexp_string "%20"

  (* Encode slashes, + and spaces as the server does: the slashes, since a
     slash in a segment of a path must not separate segments, + always, and
     spaces as + with [~plus:true] (the default) or %20. [Url.urlencode] keeps
     the slashes and writes spaces %20; its [?with_plus] tells whether + is
     encoded. *)
  let encode ?(plus = true) s =
    let s = String.concat "%2F" (String.split_on_char '/' (Url.urlencode s)) in
    if plus then Regexp.global_replace encoded_space s "+" else s

  let make_encoded_parameters = Url.encode_arguments
  let split_path = Url.path_of_path_string
  let ssl_re = Regexp.regexp "^(https?):\\/\\/"

  let get_ssl s =
    Option.map
      (fun r -> Regexp.matched_group r 1 = Some "https")
      (Regexp.string_match ssl_re s 0)

  let browser_url s : Dom_html.location Js.t =
    let a = Dom_html.createA Dom_html.document in
    a##.href := Js.string s;
    Js.Unsafe.coerce a

  let resolve s = Js.to_string (browser_url s)##.href
  let has_get_args url = String.contains url '?'

  let add_get_args url get_args =
    if get_args = []
    then url
    else
      url ^ (if has_get_args url then "&" else "?") ^ encode_arguments get_args

  let string_of_url_path ~encode:enc l =
    String.concat "/" (if enc then List.map (encode ~plus:false) l else l)

  let path_of_url = function
    | Url.Http {Url.hu_path = path; _}
    | Url.Https {Url.hu_path = path; _}
    | Url.File {Url.fu_path = path; _} ->
        path

  let raw_path_re =
    Regexp.regexp "^([a-zA-Z][a-zA-Z0-9+.-]*://[^/?#]*)?/?([^?#]*)"

  let decode_segment s =
    decode (String.concat "%2B" (String.split_on_char '+' s))

  (* Js_of_ocaml decodes the path before splitting it. As [Common.sub_path] on
     the server, we split it first: a slash written %2F does not separate two
     segments, and + is not a space. *)
  let decoded_path_of_url_string s =
    Option.bind (Regexp.string_match raw_path_re s 0) (fun r ->
        Regexp.matched_group r 2
    )
    |> Option.value ~default:"" |> split_path |> List.map decode_segment

  let path_of_url_string s =
    match Url.url_of_string s with
    | Some path -> path_of_url path
    | _ ->
        (* assuming relative URL and improvising *)
        split_path (try String.(sub s 0 (index s '?')) with Not_found -> s)
end

let raise_error ?exn ?section fmt =
  let k msg =
    Logs.msg ?src:section Logs.Error (fun fmt -> fmt "%s" msg);
    match exn with Some exn -> raise exn | None -> failwith msg
  in
  Printf.ksprintf k fmt

let log_inspect obj = Console.console##log (Obj.repr obj)
let eliom_logs_src = Logs.Src.create "eliom"

(* The JavaScript stack of the error attached to [exn], if any. *)
let pp_js_stack ppf exn =
  match Option.bind (Js_error.of_exn exn) Js_error.stack with
  | Some stack -> Format.fprintf ppf "@\n%s" stack
  | None -> ()

let _ =
  Logs.set_reporter (Logs_browser.console_reporter ());
  Lwt.async_exception_hook :=
    fun exn ->
      Logs.err ~src:eliom_logs_src (fun fmt ->
          fmt "Lwt.async: %s%a" (Printexc.to_string exn) pp_js_stack exn
      )

let trace fmts =
  if Config.get_tracing ()
  then Printf.ksprintf (fun msg -> Logs.info (fun fmt -> fmt ">> %s" msg)) fmts
  else Printf.ksprintf ignore fmts

(* Debugging *)
let jsalert a = Dom_html.window##(alert a)
let alert fmt = Printf.ksprintf (fun s -> jsalert (Js.string s)) fmt

let confirm =
  let f s =
    let s = Js.string s in
    Dom_html.window##(confirm s) |> Js.to_bool
  in
  fun fmt -> Printf.ksprintf f fmt

let debug_var s v = Js.Unsafe.set Dom_html.window (Js.string s) v

module String = struct
  include String_base

  let eol_re = Regexp.regexp "[\r\n]"
  let remove_eols s = Regexp.global_replace eol_re s ""
end

(*****************************************************************************)

(* We do not use the deriving (un)marshaling even if typ is available
   because direct jsn (un)marshaling is very fast client side
*)
let to_json ?typ s =
  match Sys.backend_type with
  | Other "js_of_ocaml" -> Js.to_string (Json.output s)
  | _ -> (
    match typ with
    | Some typ -> Deriving_Json.to_string typ s
    | None -> Js.to_string (Json.output s)
  )

let of_json ?typ v =
  match Sys.backend_type with
  | Other "js_of_ocaml" -> Json.unsafe_input (Js.string v)
  | _ -> (
    match typ with
    | Some typ -> Deriving_Json.from_string typ v
    | None -> assert false
  )

let encode_header_value ~typ x =
  (* We remove end of lines *)
  String.remove_eols (to_json ~typ x)

let unmarshal_js var = Marshal.from_string (Js.to_bytestring var) 0

type file_info = File.file Js.t

(* js_of_ocaml has bindings (Crypto) only since version 6.5 *)
let get_random_values (a : Typed_array.uint8Array Js.t) : unit =
  Js.Optdef.case Js.Unsafe.global##.crypto
    (fun () ->
      failwith
        "make_cryptographic_safe_string: the JavaScript object crypto is not \
         available"
    )
    (fun crypto -> ignore (crypto##getRandomValues a))

let make_cryptographic_safe_string ?(len = 27) () =
  let alphabet =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_"
  in
  let random = new%js Typed_array.uint8Array len in
  get_random_values random;
  String.init len (fun i -> alphabet.[Typed_array.unsafe_get random i land 63])

module Dom_reference = struct
  class type ['a, 'b] map = object
    method set : 'a -> 'b -> unit Js.meth
    method get : 'a -> 'b Js.Optdef.t Js.meth
    method delete : 'a -> unit Js.meth
  end

  let create_map () : (_, _) map Js.t =
    let map = Js.Unsafe.global##._Map in
    new%js map

  let create_weak_map () : (_, _) map Js.t =
    let weakMap = Js.Unsafe.global##._WeakMap in
    new%js weakMap

  type key = unit ref

  let retain_map : (Obj.t, (key, Obj.t) map Js.t) map Js.t = create_weak_map ()
  let new_key () = ref ()

  let retain ?(key = new_key ()) node ~keep =
    let node = Obj.repr node in
    let m =
      Js.Optdef.get
        (retain_map##get node)
        (fun () ->
          let m = create_map () in
          retain_map##set node m;
          m
        )
    in
    m##set key (Obj.repr keep)

  let retain_generic = retain

  let release ~key node =
    let node = Obj.repr node in
    Js.Optdef.iter (retain_map##get node) (fun m -> m##delete key)

  let transfer ~key ~src ~dst =
    let src = Obj.repr src in
    Js.Optdef.iter
      (retain_map##get src)
      (fun m ->
        Js.Optdef.iter (m##get key) (fun keep -> retain dst ~key ~keep);
        m##delete key
      )
end
