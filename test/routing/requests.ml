(* The requests of the test. *)

type t = Get of string | Post of string * (string * string) list

let to_string = function
  | Get url -> url
  | Post (url, params) ->
      Printf.sprintf "%s (POST%s)" url
        (String.concat ""
           (List.map (fun (n, v) -> Printf.sprintf " %s=%s" n v) params)
        )

let all =
  [ Get "/order?x=1"
  ; Get "/order?x=a"
  ; Get "/priority/last?x=1"
  ; Get "/priority/last?x=a"
  ; Get "/priority/first?x=1"
  ; Get "/priority/first?x=a"
  ; Get "/priority/low?x=1"
  ; Get "/suffix/page"
  ; Get "/suffix/page/other"
  ; Get "/suffix/dir/"
  ; Get "/suffix/dir"
  ; Get "/suffix/dir/page"
  ; Get "/suffix/dir/other"
  ; Get "/suffix/other"
  ; Get "/suffix/"
  ; Get "/suffix"
  ; Get "/high/page"
  ; Get "/high/dir"
  ; Get "/low/page"
  ; Get "/low/dir/"
  ; Get "/low/dir"
  ; Get "/low/other"
  ; Get "/both/dir"
  ; Get "/both/dir/x"
  ; Get "/both/page"
  ; Get "/both/page/x"
  ; Get "/attached"
  ; Get "/attached?y=1"
  ; Get "/attached?__co_eliom_x=1&__eliom__=a"
  ; Get "/attached?__co_eliom_x=1&__eliom__=b"
  ; Get "/attached?y=1&__co_eliom_x=1&__eliom__=a"
  ; (* With a non-localized parameter *)
    Get "/attached?__nl_n_other.z=1&__co_eliom_x=1&__eliom__=a"
  ; Get "/priority/first?__nl_n_other.z=1&x=1"
  ; Post ("/attached", ["__eliom_p__", "post"; "__co_eliom_x", "1"])
  ; Get "/low/page?__na_eliom_x=1&__eliom_na__name=pathless"
  ; Get "/low/page?__na_eliom_y=1&__eliom_na__name=pathless"
  ; Post ("/low/page", ["__eliom_na__name", "pathless_post"; "x", "2"])
  ; Post
      ( "/low/page?__na_eliom_x=1&__eliom_na__name=pathless"
      , ["__eliom_na__name", "pathless_post"; "x", "2"]
      )
  ; (* Unknown services *)
    Get "/attached?y=1&__co_eliom_x=1&__eliom__=unknown"
  ; Get "/attached?__co_eliom_x=1&__eliom_n__=unknown"
  ; Get "/attached?__co_eliom_y=1&__eliom__=a"
  ; Get "/nowhere?__co_eliom_x=1&__eliom__=unknown"
  ; Get "/suffix/dir?__co_eliom_x=1&__eliom__=unknown"
  ; Post ("/attached", ["__eliom_p__", "unknown"; "__co_eliom_x", "1"])
  ; Post
      ( "/attached?__co_eliom_x=1&__eliom__=a"
      , ["__eliom_p__", "unknown"; "__co_eliom_x", "2"]
      )
  ; Get "/low/page?__na_eliom_x=1&__eliom_na__name=unknown"
  ; Get "/suffix/dir?__na_eliom_x=1&__eliom_na__name=unknown"
  ; Post ("/low/page", ["__eliom_na__name", "unknown"; "x", "1"])
  ; Post
      ( "/low/page?__na_eliom_x=1&__eliom_na__name=pathless"
      , ["__eliom_na__name", "unknown"; "x", "1"]
      )
  ]
