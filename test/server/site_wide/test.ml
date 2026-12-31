(* Tests of the settings of states that apply to a whole site: global and
   default timeouts, scope hierarchies, session groups, the limit of sessions
   without a group and the collection of expired states. *)

open Eliom_test_server
open Helpers
open Lwt.Syntax

let sleep = Lwt_unix.sleep

(* [with_setting b set reset f] runs [f ()] with the setting of the site [set],
   then restores it with [reset]. *)
let with_setting b set reset f =
  let* _ = text b set in
  Lwt.finalize f (fun () -> Lwt.map ignore (text b reset))

(* [open_state kind b] opens a state of [kind] (data, service or persistent)
   for [b]: it is a URL that reads it, and its answers when the state is
   open and when it is closed. *)
let open_state kind b =
  match kind with
  | "data" ->
      let+ _ = text b "/set?v=d" in
      "/get", "d", ""
  | "service" ->
      let+ url = text b "/coservice" in
      url, "coservice", "fallback"
  | "persistent" ->
      let+ _ = text b "/persistent/set?v=p" in
      "/persistent/get", "p", ""
  | k -> failwith ("unknown kind " ^ k)

let kinds = ["data"; "service"; "persistent"]

(* A request recomputes the expiration dates of the states it uses, with the
   current timeouts. The tests open a state with a long timeout, or none, before
   setting the timeout to 1 s: the next read finds it open, however slow the
   server is, and starts the delay of 1 s. *)
let timeouts server =
  let case = case_browsers server in
  let global_timeout kind =
    case
      ("global timeout of " ^ kind ^ " states")
      (fun browser ->
        let admin = browser () and b = browser () in
        let setting = "/global_timeout?kind=" ^ kind in
        let* url, opened, closed = open_state kind b in
        with_setting admin (setting ^ "&t=1") setting (fun () ->
            let* () = check "before" opened b url in
            let* () = sleep 1.5 in
            check "after" closed b url
        )
      )
  in
  (* The expiration dates of the open states follow a new global timeout
     only when they are recomputed. *)
  let recompute ?(recompute = true) kind =
    (* Those of persistent states are recomputed in the background. *)
    let in_background = recompute && kind = "persistent" in
    case
      (Printf.sprintf "expiration dates of %s states%s" kind
         (if recompute then ", recomputed" else "")
      )
      (fun browser ->
        let admin = browser () and b = browser () in
        let setting = "/global_timeout?kind=" ^ kind in
        with_setting admin (setting ^ "&t=100") setting (fun () ->
            let* url, opened, closed = open_state kind b in
            let* () = check "before" opened b url in
            let* () =
              if in_background
              then check "not recomputed yet" "far" admin "/persistent/expiry"
              else Lwt.return_unit
            in
            let* _ =
              text admin
                (setting ^ "&t=1" ^ if recompute then "&recompute=on" else "")
            in
            let* () =
              if in_background
              then
                wait_for "recomputed" (( <> ) "far") admin "/persistent/expiry"
              else Lwt.return_unit
            in
            let* () = sleep 1.5 in
            check "after" (if recompute then closed else opened) b url
        )
      )
  in
  ( "timeouts"
  , List.map global_timeout kinds
    @ List.map recompute kinds
    @ [ recompute ~recompute:false "data"
      ; case "timeout of a user first" (fun browser ->
            let admin = browser () and b = browser () and c = browser () in
            let* _ = text b "/set?v=b" in
            let* _ = text b "/timeout" in
            let* _ = text c "/set?v=c" in
            let* _ = text c "/timeout?t=100" in
            with_setting admin "/global_timeout?kind=data&t=1"
              "/global_timeout?kind=data" (fun () ->
                let* () = check "no timeout, before" "b" b "/get" in
                let* () = check "longer timeout, before" "c" c "/get" in
                let* () = sleep 1.5 in
                let* () = check "no timeout" "b" b "/get" in
                check "longer timeout" "c" c "/get"
            )
        )
      ; case "default timeout" (fun browser ->
            (* For all scope hierarchies *)
            let admin = browser () and b = browser () in
            let* _ = text b "/other/set?v=o" in
            with_setting admin "/default_timeout?kind=data&t=1"
              "/default_timeout?kind=data" (fun () ->
                let* () = check "before" "o" b "/other/get" in
                let* () = sleep 1.5 in
                check "after" "" b "/other/get"
            )
        )
      ; case "default timeout of persistent states" (fun browser ->
            (* Of another hierarchy: the tests above set the global timeouts
             of the default hierarchy, which come first. *)
            let admin = browser () and b = browser () in
            let* _ = text b "/other/persistent/set?v=o" in
            with_setting admin "/default_timeout?kind=persistent&t=1"
              "/default_timeout?kind=persistent" (fun () ->
                let* () = check "before" "o" b "/other/persistent/get" in
                let* () = sleep 1.5 in
                check "after" "" b "/other/persistent/get"
            )
        )
      ] )

let hierarchies server =
  let case = case_browsers server in
  ( "scope hierarchies"
  , [ case "independent" (fun browser ->
          let b = browser () in
          let* _ = text b "/set?v=a" in
          let* _ = text b "/other/set?v=o" in
          let* _ = text b "/discard?scope=session" in
          let* () = check "discarded" "" b "/get" in
          let* () = check "other hierarchy" "o" b "/other/get" in
          let* _ = text b "/discard?scope=other" in
          check "other hierarchy discarded" "" b "/other/get"
      )
    ; case "discard all scopes" (fun browser ->
          let b = browser () in
          let* _ = text b "/set?v=a" in
          let* _ = text b "/other/set?v=o" in
          let* _ = text b "/group/join?name=all-g" in
          let* _ = text b "/group/set?v=g" in
          let* _ = text b "/discard_all_scopes" in
          let* () = check "session" "" b "/get" in
          let* () = check "other hierarchy" "" b "/other/get" in
          check "group" "" b "/group/get"
      )
    ] )

let groups server =
  let case = case_browsers server in
  ( "groups"
  , [ case "leave a group" (fun browser ->
          let a = browser () and b = browser () in
          let* _ = text a "/group/join?name=leave-g" in
          let* _ = text b "/group/join?name=leave-g" in
          let* _ = text a "/group/set?v=g" in
          let* () = check "name" "leave-g" a "/group/name" in
          let* _ = text a "/group/leave" in
          let* () = check "no group" "none" a "/group/name" in
          (* Without a group, the data of the group scope are those of the
           session. *)
          let* () = check "group data" "" a "/group/get" in
          check "other member" "g" b "/group/get"
      )
    ; case "list of groups" (fun browser ->
          let a = browser () and b = browser () in
          let* _ = text a "/group/join?name=list-a" in
          let* _ = text b "/group/join?name=list-b" in
          let+ groups = text a "/groups" in
          let groups = String.split_on_char ',' groups in
          Alcotest.(check (list bool))
            "listed" [true; true]
            [List.mem "list-a" groups; List.mem "list-b" groups]
      )
    ] )

let without_group server =
  let case = case_browsers server in
  ( "without a group"
  , [ case "limit of sessions" (fun browser ->
          (* The sessions of the site that are not in a group count together. *)
          let a = browser () and b = browser () and c = browser () in
          let* _ = text a "/set?v=a" in
          let* _ = text b "/set?v=b" in
          let* _ = text c "/set?v=c" in
          let* () = check "number of sessions" "2" a "/count" in
          let* () = check "second" "b" b "/get" in
          let* () = check "newest" "c" c "/get" in
          (* Last: reading a session reference without value opens a session,
           which would close another one. *)
          check "oldest" "" a "/get"
      )
    ; case "limit of the parent of a session" (fun browser ->
          (* A session without a group has no parent of its own: it cannot
           lower the limit of all the sessions without a group. *)
          let a = browser () and b = browser () in
          let* _ = text a "/set?v=a" in
          let* _ = text b "/set?v=b" in
          let* _ = text a "/max_in_parent?n=1" in
          let* () = check "number of sessions" "2" b "/count" in
          let* () = check "other session" "b" b "/get" in
          check "session of the request" "a" a "/get"
      )
    ; case "limit not positive" (fun browser ->
          (* The function raises Invalid_argument, and the limit does not
           change. *)
          let a = browser () and b = browser () in
          let* _ = text a "/set?v=a" in
          let* _ = text b "/set?v=b" in
          let* () = check "rejected" "invalid" a "/max_without_group?n=0" in
          let* () = check "number of sessions" "2" b "/count" in
          let* () = check "newest" "b" b "/get" in
          check "oldest" "a" a "/get"
      )
    ; case "new limit" (fun browser ->
          (* A new limit applies at once: the session used least recently is
           closed. *)
          let a = browser () and b = browser () in
          let* _ = text a "/set?v=a" in
          let* _ = text b "/set?v=b" in
          with_setting a "/max_without_group?n=1" "/max_without_group?n=2"
            (fun () ->
              let* () = check "number of sessions" "1" b "/count" in
              let* () = check "newest" "b" b "/get" in
              check "oldest, closed" "" a "/get"
          )
      )
    ] )

let collection server =
  let case = case_browsers server in
  ( "collection"
  , [ case "expired sessions" (fun browser ->
          (* [admin] opens no session. *)
          let admin = browser () in
          let a = browser () and b = browser () and c = browser () in
          let* _ = text a "/set?v=a" in
          let* _ = text b "/set?v=b" in
          let* _ = text c "/set?v=c" in
          let* () = check "open" "3" admin "/count" in
          let* _ = text admin "/timeout" in
          (* As in [timeouts], the next request gives them the timeout. *)
          let* _ = text a "/get" in
          let* _ = text b "/get" in
          let* _ = text c "/get" in
          (* Collected without being accessed *)
          wait_for "collected" (( = ) "0") admin "/count"
      )
    ] )

(* The limit of groups of the site, set by a member of a group that has
   states of one kind only: the group used least recently is closed. *)
let limit_of_groups kind server =
  let case = case_browsers server in
  ( "limit of groups"
  , match kind with
    | `Service ->
        [ case "service states" (fun browser ->
              let a = browser () and b = browser () and c = browser () in
              let* url_a = text a "/service/join?name=ga" in
              let* _ = text a "/service/max_groups?n=2" in
              let* url_b = text b "/service/join?name=gb" in
              let* url_c = text c "/service/join?name=gc" in
              let* () = check "second" "coservice" b url_b in
              let* () = check "newest" "coservice" c url_c in
              check "oldest" "fallback" a url_a
          )
        ; case "service states, least recently used" (fun browser ->
              (* [a] uses its group after [b] creates its own: the group of
               [b] is closed. *)
              let a = browser () and b = browser () and c = browser () in
              let* url_a = text a "/service/join?name=ga2" in
              let* _ = text a "/service/max_groups?n=2" in
              let* url_b = text b "/service/join?name=gb2" in
              let* () = check "used" "coservice" a url_a in
              let* url_c = text c "/service/join?name=gc2" in
              let* () = check "kept" "coservice" a url_a in
              let* () = check "newest" "coservice" c url_c in
              check "least recently used" "fallback" b url_b
          )
        ]
    | `Data ->
        [ case "data states" (fun browser ->
              let a = browser () and b = browser () and c = browser () in
              let* _ = text a "/data/join?name=da&v=a" in
              let* _ = text a "/data/max_groups?n=2" in
              let* _ = text b "/data/join?name=db&v=b" in
              let* _ = text c "/data/join?name=dc&v=c" in
              let* () = check "second" "b" b "/get" in
              let* () = check "newest" "c" c "/get" in
              check "oldest" "" a "/get"
          )
        ; case "data states, least recently used" (fun browser ->
              let a = browser () and b = browser () and c = browser () in
              let* _ = text a "/data/join?name=da2&v=a" in
              let* _ = text a "/data/max_groups?n=2" in
              let* _ = text b "/data/join?name=db2&v=b" in
              let* () = check "used" "a" a "/get" in
              let* _ = text c "/data/join?name=dc2&v=c" in
              let* () = check "kept" "a" a "/get" in
              let* () = check "newest" "c" c "/get" in
              (* Last: reading a session reference without value opens a
               session. *)
              check "least recently used" "" b "/get"
          )
        ] )

(* The anonymous coservices of the global table created during requests are
   limited for the whole site; those created during the initialisation of the
   site are not counted, and stay. *)
let anonymous_coservices server =
  let case = case_browsers server in
  ( "anonymous coservices"
  , [ case "limit of the site" (fun browser ->
          let a = browser () and b = browser () and c = browser () in
          let* initial = text a "/initial" in
          let* u1 = text a "/coservice?v=1" in
          let* u2 = text b "/coservice?v=2" in
          let* u3 = text c "/coservice?v=3" in
          let* () = check "initialisation" "initial" a initial in
          let* () = check "second" "coservice 2" a u2 in
          let* () = check "newest" "coservice 3" b u3 in
          check "oldest" "fallback" c u1
      )
    ] )

let run name exe suites =
  Server_harness.with_server exe (fun server ->
      Alcotest.run ~and_exit:false name (suites server)
  )

let () =
  run "eliom-server-site-wide" "./timeouts_server.exe" (fun server ->
      [timeouts server; hierarchies server; groups server]
  );
  run "eliom-server-without-group" "./no_group_server.exe" (fun server ->
      [without_group server]
  );
  run "eliom-server-collection" "./gc_server.exe" (fun server ->
      [collection server]
  );
  run "eliom-server-groups-of-services" "./groups_server.exe" (fun server ->
      [limit_of_groups `Service server]
  );
  run "eliom-server-groups-of-data" "./groups_server.exe" (fun server ->
      [limit_of_groups `Data server]
  );
  run "eliom-server-anonymous-coservices" "./anonymous_server.exe"
    (fun server -> [anonymous_coservices server]
  )
