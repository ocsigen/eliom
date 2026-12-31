# Module `Client_history.History`

```ocaml
val find_by_state_index : int -> page option
```
```ocaml
val replace : page -> unit
```
Replaces the page with the same state index. The new page, whose URL must be set, gets its other entries.

```ocaml
val past : unit -> string list
```
```ocaml
val future : unit -> string list
```
```ocaml
val max_num_doms : int option ref
```
The maximum number of pages whose DOM is kept in the cache. No limit with `None`.

```ocaml
val garbage_collect_doms : unit -> unit
```
Keeps in the cache the `max_num_doms` DOMs nearest to the active page, and removes the other ones.
