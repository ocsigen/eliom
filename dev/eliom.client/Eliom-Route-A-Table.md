# Module `A.Table`

```ocaml
type t = table
```
```ocaml
val add : 
  Raw_table.key ->
  'a ->
  ([> `Ptc of 'a ] as 'b) Raw_table.t ->
  'b Raw_table.t
```
```ocaml
val find : Raw_table.key -> [< `Ptc of 'a ] Raw_table.t -> 'a
```
```ocaml
val empty : unit -> 'a Raw_table.t
```
```ocaml
val remove : Raw_table.key -> 'a Raw_table.t -> 'a Raw_table.t
```
