# Module `Parameter_base.Remaining`

```ocaml
type 'a t
```
```ocaml
val empty : 'a t
```
```ocaml
val is_empty : 'a t -> bool
```
```ocaml
val of_list : (string * 'a) list -> 'a t
```
```ocaml
val to_list : 'a t -> (string * 'a) list
```
In the order of the list given to [`of_list`](./#val-of_list)

```ocaml
val take : string -> 'a t -> 'a * 'a t
```
The first value with this name, and the others.

raises [`Not_found`](https://ocaml.org/p/ocaml-compiler/5.4.0/doc/stdlib/Stdlib/index.html#exception-Not_found) if there is none
```ocaml
val same : 'a t -> 'a t -> bool
```
Whether nothing was taken, if one of the states comes from the other

```ocaml
val names : prefix:string -> 'a t -> string Seq.t
```
The names that start with `prefix`, without duplicates
