# Module `Eliom.Mod_dom`

Cross browser dom manipulation functions

```ocaml
val get_body : 
  Js_of_ocaml.Dom.element Js_of_ocaml.Js.t ->
  Js_of_ocaml.Dom.element Js_of_ocaml.Js.t
```
```ocaml
val get_head : 
  Js_of_ocaml.Dom.element Js_of_ocaml.Js.t ->
  Js_of_ocaml.Dom.element Js_of_ocaml.Js.t
```
```ocaml
type selected_nodes = {
  links : Js_of_ocaml.Dom_html.anchorElement Js_of_ocaml.Dom.nodeList
          Js_of_ocaml.Js.t; (* Eliom links *)
  forms : Js_of_ocaml.Dom_html.formElement Js_of_ocaml.Dom.nodeList
          Js_of_ocaml.Js.t; (* Eliom forms *)
  process_nodes : Js_of_ocaml.Dom_html.element Js_of_ocaml.Dom.nodeList
                  Js_of_ocaml.Js.t; (* Process unique nodes *)
  closure_nodes : Js_of_ocaml.Dom_html.element Js_of_ocaml.Dom.nodeList
                  Js_of_ocaml.Js.t; (* Nodes with closures (events) *)
  attrib_nodes : Js_of_ocaml.Dom_html.element Js_of_ocaml.Dom.nodeList
                 Js_of_ocaml.Js.t; (* Nodes with client attributes *)
}
```
```ocaml
val select_nodes : 
  Js_of_ocaml.Dom_html.element Js_of_ocaml.Js.t ->
  selected_nodes
```
`select_nodes root` finds the nodes below `root` annotated by Eliom.

```ocaml
val select_request_nodes : 
  Js_of_ocaml.Dom_html.element Js_of_ocaml.Js.t ->
  Js_of_ocaml.Dom_html.element Js_of_ocaml.Dom.nodeList Js_of_ocaml.Js.t
```
`select_request_nodes root` finds the nodes below `root` in the page annotated to be: \* request unique nodes

```ocaml
val ancestor : 
  Js_of_ocaml.Dom.node Js_of_ocaml.Js.t ->
  Js_of_ocaml.Dom.node Js_of_ocaml.Js.t ->
  bool
```
`ancestor n1 n2` is true if `n1` is an ancestor of `n2`

```ocaml
val createEvent : 
  Js_of_ocaml.Js.js_string Js_of_ocaml.Js.t ->
  Js_of_ocaml.Dom_html.event Js_of_ocaml.Js.t
```
```ocaml
val copy_element : 
  Js_of_ocaml.Dom.element Js_of_ocaml.Js.t ->
  (Js_of_ocaml.Js.js_string Js_of_ocaml.Js.t -> bool) ->
  Js_of_ocaml.Dom_html.element Js_of_ocaml.Js.t
```
`copy_element e` creates recursively a fresh html from any xml element avoiding browser bugs

```ocaml
val html_document : 
  Js_of_ocaml.Dom.element Js_of_ocaml.Dom.document Js_of_ocaml.Js.t ->
  (Js_of_ocaml.Js.js_string Js_of_ocaml.Js.t -> bool) ->
  Js_of_ocaml.Dom_html.element Js_of_ocaml.Js.t
```
Assuming `d` has a body and head element, `html_document d` will return the same document as html

```ocaml
val replace_document_element : Js_of_ocaml.Dom.element Js_of_ocaml.Js.t -> unit
```
`replace_document_element page` displays the `<html>` element `page` instead of the one of the document.

```ocaml
val preload_css : Js_of_ocaml.Dom_html.element Js_of_ocaml.Js.t -> unit Lwt.t
```
`preload_css e` downloads every css included in every link elements that is a descendant of `e` and replace it and its linked css by inline `<style>` elements

```ocaml
val iter_nodeList : 
  'a Js_of_ocaml.Dom.nodeList Js_of_ocaml.Js.t ->
  ('a Js_of_ocaml.Js.t -> unit) ->
  unit
```
```ocaml
val iter_attrList : 
  Js_of_ocaml.Dom.attr Js_of_ocaml.Dom.namedNodeMap Js_of_ocaml.Js.t ->
  (Js_of_ocaml.Dom.attr Js_of_ocaml.Js.t -> unit) ->
  unit
```
Window scrolling.

```ocaml
type position = {
  html_top : float;
  html_left : float;
  body_top : float;
  body_left : float;
}
```
```ocaml
val position_of_json : Deriving_Json_lexer.lexbuf -> position
```
```ocaml
val position_to_json : Buffer.t -> position -> unit
```
```ocaml
val position_json : position Deriving_Json.t
```
```ocaml
val top_position : position
```
```ocaml
val getDocumentScroll : unit -> position
```
```ocaml
val refreshDocumentScroll : unit -> unit
```
Updates the position that `getDocumentScroll` returns. It is also done for each scroll event, but the program can start after the first ones.

```ocaml
val setDocumentScroll : position -> unit
```
