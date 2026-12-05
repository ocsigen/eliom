; Per-package odoc configuration (read by odoc_driver, both on ocaml.org and
; by wodoc). Declares the dependencies whose modules and pages the manual
; references with the {!/package-or-library/...} path syntax.
(libraries
 ocsigenserver
 ocsigenserver.baselib
 lwt.unix
 ocsipersist
 js_of_ocaml
 js_of_ocaml.deriving
 reactiveData
 ocsigen-start.server
 ocsigen-toolkit.client)
(packages ocsigenserver ocsigen-start ocsigen-toolkit tyxml lwt js_of_ocaml reactiveData)
