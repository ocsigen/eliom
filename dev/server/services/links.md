# Creating links and forms

## Links

To create a link (`<a>`), use the [`Eliom.Content.Html.D.a`](./../../eliom.server/Eliom-Content-Html-D.md#val-a) function, as in these examples:

```ocaml
 open Eliom.Content

 let links = Eliom.Registration.Html.create
   ~path:(Eliom.Service.Path ["rep";"links"])
   ~meth:(Eliom.Service.Get Eliom.Parameter.unit)
 (fun () () ->
   Lwt.return
    Html.D.(
      html
       (head (title (txt "Links")) [])
       (body
         [p
          [a ~service:theservice [txt "coucou"] (); br ();
           a ~service:hello [txt "hello"] (); br ();
           a ~service:default
             [txt "default page of the dir"] (); br ();
           a ~service:uasuffix
             [txt "uasuffix"] (2007,06); br ();
           a ~service:service_with_params
             [txt "Service with params"] (42,(22,"ciao")); br ();
           a ~service:raw_serv
             [txt "raw_serv"] [("sun","yellow");("sea","blue and pink")]; br ();
           a
             ~service:(Eliom.Service.extern
                ~prefix:"http://fr.wikipedia.org"
                ~path:["wiki";""]
                ~meth:(Eliom.Service.Get
                         Eliom.Parameter.(suffix (all_suffix "suff")))
                ())
             [txt "OCaml on wikipedia"]
             ["OCaml"]; br ();
           Raw.a
             ~a:[a_href (Raw.uri_of_string "http://en.wikipedia.org/wiki/OCaml")]
             [txt "OCaml on wikipedia"]
         ]])))
```
[`Eliom.Content.Html.D.a`](./../../eliom.server/Eliom-Content-Html-D.md#val-a) takes as first parameter the service you want to link to. The second parameter is the text of the link. The last parameter is for GET parameters you want to put in the link. The type of this parameter and the name of GET parameters depend on the service you link to.

The link to Wikipedia shows how to define an external service (here it uses a suffix URL). For an external service without parameters, you can use the low level function [`Eliom.Content.Html.D.Raw.a`](./../../eliom.server/Eliom-Content-Html-D-Raw.md#val-a), if you don't want to create an external service explicitly. Note that the path must be a list of strings: do not write `["foo/bar"]`, but `["foo";"bar"]`; otherwise, the "/" will be encoded in the URL.<br/>

If you want to create (mutually or not) recursive pages, create the service using [`Eliom.Service.create`](./../../eliom.server/Eliom-Service.md#val-create) first, then register it in the table using (for example) [`Eliom.Registration.Html.register`](./../../eliom.server/Eliom-Registration-Html.md#val-register):

```ocaml
let linkrec =
  Eliom.Service.create
    ~path:(Eliom.Service.Path ["linkrec"])
    ~meth:(Eliom.Service.Get Eliom.Parameter.unit) ()

let () =
  Eliom.Registration.Html.register
    ~service:linkrec
    (fun () () ->
       Lwt.return
         (html
            (head (title (txt "")) [])
            (body [p [a ~service:linkrec [txt "click"] ()]])))
```
You can also refer to *the current service* via `reload_action` ([`Eliom.Service_sigs.S.reload_action`](./../../eliom.server/Eliom-Service_sigs-module-type-S.md#val-reload_action)).

## Forms

### Raw forms

Modules [`Eliom.Content.Html.F`](./../../eliom.server/Eliom-Content-Html-F.md) and [`Eliom.Content.Html.D`](./../../eliom.server/Eliom-Content-Html-D.md) define form elements with the usual typed interface from TyXML. Use this for example if you have a client side program and want to manipulate the form contents from client side functions (for example do a server function call with the form elements content).

Example:

```ocaml
let%shared mk_form ()
  =
  let open Eliom.Content.Html in
  let open Eliom.Content.Html.F in
  let theinput = D.input () in
  let thesubmit =
    D.input ~a:[a_input_type `Submit; a_value "Go"] ()
  in
  Raw.form
    ~a:
      [ a_onsubmit
          [%client
            fun ev ->
              let value =
                Js.to_string (Eliom.Content.Html.To_dom.of_input ~%theinput)##.value
              in
              ...
          ]
      ]
    [theinput; thesubmit]
```

### Typed forms towards GET services

In contrast, modules `Eliom.Content.Html.D.Form` and `Eliom.Content.Html.F.Form` provide functions for creating typed forms towards Eliom services. Use them if you want to create regular HTML forms (with a submit button).

Our examples use shorthands to these modules, e.g., simply `Form`, assuming an appropriate context. See [`Eliom.Content_sigs.LINKS_AND_FORMS.Form`](./../../eliom.server/Eliom-Content_sigs-module-type-LINKS_AND_FORMS-Form.md) for the `Form` API documentation.

The function `Eliom.Content.Html.D.Form.get_form` allows creation of forms that use the GET method (parameters in the URL). It works like [`Eliom.Content.Html.D.a`](./../../eliom.server/Eliom-Content-Html-D.md#val-a) but takes a *function* that creates the form from the parameters names as parameter.

```ocaml
let create_form =
  (fun (number_name, (number2_name, string_name)) ->
    Html.D.(
      [p [txt "Write an int: ";
        Form.input ~input_type:`Text ~name:number_name Form.int;
        txt "Write another int: ";
        Form.input ~input_type:`Text ~name:number2_name Form.int;
        txt "Write a string: ";
        Form.input ~input_type:`Text ~name:string_name Form.string;
        Form.input ~input_type:`Submit ~value:"Click" Form.string]]
    ))

let form =
  Eliom.Registration.Html.create
    ~path:(Eliom.Service.Path ["form"])
    ~meth:(Eliom.Service.Get Eliom.Parameter.unit)
    (fun () () ->
       let f = Html.D.Form.get_form ~service:service_with_params create_form in
       Lwt.return
         (html
           (head (title (txt "")) [])
           (body [f])))
```
Parameter names are typed to make sure that they are used properly. The form-creating functions in Eliom.Content.Html.D.Form (respectively Eliom.Content.Html.F.Form) accept an argument of type `Eliom.Content.Html.D.Form.param` (respectively `Eliom.Content.Html.F.Form.param`), which needs to match the type of the parameter used. For example, number\_name has type `[`One of int] param_name`, so Form.int must be used with Form.input (or with the other widgets), whereas string\_name has type `[`One of string] param_name` and must be used in conjunction with the argument Form.string. Form widgets are described in detail in `Eliom.Content.Html.D.Form` (and `Eliom.Content.Html.F.Form`).

For untyped forms, you may use functions from the module [`Eliom.Content.Html.D.Raw`](./../../eliom.server/Eliom-Content-Html-D-Raw.md). Here is a form linking to our (untyped) service `raw_serv`.

```ocaml
let raw_form =
  Eliom.Registration.Html.create
    ~path:(Eliom.Service.Path ["anyform"])
    ~meth:(Eliom.Service.Get Eliom.Parameter.unit)
    (fun () () ->
      Lwt.return
        Html.D.(html
                   (head (title (txt "")) [])
                   (body
                      [h1 [txt "Any Form"];
                       Form.get_form ~service:raw_serv
                         (fun () ->
                           [p [txt "Form to raw_serv: ";
                               input ~a:[a_input_type `Text; a_name "plop"] ();
                               input ~a:[a_input_type `Text; a_name "plip"] ();
                               input ~a:[a_input_type `Text; a_name "plap"] ();
                               input ~a:[a_input_type `Submit; a_value "Click"] ()]])
                        ])))
```

### POST parameters

By default Web page parameters are transferred in the URL (GET parameters). A Web page may also expect POST parameters (that is, parameters that are not in the URL but in the body of the HTTP request, if the POST method is used).

```ocaml
let no_post_param_service =
  Eliom.Registration.Html.create
    ~path:(Eliom.Service.Path ["post"])
    ~meth:(Eliom.Service.Get Eliom.Parameter.unit)
    (fun () () ->
      Lwt.return
        (html
         (head (title (txt "")) [])
         (body [h1 [txt
                      "Version of the page without POST parameters"]])))

let my_service_with_post_params =
  Eliom.Registration.Html.create_attached_post
    ~fallback:no_post_param_service
    ~post_params:Eliom.Parameter.(string "value")
    (fun () value ->
      Lwt.return
        (html
         (head (title (txt "")) [])
         (body [h1 [txt value]])))
```
Services may take both GET and POST parameters:

```ocaml
let get_no_post_param_service =
  Eliom.Registration.Html.create
    ~path:(Eliom.Service.Path ["post2"])
    ~meth:(Eliom.Service.Get (Eliom.Parameter.int "i"))
    (fun i () ->
      Lwt.return
        (html
         (head (title (txt "")) [])
         (body [p [txt "No POST parameter, i:";
                   em [txt (string_of_int i)]]])))

let my_service_with_get_and_post =
  Eliom.Registration.Html.create
    ~path:(Eliom.Service.Path ["post2"])
    ~meth:(Eliom.Service.Post (Eliom.Parameter.int "i",
                               Eliom.Parameter.string "value"))
    (fun i value ->
      Lwt.return
        (html
           (head (title (txt "")) [])
           (body [p [txt "Value: ";
                     em [txt value];
                     txt ", i: ";
                     em [txt (string_of_int i)]]])))
```

### POST forms

To create a POST form, use the `Eliom.Content.Html.D.Form.post_form` function. It is similar to `Eliom.Content.Html.D.Form.get_form` with an additional parameter for the GET parameters you want to put in the URL (if any). Here, `form2` is a page containing a form to the service `my_service_with_post_params`, and `form3` (defined using the TyXML syntax extension) contains a form to `my_service_with_get_and_post`, with a GET parameter. `form4` is a form to an external page.

*Warning:* Some examples in this section use the Tyxml syntax extension. (See [Tyxml's manual](../../../../tyxml/dev/tyxml/ppx.md)). *Warning:* The Tyxml syntax extension is in opam package `tyxml-ppx`. Install it, then add it to the PPX of your project: in a project made from the template `app`, add `--preprocess tyxml-ppx` to the invocation of `ocsigen-dune-rules` in its `dune` files, and run `dune runtest --auto-promote` to regenerate the build rules.

```ocaml
  let form2 =
    Eliom.Registration.Html.create
      ~path:(Eliom.Service.Path ["form2"])
      ~meth:(Eliom.Service.Get Eliom.Parameter.unit)
      (fun () () ->
         let f =
           (Eliom.Content.Html.D.Form.post_form ~service:my_service_with_post_params
              (fun chaine ->
                 [p [txt "Write a string: ";
                  Form.input
                    ~input_type:`Text ~name:chaine
                    Form.string]]) ())
         in
         Lwt.return
           (html
             (head (title (txt "form")) [])
             (body [f])))

let form3 =
  Eliom.Registration.Html.create
    ~path:(Eliom.Service.Path ["form3"])
    ~meth:(Eliom.Service.Get Eliom.Parameter.unit)
    (fun () () ->
       let module Html = Html.D in
       let f  =
         (Eliom.Content.Html.D.Form.post_form ~service:my_service_with_get_and_post
            (fun chaine ->
              [ [%html "<p> Write a string:
                      "[Form.input
                          ~input_type:`Text ~name:chaine
                          Form.string]" </p>"])
            222) in
       Lwt.return
         [%html "<html>
              <head><title>Example</title></head>
              <body>"[f]"</body></html>"])

let form4 =
  Eliom.Registration.Html.create
    ~path:(Eliom.Service.Path ["form4"])
    ~meth:(Eliom.Service.Get Eliom.Parameter.unit)
  (fun () () ->
     let module Html = Eliom.Content.Html.D in
     let f  =
       (Eliom.Content.Html.D.Form.post_form
          ~service:(Eliom.Service.extern
             ~prefix:"http://www.petizomverts.com"
             ~path:["zebulon"]
             ~meth:
               (Eliom.Service.Post
                  (Eliom.Parameter.int "i", Eliom.Parameter.string "chaine"))
             ())
          (fun chaine ->
            [ [%html "<p> Write a string:
                     "[Form.input ~input_type:`Text ~name:chaine
                         Form.string]" </p> "])
          222) in
     Lwt.return
       (html
        (head (title (txt "form")) [])
        (body [f])))
```

## Advanced forms and parameters

This section shows more advanced use of page parameters and corresponding forms.

### Parsing parameters using regular expressions

`Eliom.Parameter.regexp` allows parsing page parameters using (Perl-compatible) regular expressions, of type `Re.Pcre.regexp` (from the [Re](https://github.com/ocaml/ocaml-re) library). The following example shows a service that accepts only parameters values enclosed between `[` and `]`:

```ocaml
let myregexp = Re.Pcre.regexp "\\[(.*)\\]"

let regexpserv =
  Eliom.Registration.Html.create
    ~path:(Eliom.Service.Path ["regexp"])
    ~meth:(Eliom.Service.Get
            Eliom.Parameter.(regexp myregexp "$1" ~to_string:(fun s -> s) "myparam"))
    (fun g () ->
      Lwt.return
        Html.D.(html
                  (head (title (txt "")) [])
                  (body [p [txt g]])))
```

### Boolean checkboxes

A page may take a parameter of type bool. A possible use of this type is in a form with *boolean checkboxes*, as in the example below:

```ocaml
(* Form with bool checkbox: *)
let bool_params =
  Eliom.Registration.Html.create
    ~path:(Eliom.Service.Path ["bool"])
    ~meth:(Eliom.Service.Get Eliom.Parameter.(bool "case"))
  (fun case () ->
    let module Html = Html.D in
    Lwt.return
      [%html "<html>
           <head><title>Example</title></head>
           <body>
           <p>
             "[txt (if case then "checked" else "not checked")]"
           </p>
           </body>
         </html> "])

let create_form_bool casename =
    let module Html = Html.D in
    [ [%html "<p>check? "[Form.bool_checkbox_one ~name:casename ()]" <br/>
        "[Form.input ~input_type:`Submit ~value:"Click" Form.string]"</p> "] ]

let form_bool =
  Eliom.Registration.Html.create
    ~path:(Eliom.Service.Path ["formbool"])
    ~meth:(Eliom.Service.Get Eliom.Parameter.unit)
  (fun () () ->
     let module Html = Html.D in
     let f = Form.get_form ~service:bool_params create_form_bool in
     Lwt.return
       [%html "<html>
            <head><title>Example</title></head>
            <body> "[f]" </body>
          </html> "])


```
*Important warning:* As you can see, browsers do not send any value for unchecked boxes\! An unchecked box is equivalent to no parameter at all\! Thus it is not possible to distinguish between a service taking a boolean and a service taking no parameter at all (if they share the same URL). In Eliom services with higher priority are tried first, and then they are tried in order of registration. The first matching service will answer.<br/>

Other types similar to bool:

- `Eliom.Parameter.opt` (page taking an optional parameter),
- `Eliom.Parameter.sum` (either a parameter or another).
See [`Eliom.Parameter_sigs.S`](./../../eliom.server/Eliom-Parameter_sigs-module-type-S.md).

### Type set

A page may take several parameters of the same name. It is useful when you want to create a form with a variable number of fields. To do that with Eliom, use the type `Eliom.Parameter.set`. For example, set int "val" means that the page will take zero, one, or several parameters of name "val", all of type int. The function you register will receive the parameters in a list. Example:

```ocaml
let set = Eliom.Registration.Html.create
    ~path:(Eliom.Service.Path ["set"])
    ~meth:(Eliom.Service.Get Eliom.Parameter.(set string "s"))
  (fun l () ->
    let module Html = Html.D in
    let ll =
      List.map
        (fun s -> [%html "<strong>"[txt s]"</strong>"]) l
    in
    Lwt.return
    [%html "<html>
         <head><title>Example</title></head>
         <body>
         <p>
           You sent:
           "ll"
         </p>
         </body>
       </html> "])
```
These parameters may come from several kinds of widgets in forms. Here is an example of a form with several checkboxes, all sharing the same name, but with different values:

```ocaml
(* form to set *)
let setform = Eliom.Registration.Html.create
    ~path:(Eliom.Service.Path ["setform"])
    ~meth:(Eliom.Service.Get Eliom.Parameter.unit)
    (fun () () ->
      Lwt.return
        (html
           (head (title (txt "")) [])
           (body [h1 [txt "Set Form"];
                  Form.get_form ~service:set
                    (fun n ->
                      [p [txt "Form to set: ";
                          Form.checkbox
                            ~name:n ~value:"box1"
                            Form.string;
                          Form.checkbox
                            ~name:n ~value:"box2" ~checked:true
                            Form.string;
                          Form.checkbox
                            ~name:n ~value:"box3"
                            Form.string;
                          Form.checkbox
                            ~name:n ~value:"box4"
                            Form.string;
                          Form.input
                            ~input_type:`Submit ~value:"Click"
                            Form.string]])
                ])))
```
Once again, note that there is no difference between an empty set or no parameter at all. If you register a service without parameters and a service with a set of parameters on the same URL, the service with higher priority, or the firstly registered service that matches, will answer.

### Select

Here is an example of a select box.

```ocaml
let select_example_result = Eliom.Registration.Html.create
    ~path:(Eliom.Service.Path ["select"])
    ~meth:(Eliom.Service.Get Eliom.Parameter.(string "s"))
    (fun g () ->
      Lwt.return
        (html
           (head (title (txt "")) [])
           (body [p [txt "You selected: ";
                     strong [txt g]]])))

let create_select_form =
  (fun select_name ->
    Html.D.(
      [p [txt "Select something: ";
        Form.select Form.string ~name:select_name
          (Form.Option ([] (* attributes *),
                        "Bob" (* value *),
                        None (* Content, if different from value *),
                        false (* not selected *))) (* first line *)
          [Form.Option ([], "Marc", None, false);
          (Form.Optgroup
          ([],
           "Girls",
           ([], "Karin", None, false),
           [([a_disabled ()], "Juliette", None, false);
            ([], "Alice", None, true);
            ([], "Germaine", Some (txt "Bob's mother"), false)]))]
          ;
        Form.input ~input_type:`Submit ~value:"Send" Form.string]]
    ))

let select_example =
  Eliom.Registration.Html.create
    ~path:(Eliom.Service.Path ["select"])
    ~meth:(Eliom.Service.Get Eliom.Parameter.unit)
  (fun () () ->
     let open Html.D in
     let f = Form.get_form ~service:select_example_result create_select_form in
     Lwt.return
       (html
         (head (title (txt "")) [])
         (body [f])))
```
To do "multiple" select boxes, use functions like `Eliom.Content.Html.D.Form.multiple_select`. As you can see in the type, the service must be declared with parameters of type `Eliom.Parameter.set`.

### Clickable images

Here is an example of a clickable image. You receive the coordinates the user clicked on.

```ocaml
  let coord = Eliom.Registration.Html.create
    ~path:(Eliom.Service.Path ["coord"])
    ~meth:(Eliom.Service.Get Eliom.Parameter.(coordinates "coord"))
  (fun c () ->
    let module Html = Html.D in
    Lwt.return
      [%html" <html>
           <head><title>Example</title></head>
           <body>
           <p>
             You clicked on coordinates:
             ("[txt (string_of_int c.abscissa)]", "[txt (string_of_int c.ordinate)]")
           </p>
           </body>
         </html> "])

(* form to image *)
let imageform = Eliom.Registration.Html.create
    ~path:(Eliom.Service.Path ["imageform"])
    ~meth:(Eliom.Service.Get Eliom.Parameter.unit)
    (fun () () ->
      Lwt.return
        (html
           (head (title (txt "")) [])
           (body [h1 [txt "Image Form"];
                  Form.get_form ~service:coord
                    (fun n ->
                      [p [Form.image_input
                            ~src:(make_uri ~service:(Eliom.Service.static_dir ()) ["ocsigen5.png"])
                            ~name:n
                            ()]])
                ])))
```

### Type list

Another way (than `Eliom.Parameter.set`) to do variable length forms is to use indexed lists (using `Eliom.Parameter.list`). The use of that feature is a bit more complex than set. Here is an example of service taking an indexed list as parameter:

```ocaml
(* lists *)
let service_list =
  Eliom.Registration.Html.create
    ~path:(Eliom.Service.Path ["thepath"])
    ~meth:(Eliom.Service.Get Eliom.Parameter.(list "a" (string "str")))
    (fun l () ->
      let open Eliom.Content.Html.D in
      let ll = List.map (fun s -> strong [txt s]) l in
      Lwt.return (html (head (title (txt "Example")) []) (body [p ll])))
```
*Warning:* As for sets or bools, if a request has no parameter, it will be considered as the empty list. Services with higher priority are tried first, otherwise they are tried in order of registration.

As you see, the name of each list element is built from the name of the list, the name of the list element, and an index. To spare you creating yourself these names, Eliom provides you an iterator to create them.

```ocaml
(* Form with list: *)
let create_listform f =
  (* Here, f.it is an iterator like List.map,
     but it must be applied to a function taking 3 arguments
     (unlike 1 in map), the first one being the name of the parameter,
     and the second one the element of list.
     The last parameter of f.it is the code that must be appended at the
     end of the list created
  *)
  let open Eliom.Content.Html.D in
  f.Eliom.Parameter.it
    (fun stringname v init ->
      p
        [ txt "Write the value for "
        ; txt v
        ; txt " :"
        ; Form.input ~input_type:`Text ~name:stringname Form.string ]
      :: init)
    ["one"; "two"; "three"; "four"]
    [p [Form.input ~input_type:`Submit ~value:"Click" Form.string]]

let _ =
  Eliom.Registration.Html.create
    ~path:(Eliom.Service.Path ["listform"])
    ~meth:(Eliom.Service.Get Eliom.Parameter.unit)
    (fun () () ->
      let open Eliom.Content.Html.D in
      let f = Form.get_form ~service:service_list create_listform in
      Lwt.return (html (head (title (txt "Example")) []) (body [f])))
```
*Important warning:* As we have seen in the section about boolean (or optional) parameters, it is not possible to distinguish between a boolean with value "false", and no parameter at all. This causes problems if you create a list of boolean or optional values, as it is not possible to know the length of the list. In that case, Eliom always takes the shortest possible list.

### Forms and suffixes

Service with "suffix" URLs have an equivalent version with usual parameters, allowing creation of forms towards such services. Example:

```ocaml
(* Form for service with suffix: *)
let create_suffixform ((suff, endsuff),i) =
     let module Html = Eliom.Content.Html.D in
    [%html "<p>Write the suffix:
      "[Form.input ~input_type:`Text ~name:suff Form.int]" <br/>
      Write a path: "[Form.input ~input_type:`Text ~name:endsuff
         (Form.user (Ocsigen_base.Lib.Url.string_of_url_path ~encode:false))]
         " <br/>
      Write an int: "[Form.input ~input_type:`Text ~name:i Form.int]" <br/>
      "[Form.input ~input_type:`Submit ~value:"Click" Form.string]"</p> "]

let suffixform = Eliom.Registration.Html.create
  ~path:(Eliom.Service.Path ["suffixform"])
  ~meth:(Eliom.Service.Get Eliom.Parameter.unit)
  (fun () () ->
     let f = Form.get_form ~service:isuffix create_suffixform in
     let module Html = Eliom.Content.Html.D in
     Lwt.return
      [%html "<html>
           <head><title>Example</title></head>
           <body> "[f]" </body>
         </html> "])

```
The whole suffix `endsuff` is a list of strings: the form writes it with `Ocsigen_base.Lib.Url.string_of_url_path ~encode:false`.

### Uploading files

The `Eliom.Parameter.file` parameter type allows files to be sent in your request. The service gets something of type [`Ocsigen.Extensions.file_info`](../../../../ocsigenserver/dev/Ocsigen-Extensions.md#type-file_info). You can extract information from it using these functions (from [`Eliom.Request_info`](./../../eliom.server/Eliom-Request_info.md)):

```ocaml
val get_tmp_filename : Ocsigen.Extensions.file_info -> string
val get_filesize : Ocsigen.Extensions.file_info -> int64
val get_original_filename : Ocsigen.Extensions.file_info -> string

```
[`Eliom.Request_info.get_tmp_filename`](./../../eliom.server/Eliom-Request_info.md#val-get_tmp_filename) returns the actual name of the uploaded file on the hard drive. [`Eliom.Request_info.get_original_filename`](./../../eliom.server/Eliom-Request_info.md#val-get_original_filename) gives the original filename.

To enable file upload, you must configure a directory for uploaded files in Ocsigen's configuration file. For example:  \<uploaddir\>/tmp\</uploaddir\>

Files are kept in this directory only while processing the request. They are automatically removed afterwards. Therefore, your services must copy the files somewhere else, if the files are to be kept. In the following example, we create a new hard link to the file to keep it. (The destination must be on the same partition of the disk.)

```ocaml
let upload = Eliom.Service.create
    ~path:(Eliom.Service.Path ["upload"])
    ~meth:(Eliom.Service.Get Eliom.Parameter.unit)
    ()

let upload2 = Eliom.Registration.Html.create
   ~path:(Eliom.Service.Path ["upload"])
   ~meth:(Eliom.Service.Post (Eliom.Parameter.unit,
                              Eliom.Parameter.file "file"))
    (fun () file ->
      let to_display =
        let newname = "/tmp/thefile" in
        (try Unix.unlink newname
         with Unix.Unix_error (Unix.ENOENT, _, _) -> ());
        Logs.debug (fun m -> m "%s" (Eliom.Request_info.get_tmp_filename file));
        Unix.link (Eliom.Request_info.get_tmp_filename file) newname;
        let fd_in = open_in newname in
        try
          let line = input_line fd_in in close_in fd_in; line (*end*)
        with End_of_file -> close_in fd_in; "vide"
      in
      Lwt.return
        (html
           (head (title (txt "Upload")) [])
           (body [h1 [txt to_display]])))


let () = Eliom.Registration.Html.register ~service:upload
    (fun () () ->
      let f =
        (Form.post_form ~service:upload2
           (fun file ->
             [p [Form.file_input ~name:file ();
                 br ();
                 Form.input ~input_type:`Submit ~value:"Send" Form.string
               ]]) ()) in
      Lwt.return
        (html
           (head (title (txt "form")) [])
           (body [f])))


```

### Raw POST data (advanced use)

By specifying `~meth:(Eliom.Service.Post (g, Eliom.Parameter.raw_post_data))`, it is possible to create a service that takes as parameter any POST data, as a stream. The only restriction is that it does not work if the content-type corresponds to URL encoded form data or multipart data (because in these cases, there are POST parameters, which are decoded by Eliom to find the service).

A client program calls such a service with `Eliom.Client.call_service ~service g (Some (content_type, content))`, where the content type and the content are strings, or with `None` to send no body. The service must have a path: the name of a service without path would be in the body.

See the API reference for more information.
