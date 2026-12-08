// OUnit2 links against Unix, which js_of_ocaml only partly implements.
// Each stub is defined under both names: OCaml 4 uses unix_*, OCaml 5
// uses caml_unix_*. Weakdef lets a built-in version take over.

//Provides: unix_gethostname
//Requires: caml_string_of_jsstring
//Weakdef
function unix_gethostname() {
  return caml_string_of_jsstring("localhost");
}

//Provides: unix_environment
//Weakdef
function unix_environment() {
  return [0];
}

//Provides: unix_error_message
//Requires: caml_string_of_jsstring
//Weakdef
function unix_error_message() {
  return caml_string_of_jsstring("unix error");
}

//Provides: unix_gethostbyname
//Requires: caml_raise_not_found
//Weakdef
function unix_gethostbyname() {
  caml_raise_not_found();
}

//Provides: caml_unix_gethostname
//Requires: caml_string_of_jsstring
//Weakdef
function caml_unix_gethostname() {
  return caml_string_of_jsstring("localhost");
}

//Provides: caml_unix_environment
//Weakdef
function caml_unix_environment() {
  return [0];
}

//Provides: caml_unix_error_message
//Requires: caml_string_of_jsstring
//Weakdef
function caml_unix_error_message() {
  return caml_string_of_jsstring("unix error");
}

//Provides: caml_unix_gethostbyname
//Requires: caml_raise_not_found
//Weakdef
function caml_unix_gethostbyname() {
  caml_raise_not_found();
}