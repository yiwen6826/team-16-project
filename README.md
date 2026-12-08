# OCaml Whist
Team Project for CS 3110

## Team Members:

Yiwen Lu - yl4243

Michelle Coles - mpc225 

Tanav Ray - tr427

Namitha Devulapalli - nbd29

Ashley Sherman - ajs675

## Building & Running

If you have never run the project before, you may need to install some packages. 
Run
```opam install dune lwt yojson ppx_deriving_yojson ounit2 js_of_ocaml js_of_ocaml-compiler js_of_ocaml-lwt js_of_ocaml-ppx```

To run the client, run `build_client.sh` script:

```bash
cd whist
bash build_client.sh
```
Open `http://<target_ip>:8080` in your browser. After building the first time, you do not need to rebuild to run the client.

To run the server, run the following from the whist directory:
```bash
dune exec lib/server/main_server.exe
```
Replace target_ip with the ip of the machine hosting the server.

## Running Tests

To run tests, run our script:

```bash
cd test
bash run_tests.sh
```