# OCaml Whist
Team Project for CS 3110

## Team Members:

Yiwen Lu - yl4243

Michelle Coles - mpc225 

Tanav Ray - tr427

Namitha Devulapalli - nbd29

Ashley Sherman - ajs675

## Building & Running

To run the client, run the following commands from the whist directory:

```bash
dune build bin/main.bc.js
cp _build/default/bin/main.bc.js public/
```
Open `http://<target_ip>:8080` in your browser.

To run the server, run the following from the whist directory:
```bash
dune exec lib/server/main_server.exe
```
Replace target_ip with the ip of the machine hosting the server.

