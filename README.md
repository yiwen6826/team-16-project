# OCaml Whist
Team Project for CS 3110

## Team Members:

Yiwen Lu - yl4243

Michelle Coles - mpc225 

Tanav Ray - tr427

Namitha Devulapalli - nbd29

Ashley Sherman - ajs675

## Building & Running

```bash
cd whist
opam install . --deps-only --with-test
dune test
dune build
```

Then serve `whist/public/` with any static HTTP server:

```bash
python3 -m http.server 3000 -d public
```

Open `http://localhost:3000` in your browser.
