# Installation Guide

## Downloading the Repo

Clone the repo to your local machine [from the github site](https://github.com/yiwen6826/team-16-project).

## Installing Dependencies

To install all of the OCaml dependencies, run

```bash
opam install dune lwt yojson ppx_deriving_yojson ounit2 js_of_ocaml js_of_ocaml-compiler js_of_ocaml-lwt js_of_ocaml-ppx
```

Note that in order to run the gui tests, you must have `node.js` installed. However, you can still run the actual program even without `node`.

## Running the Server

First, build the server using `dune build`.

Then run the following from the `whist` directory:
```bash
dune exec lib/server/main_server.exe <seed>
```
Note that the seed is an optional argument, and one will be randomly generated if the argument is omitted.

Finally, you will need to find out what your IP address is if you intend to play with friends. You can find this by poking around your computer, or request it from ifconfig.me:
```bash
curl ifconfig.me
```

## Running the Client

To run the client, you just need to build it and open the `.js` file that is created. You can use the script we have created by running the following from the `whist` directory:
```bash
bash build_client.sh
```

Then, go to http://<host-ip>:8080 where host-ip is the IP address of the person running the server (who can find their IP address from the instructions above). You should be able to access the server and play normally. If you are hosting the server on your own laptop and playing locally, you can just go to [http://localhost:8080 ](http://localhost:8080) without worrying about your IP.

## Testing

You can run the testing script by going to the test directory and running
```bash
bash run_tests.sh
```

Note that in order to test our GUI, we used Node.js to make a fake browser, so the GUI tests will not run without node. However, all of the other unit tests will run normally.