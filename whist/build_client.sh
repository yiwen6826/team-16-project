#!/bin/bash
dune build && dune build bin/main.bc.js && cp _build/default/bin/main.bc.js public/