#!/bin/bash
dune build && dune test
cd ..
dune build test/test_gui.bc.js && node _build/default/test/test_gui.bc.js
