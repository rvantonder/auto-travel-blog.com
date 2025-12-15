#!/bin/bash

trap on_sigint SIGINT
on_sigint() { echo "killing server"; pkill -9 -f 'server.exe'; echo "killing dune"; pkill -9 -f 'dune'; }

dune build --watch --profile dev &
disown
watchman-make -p '_build/default/server.exe' 'public/**' --run ./run.sh
