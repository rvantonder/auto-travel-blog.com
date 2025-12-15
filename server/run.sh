#!/bin/bash

pkill -f './_build/default/server.exe'
./_build/default/server.exe &
disown
