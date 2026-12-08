#!/bin/bash
local() { :; }
f() { local -a items; printf '<%s>\n' "$items"; }
f
