#!/bin/bash
items=old
f() { local items=(one two); declare -g items=new; }
f
printf '<%s>\n' "$items"
