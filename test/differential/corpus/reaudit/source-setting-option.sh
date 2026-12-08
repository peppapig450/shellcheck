#!/bin/bash
source ./enable-inherit.inc
items=(one two)
f() { local items; printf "<%s>\n" "$items"; }
f
