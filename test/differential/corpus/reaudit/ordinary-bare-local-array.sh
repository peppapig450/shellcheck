#!/bin/bash
f() { local -a items; items[1]=two; printf '%s\n' "$items"; }
f
