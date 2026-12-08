#!/bin/bash
f() { local -a items; items=one; printf '%s\n' "$items"; }
f
