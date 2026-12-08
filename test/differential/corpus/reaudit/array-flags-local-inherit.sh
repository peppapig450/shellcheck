#!/bin/bash
f() { local -a items=(one two); local -a items=changed; printf "%s\n" "${items[@]}"; }
f
