#!/bin/bash
f() {
    ( ref=old )
    local -n ref
    ref=target
    ref=new
}
f
printf "%s\n" "$target"
