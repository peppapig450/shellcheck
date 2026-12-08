#!/bin/bash
x='two words'
f() { local x=plain y="$x"; printf '<%s>\n' $y; }
f
