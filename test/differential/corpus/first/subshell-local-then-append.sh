#!/bin/bash
items=(one two)
f() { ( local items=scalar ); items+=three; }
f
printf "%s\n" "${items[@]}"
