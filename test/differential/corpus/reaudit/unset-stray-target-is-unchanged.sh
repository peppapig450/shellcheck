#!/bin/bash
items=(one two)
unset -n items
items+=three
printf "<%s>\n" "${items[@]}"
