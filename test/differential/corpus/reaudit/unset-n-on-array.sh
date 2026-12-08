#!/bin/bash
items=(one two)
unset -n items
printf '%s\n' "$items"
