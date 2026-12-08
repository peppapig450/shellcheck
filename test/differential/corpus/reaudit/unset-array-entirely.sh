#!/bin/bash
items=(one two)
unset items
items=scalar
printf '%s\n' "$items"
