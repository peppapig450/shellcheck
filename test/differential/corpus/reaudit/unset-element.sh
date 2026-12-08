#!/bin/bash
items=(one two)
unset 'items[0]'
printf '%s\n' "$items"
