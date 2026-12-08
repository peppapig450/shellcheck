#!/bin/bash
items=(old scalar)
declare items=(one two) scalar="$items"
printf "<%s>\n" "$scalar"
