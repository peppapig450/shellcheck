#!/bin/bash
items=before
declare items=(one two) scalar="$items"
printf '%s\n' "$scalar"
