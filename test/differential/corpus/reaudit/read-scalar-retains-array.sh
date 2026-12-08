#!/bin/bash
items=(one two)
read -r items <<< changed
printf "<%s>\n" "$items"
