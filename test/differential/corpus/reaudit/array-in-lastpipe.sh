#!/bin/bash
shopt -s lastpipe
printf '%s' 'one two' | read -a items
printf '%s\n' "$items"
