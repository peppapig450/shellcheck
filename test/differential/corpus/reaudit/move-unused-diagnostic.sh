#!/bin/bash
target=old
ref=target
declare -n ref
ref=new
printf "%s\n" "$target"
