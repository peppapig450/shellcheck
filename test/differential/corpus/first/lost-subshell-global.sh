#!/bin/bash
( ref=old )
declare -n ref
ref=target
ref=new
printf "%s\n" "$target"
