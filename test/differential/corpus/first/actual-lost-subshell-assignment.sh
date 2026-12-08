#!/bin/bash
( ref=target )
declare -n ref
printf "%s\n" "$ref"
