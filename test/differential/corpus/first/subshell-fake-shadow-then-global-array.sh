#!/bin/bash
f() { ( local items=scalar ); items=(one two); }
f
printf "%s\n" "$items"
