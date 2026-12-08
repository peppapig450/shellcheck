#!/bin/bash
items=old
f() { local -n items=target; declare -g items=new; }
f
