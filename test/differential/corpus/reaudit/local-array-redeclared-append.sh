#!/bin/bash
f() {
  local -a items=(one two)
  local -a items+=three
  printf '<%s>\n' "${items[@]}"
}
f
