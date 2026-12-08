#!/usr/bin/env bats
setup() {
  run printf '%s\n' one two
  printf '%s\n' "$lines"
}
@test "sample" {
  true
}
