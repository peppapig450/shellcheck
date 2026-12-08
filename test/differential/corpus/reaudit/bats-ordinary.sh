#!/bin/bash
#!/usr/bin/env bats
@test 'case' { run printf '%s\n' one two; printf '%s\n' "$lines"; }
