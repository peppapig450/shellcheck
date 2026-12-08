#!/bin/bash
#!/usr/bin/env bats
f() { run printf '%s\n' one two; printf '%s\n' "$lines"; }
