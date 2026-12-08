#!/bin/bash
coproc { sleep 0.1; }
printf '%s\n' "$COPROC"
