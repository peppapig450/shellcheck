#!/bin/bash
f() { if "$1"; then local -n out=target; else local out; fi; out=dead; }
f false
