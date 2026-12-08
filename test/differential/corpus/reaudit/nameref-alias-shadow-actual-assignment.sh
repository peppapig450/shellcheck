#!/bin/bash
f() { local -n ref=target; ref=written; }
f
ref=unused
