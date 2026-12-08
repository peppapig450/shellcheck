ref=(a b)
f() { local -n ref=target; }
f
printf "%s\n" "$ref"
