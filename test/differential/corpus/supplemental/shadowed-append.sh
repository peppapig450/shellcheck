ref=(a b)
f() { local -n ref=target; }
f
ref+=c
printf "%s\n" "${ref[@]}"
