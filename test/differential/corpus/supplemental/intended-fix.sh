f() { local -n ref="$1"; ref+=(a); }
g() { local -n ref="$1"; echo "${ref[@]}"; }
