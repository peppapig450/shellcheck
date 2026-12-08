#!/bin/ksh
x=international
function f { typeset -a x=(one two); g; printf "<%s>\n" "$x"; }
g() { typeset x=changed; }
f
printf "<%s>\n" "$x"
