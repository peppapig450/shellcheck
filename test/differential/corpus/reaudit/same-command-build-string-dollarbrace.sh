#!/bin/bash
x="two words"
declare x=plain y="${x}"
printf "<%s>\n" $y
