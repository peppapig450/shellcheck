#!/bin/bash
printf -v 'items[0]' %s one
printf -v 'items[1]' %s two
printf "<%s>\n" "$items"
