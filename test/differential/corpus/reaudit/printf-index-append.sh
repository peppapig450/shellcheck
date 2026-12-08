#!/bin/bash
printf -v 'items[1]' %s one
items+=two
printf '%s\n' "${items[@]}"
