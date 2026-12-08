#!/bin/bash
printf -v 'items[1]' %s one
printf '%s\n' "$items"
