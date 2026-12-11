#!/bin/sh
# Print the time since boot as e.g. "2d 3h 14m" (macOS).

boot=$(sysctl -n kern.boottime | sed -E 's/^\{ sec = ([0-9]+),.*/\1/')
elapsed=$(( $(date +%s) - boot ))

days=$(( elapsed / 86400 ))
hours=$(( elapsed % 86400 / 3600 ))
minutes=$(( elapsed % 3600 / 60 ))

out=
[ "$days" -gt 0 ] && out="${days}d "
[ "$hours" -gt 0 ] && out="${out}${hours}h "
echo "${out}${minutes}m"
