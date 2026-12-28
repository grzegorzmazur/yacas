#!/bin/sh
# Makes ../fonts/stix-two-math.woff2 with the characters which the examples use,
# the sign of the square root (which no text contains) and the italic letters.
# Needs fonttools and brotli, and STIX Two Math, for example from
# npm install @fontsource/stix-two-math
cd "$(dirname "$0")" || exit
pyftsubset "${1:-node_modules/@fontsource/stix-two-math/files/stix-two-math-math-400-normal.woff2}" \
    --text-file=../_includes/examples.html --unicodes=U+221A,U+210E,U+1D434-1D467,U+1D6FC-1D71B \
    --flavor=woff2 --layout-features='*' --output-file=../fonts/stix-two-math.woff2
