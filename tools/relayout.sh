#!/bin/sh
# Cluster the objects used by a Linux REPL when a pseudo-terminal is available.
set -eu
world=$1
profile=${world%.mir}.profile
# A 32-bit VM (ELFCLASS32) must relocate the world. It touches every
# object on startup and the VM does not record a profile in that case.
if command -v script > /dev/null && [ "$(od -An -tu1 -j4 -N1 build/miser-vm)" -eq 2 ]; then
    rm -f "$profile"
    MISER_PROFILE_IMAGE="$profile" sh tools/measure-rss.sh \
        --warmup tools/warm-repl.lisp build/miser-profile-vm "$world" > /dev/null
    if [ -f "$profile" ]; then
        ./build/miser-vm --relayout "$profile" "$world" "$world"
    fi
fi
