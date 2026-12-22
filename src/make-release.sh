#!/bin/sh
set -eu
cd "$(dirname "$0")"

case "${1:-all}" in
    all|vic20|c64) ;;
    *) echo "Usage: $0 [vic20|c64|all]" >&2; exit 2 ;;
esac

if [ "${1:-all}" != vic20 ]; then
    mkdir -p ../bin/c64
    for region in NTSC PAL; do
        suffix=$(printf '%s' "$region" | tr 'A-Z' 'a-z')
        make -B TARGET=c64 REGION="$region" cart
        cp monster.crt "../bin/c64/monster-$suffix.crt"
    done
fi

if [ "${1:-all}" != c64 ]; then
    # The standard distribution includes a prebuilt installer.
    if [ -f installer/install.asm ]; then
        make -B TARGET=vic20 installer.prg
        cp installer.prg ../bin/vic20/
    fi

    # soft4x8 is the default screen mode and keeps the unsuffixed names.
    modes=soft4x8
    if [ -d vic20/hard8x8 ]; then
        modes="$modes hard8x8"
    fi

    for mode in $modes; do
        if [ "$mode" = soft4x8 ]; then
            tag=
        else
            tag="-$mode"
        fi

        for region in NTSC PAL; do
            suffix=$(printf '%s' "$region" | tr 'A-Z' 'a-z')
            make -B TARGET=vic20 REGION="$region" SCREEN_MODE="$mode" \
                JIFFYDOS=0 cart
            cp monster.bin "../bin/vic20/monster$tag-$suffix.bin"

            # The fastloader sources are optional in a source checkout.
            if [ -f vic20/jiffy-serial.asm ]; then
                make -B TARGET=vic20 REGION="$region" SCREEN_MODE="$mode" \
                    JIFFYDOS=1 cart
                cp monster.bin \
                    "../bin/vic20/monster$tag-$suffix-fastload.bin"
            fi
        done
    done
fi
