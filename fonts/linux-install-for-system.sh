#! /usr/bin/env bash

SYS_DIR=/usr/share/fonts/truetype/

doas find . -type f -name '*.ttf' -exec cp {} $SYS_DIR \;

doas fc-cache -f -v

