#! /usr/bin/env bash
USER_DIR=$HOME/.local/share/fonts

test -d $USER_DIR || mkdir -p $USER_DIR

find . -type f -name '*.ttf' -exec cp {} $USER_DIR \;

fc-cache -fv

