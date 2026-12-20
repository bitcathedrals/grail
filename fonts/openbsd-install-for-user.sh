#! /usr/bin/env bash
USER_DIR=$HOME/.local/share/fonts

test -d $USER_DIR || mkdir -p $USER_DIR
cp **/*.ttf $USER_DIR

fc-cache -fv

