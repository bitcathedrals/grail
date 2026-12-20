#! /usr/bin/env bash

USER_DIR=$HOME/Library/Fonts/

find . -type f -name '*.ttf' -exec cp {} $USER_DIR \;



