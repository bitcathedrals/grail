#! /usr/bin/env bash

GIT="emacs/dist/git"

for package in $(ls $GIT)
do
  (cd "$GIT/$package";
      if git branch | grep -i -E '^\*.*HEAD' >/dev/null
      then
          branch=`git branch | grep -v -i -E '\*|detached'`;
          echo "${package}: switching to $branch"

          git switch $branch;
          git pull --ff-only;
      else
          echo "${package}: skipping."
      fi
  )
done
