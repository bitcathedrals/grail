#! /usr/bin/env bash

GIT="emacs/dist/git"

for package in $(ls $GIT)
do
  (cd "$GIT/$package";
   branch=`git branch | grep -v -i -E '\*|detached'`;
   echo "$package is $branch"

   git switch $branch;
   git pull --ff-only;
  )
done
