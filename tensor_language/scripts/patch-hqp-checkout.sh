#!/usr/bin/env sh
# Run from the atpl25-pub repo root after cabal clones source-repository-package.
set -eu

printf '%s\n' 'module Main where' 'main :: IO ()' 'main = pure ()' > HQPlayground/exe/TestQFT.hs
touch HQPlayground/CHANGELOG.md HQPlayground/LICENSE

awk '
  /^library core$/ {
    print
    getline
    print
    print "    visibility: public"
    next
  }
  { print }
' HQPlayground/hqp.cabal > HQPlayground/hqp.cabal.tmp
mv HQPlayground/hqp.cabal.tmp HQPlayground/hqp.cabal
