#!/usr/bin/env bash
# Feeds the 25-line input.txt to the built word-count exe ($1 from e2e run.sh) on stdin.
cd "$(dirname "$0")" && "$1" < input.txt
