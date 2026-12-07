#!/usr/bin/env bash
# Build and run goldie through the flake (nix run), passing all args through
nix run "$(dirname "$(realpath "$0")")#" -- "$@"
