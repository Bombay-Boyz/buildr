#!/usr/bin/env bash
# Delegation wrapper to main comprehensive demo suite
SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
exec "$SCRIPT_DIR/../demo/run-demo.sh" "${@:---all}"
