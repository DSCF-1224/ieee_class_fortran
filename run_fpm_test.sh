#!/bin/sh -e
# Builds and runs the tests.
# Generate the sources first, e.g. `./generate_sources.sh -DWITH_REAL128`.

cd "$(dirname "$0")"

fpm test --flag "-Wall -Wextra -Werror -pedantic -std=f2008 -ffree-line-length-none"
