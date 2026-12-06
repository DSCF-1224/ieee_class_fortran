#!/bin/sh -e
# Builds and runs the tests.
# Generate the sources first, e.g. `./generate_sources.sh -DWITH_REAL128`.

cd "$(dirname "$0")"

fpm test --profile debug
fpm test --profile debug --flag "-Wall -Wextra -Wconversion-extra -Werror -pedantic -std=f2008 -fcheck=all"
fpm test --profile debug --flag "-Wall -Wextra -Wconversion-extra -Werror -pedantic -std=f2018 -fcheck=all"

fpm test --profile release
fpm test --profile release --flag "-Wall -Wextra -Wconversion-extra -Werror -pedantic -std=f2008"
fpm test --profile release --flag "-Wall -Wextra -Wconversion-extra -Werror -pedantic -std=f2018"
