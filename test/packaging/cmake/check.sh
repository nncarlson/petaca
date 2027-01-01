#!/usr/bin/env bash
# Run with paths to ParameterList and fYAJL source trees as arguments.
set -euo pipefail
options=(-DFETCHCONTENT_SOURCE_DIR_PARAMETER_LIST="$(realpath "$1")"
         -DFETCHCONTENT_SOURCE_DIR_FYAJL="$(realpath "$2")")
cd "$(dirname "$0")"
work=$(mktemp -d)
echo "Consumer test builds in $work"

for shared in ON OFF; do
  base=$work/$shared
  for mode in default parser install; do
    build=$base/$mode
    extra=()
    case $mode in
      parser) extra=(-DPARSER_FIRST=ON) ;;
      install) extra=(-DPETACA_ENABLE_INSTALL=ON) ;;
    esac
    cmake -S . -B "$build" -DEMBED=ON -DBUILD_TESTING=ON \
      -DBUILD_SHARED_LIBS=$shared "${options[@]}" "${extra[@]}"
    cmake --build "$build" --parallel
    "$build/consumer"
    ctest --test-dir "$build" -N | grep 'Total Tests: 0$'
    cmake --install "$build" --prefix "$base/prefix"
    if [[ $mode != install ]]; then
      test ! -s "$build/install_manifest.txt"
    fi
  done

  for location in prefix moved; do
    prefix=$base/$location
    build=$base/app-$location
    cmake -S . -B "$build" -DCMAKE_PREFIX_PATH="$prefix"
    cmake --build "$build" --parallel
    cmake --install "$build" --prefix "$prefix"
    "$prefix/bin/consumer"
    if [[ $location == prefix ]]; then
      mv "$prefix" "$base/moved"
      "$base/moved/bin/consumer"
    fi
  done
done
