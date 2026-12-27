#!/bin/sh

set -eu

if [ "$#" -ne 1 ]; then
  echo "Usage: $0 <OpenSSL prefix>" >&2
  exit 2
fi

root_dir="$(cd -P -- "$(dirname "$0")/../../.." && pwd)"
openssl_prefix="$(CDPATH='' cd -L -- "$1" && pwd -L)"
build_dir="$(mktemp -d "${TMPDIR:-/tmp}/transgui-openssl-loader.XXXXXX")"

cleanup() {
  rm -rf "$build_dir"
}
trap cleanup EXIT
trap 'exit 1' HUP INT TERM

mkdir -p "$build_dir/units"
mkdir -p "$build_dir/override/lib"
for lib in libcrypto.3.dylib libssl.3.dylib; do
  if [ ! -f "$openssl_prefix/lib/$lib" ]; then
    echo "Missing OpenSSL library: $openssl_prefix/lib/$lib" >&2
    exit 1
  fi
  ln -s "$openssl_prefix/lib/$lib" "$build_dir/override/lib/$lib"
done
fpc -B \
  -Fu"$root_dir/synapse/source/lib" \
  -FE"$build_dir" \
  -FU"$build_dir/units" \
  "$root_dir/setup/macosx/tests/openssl_loader_probe.pas"
"$build_dir/openssl_loader_probe" "$openssl_prefix"
"$build_dir/openssl_loader_probe" "$build_dir/override" override
"$build_dir/openssl_loader_probe" "$build_dir/override" invalid-override

# The real files are valid aliases for the symlinks, but not for a missing file.
DYLD_LIBRARY_PATH="$openssl_prefix/lib" "$build_dir/openssl_loader_probe" "$build_dir/override" override
DYLD_LIBRARY_PATH="$openssl_prefix/lib" "$build_dir/openssl_loader_probe" "$build_dir/override" invalid-override

# Redirect just one member of the pair to a distinct copy with the same name.
for lib in libcrypto.3.dylib libssl.3.dylib; do
  mkdir "$build_dir/$lib"
  cp -L "$openssl_prefix/lib/$lib" "$build_dir/$lib/"
  DYLD_LIBRARY_PATH="$build_dir/$lib" "$build_dir/openssl_loader_probe" "$build_dir/override" redirected-override
done
