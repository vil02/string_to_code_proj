#!/usr/bin/env bash

set -euo pipefail

apt-get install -y --no-install-recommends curl luarocks unzip
luarocks install luacheck

stylua_version="2.7.0"
readonly stylua_version
arch=$(uname -m)
readonly arch
case "${arch}" in
    x86_64)
        stylua_sha256="0614b17b21f02f8ac6f39723c5a2f1920c3421ecefa4e5a79e0e7a871d821849"
        ;;
    aarch64)
        stylua_sha256="c5e4b625c4b2c64ba12b43e3ad762c379c8d61610e144500c29a35547eb83c32"
        ;;
    *)
        printf 'Unsupported StyLua architecture: %s\n' "${arch}" >&2
        exit 1
        ;;
esac
readonly stylua_sha256

tmp_dir=$(mktemp -d)
readonly tmp_dir
trap 'rm -rf -- "${tmp_dir}"' EXIT

curl --fail --silent --show-error --location \
    "https://github.com/JohnnyMorganz/StyLua/releases/download/v${stylua_version}/stylua-linux-${arch}.zip" \
    --output "${tmp_dir}/stylua.zip"
printf '%s  %s\n' "${stylua_sha256}" "${tmp_dir}/stylua.zip" | sha256sum --check -
unzip -q "${tmp_dir}/stylua.zip" -d "${tmp_dir}"
install -m 0755 "${tmp_dir}/stylua" /usr/local/bin/stylua
