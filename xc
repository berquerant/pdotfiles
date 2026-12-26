#!/bin/bash

d=$(cd "$(dirname "$0")" || exit 1; pwd)
bin="${d}/tmp/xc"
ref=0.9.0

exist_matched_binary() {
    [ -x "$bin" ] && [ "$("$bin" -V | cut -d ' ' -f 3)" = "$ref" ]
}

download_binary() {
    set -ex
    local -r bin_dir="$(dirname "$bin")"
    mkdir -p "${bin_dir}"
    _xc_tmp_checksums="$(mktemp "${bin_dir}/checksums.XXXXXX")"
    _xc_tmp_bin="$(mktemp "${bin_dir}/xc.XXXXXX")"
    trap 'rm -f "${_xc_tmp_checksums:-}" "${_xc_tmp_bin:-}"' EXIT RETURN
    curl --proto '=https' --tlsv1.2 -fsSL -o "${_xc_tmp_checksums}" "https://github.com/joerdav/xc/releases/download/v${ref}/checksums.txt"
    local os="darwin"
    local arch="arm64"
    # https://docs.github.com/en/actions/writing-workflows/choosing-what-your-workflow-does/store-information-in-variables#default-environment-variables
    if [ -n "${CI:-}" ] ; then
        os="linux"
        arch="amd64"
    fi
    local -r artifact="xc_${ref}_${os}_${arch}"
    curl --proto '=https' --tlsv1.2 -fsSL -o "${_xc_tmp_bin}" "https://github.com/joerdav/xc/releases/download/v${ref}/${artifact}"
    local actual_sha
    if command -v sha256sum >/dev/null 2>&1; then
        actual_sha="$(sha256sum "${_xc_tmp_bin}" | cut -d ' ' -f 1)"
    else
        actual_sha="$(shasum -a 256 "${_xc_tmp_bin}" | cut -d ' ' -f 1)"
    fi
    grep -Fxq "${actual_sha}  ${artifact}" "${_xc_tmp_checksums}"
    chmod +x "${_xc_tmp_bin}"
    mv -f "${_xc_tmp_bin}" "$bin"
    mv -f "${_xc_tmp_checksums}" "${bin_dir}/checksums.txt"
    trap - EXIT RETURN
    set +ex
}

if ! exist_matched_binary ; then
    download_binary
fi

"$bin" "$@"
