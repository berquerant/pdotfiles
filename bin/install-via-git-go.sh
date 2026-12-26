#!/bin/bash

set -xe

readonly goos="darwin"
readonly goarch="arm64"
readonly location="/usr/local/bin/install-via-git"
readonly ref="0.20.0"
readonly artifact="install-via-git_${ref}_${goos}_${goarch}"
readonly base_url="https://github.com/berquerant/install-via-git-go/releases/download/v${ref}"
readonly url="${base_url}/${artifact}"
readonly checksums_url="${base_url}/checksums.txt"

if [[ -x "$location" && "$("$location" version | grep Version)" == "Version: v${ref}" ]]; then
  exit
fi

tmp="$(mktemp "${location}.XXXXXX")"
tmp_checksums="$(mktemp "${location}.checksums.XXXXXX")"
trap 'rm -f "${tmp}" "${tmp_checksums}"' EXIT
curl --proto '=https' --tlsv1.2 -fsSL -o "${tmp_checksums}" "$checksums_url"
curl --proto '=https' --tlsv1.2 -fsSL -o "${tmp}" "$url"
if command -v sha256sum >/dev/null 2>&1; then
  actual_sha="$(sha256sum "${tmp}" | cut -d ' ' -f 1)"
else
  actual_sha="$(shasum -a 256 "${tmp}" | cut -d ' ' -f 1)"
fi
grep -Fxq "${actual_sha}  ${artifact}" "${tmp_checksums}"
chmod +x "${tmp}"
mv -f "${tmp}" "$location"
