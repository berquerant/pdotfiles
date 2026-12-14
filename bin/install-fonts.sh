#!/bin/bash

set -e

cd "$PJTMP"
version="v3.000"
rm -rf fonts_ttf.zip fonts
curl --proto '=https' --tlsv1.2 -fsSLO "https://github.com/googlefonts/Inconsolata/releases/download/${version}/fonts_ttf.zip"
unzip fonts_ttf.zip
# shellcheck disable=SC2034
fontfile="fonts/ttf/Inconsolata-Regular.ttf"
sudo cp fonts/ttf/Inconsolata-Regular.ttf /Library/Fonts
