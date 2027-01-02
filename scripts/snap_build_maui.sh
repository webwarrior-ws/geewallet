#!/usr/bin/env bash
set -euxo pipefail

# GTK4 comes from the GNOME extension. Ship the .NET 10 runtime with
# the application instead of depending on the base's dotnet packages.
./configure.sh --maui-gtk
dotnet publish src/GWallet.Frontend.Maui/GWallet.Frontend.Maui.fsproj \
    --configuration Release --self-contained --output ./staging

rm ./snap/snapcraft.yaml
mv ./snap/local/snapcraft_maui.yaml ./snap/snapcraft.yaml

sudo snapcraft --destructive-mode
