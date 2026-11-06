#!/bin/bash
# wfocus.exe をビルドして ~/dot.files/bin に置く。
# Windowsに最初から入っている .NET Framework のC#コンパイラを使うので、何もインストールしなくてよい。
set -euo pipefail

here=$(cd "$(dirname "$0")" && pwd)
csc=/mnt/c/Windows/Microsoft.NET/Framework64/v4.0.30319/csc.exe

"$csc" /nologo /target:exe /optimize+ \
  /out:"$(wslpath -w "$here/../bin/wfocus.exe")" \
  "$(wslpath -w "$here/wfocus.cs")"
# WSLのファイルシステムに置いた.exeは、実行ビットが無いとWSLから起動できない
chmod +x "$here/../bin/wfocus.exe"
