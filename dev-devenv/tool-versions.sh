#!/usr/bin/env bash

if command -v bazel-remote >/dev/null 2>&1; then
  bazel_remote_store="$(basename "$(dirname "$(dirname "$(readlink -f "$(command -v bazel-remote)")")")")"
  echo "${bazel_remote_store#*-}"
fi
buck2 --version
if command -v chromium >/dev/null 2>&1; then
  echo "chromium $(chromium --version)"
fi
curl --version | head -n 1
dbmate --version
dprint --version
if command -v easyrsa >/dev/null 2>&1; then
  echo $(easyrsa --version | head -n 4)
fi
fd --version
gleam --version
ghc --version
git --version
nixfmt --version
echo "node $(node --version)"
echo "eslint $(eslint --version)"
if command -v overmind >/dev/null 2>&1; then
  overmind --version
fi
python3 --version
ruff --version
rustc --version
sqlfluff --version
echo "sqlite3 v$(sqlite3 --version)"
ty --version
echo $(unzip -v | head -n 1)
if command -v watchman >/dev/null 2>&1; then
  echo "watchman $(watchman --version)"
fi
