#!/usr/bin/env bash

buck2 --version
echo "chromium $(chromium --version)"
curl --version | head -n 1
dbmate --version
dprint --version
echo $(easyrsa --version | head -n 4)
fd --version
gleam --version
ghc --version
git --version
nixfmt --version
echo "node $(node --version)"
echo "eslint $(eslint --version)"
overmind --version
python3 --version
ruff --version
rustc --version
sqlfluff --version
echo "sqlite3 v$(sqlite3 --version)"
ty --version
echo $(unzip -v | head -n 1)
echo "watchman $(watchman --version)"
