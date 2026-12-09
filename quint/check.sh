#!/usr/bin/env bash
# Graph.hs の Quint 仕様をシミュレータで検査する。
# quint が PATH に無ければ、固定した nixpkgs の quint を nix shell で使う。
#
#   ./quint/check.sh                 # 全仕様
#   ./quint/check.sh bfs             # 1 つだけ
#   SAMPLES=100000 ./quint/check.sh  # サンプル数を増やす
set -euo pipefail

cd "$(dirname "$0")"

NIXPKGS_REV=c555305170f8bdcc9d420912c04cdf3d6d61d08c
SAMPLES=${SAMPLES:-20000}
STEPS=${STEPS:-20}

if command -v quint >/dev/null 2>&1; then
  QUINT=(quint)
else
  QUINT=(nix shell "github:NixOS/nixpkgs/${NIXPKGS_REV}#quint" -c quint)
fi

specs=("$@")
[ ${#specs[@]} -eq 0 ] && specs=(bfs dfs dijkstra)

status=0
for s in "${specs[@]}"; do
  echo "== ${s}.qnt"
  "${QUINT[@]}" typecheck "${s}.qnt"
  if out=$("${QUINT[@]}" run "${s}.qnt" --invariant=inv \
      --max-samples="${SAMPLES}" --max-steps="${STEPS}" 2>&1); then
    echo "${out}" | grep -E '^\[ok\]'
  else
    # 違反時は反例のトレースをそのまま表示する
    echo "${out}"
    status=1
  fi
done
exit $status
