#!/bin/sh
set -eu

root=$(cd "$(dirname "$0")/.." && pwd)
out=${1:-"$root/yack"}
case "$out" in /*) ;; *) out="$PWD/$out" ;; esac

command -v polyc >/dev/null || { echo "poly_build: polyc not found" >&2; exit 1; }

stage=$(mktemp -d "${TMPDIR:-/tmp}/yack-poly.XXXXXX")
trap 'rm -rf "$stage"' EXIT INT TERM

cd "$root"
make -s src/build_info.sml src/error_docs.sml

python3 - "$stage" "$root/tools/poly_prelude.sml" <<'EOF'
import os, sys
stage, prelude = sys.argv[1], sys.argv[2]
files = [l.strip() for l in open("yack.mlb") if l.startswith("src/")]
loader = ['use "%s";' % prelude]
for f in files:
    data = bytearray()
    for c in open(f, "rb").read():
        data += b"\\%03d" % c if c >= 128 else bytes([c])
    if f == "src/main.sml":
        data = data.replace(b"\nval main =", b"\nval _ =")
        data = b"fun main () = let\n" + bytes(data) + b"\nin () end;\n"
    dest = os.path.join(stage, f)
    os.makedirs(os.path.dirname(dest), exist_ok=True)
    open(dest, "wb").write(data)
    loader.append('use "%s";' % dest)
open(os.path.join(stage, "yack_poly.sml"), "w").write("\n".join(loader) + "\n")
EOF

mkdir -p "$stage/bin"
for cxx in g++ clang++; do
  if command -v "$cxx" >/dev/null; then
    ln -s "$(command -v "$cxx")" "$stage/bin/g++-11"; break
  fi
done

if ! PATH="$stage/bin:$PATH" polyc -o "$out.tmp" "$stage/yack_poly.sml" \
       >"$stage/build.log" 2>&1; then
  grep -E "error|Exception" "$stage/build.log" >&2 || cat "$stage/build.log" >&2
  rm -f "$out.tmp"
  exit 1
fi
mv "$out.tmp" "$out.poly"
cat >"$out" <<WRAPPER
#!/bin/sh
i=0
for arg; do export "YACK_POLY_ARG_\$i=\$arg"; i=\$((i + 1)); done
export YACK_POLY_ARGC=\$i
exec "$out.poly"
WRAPPER
chmod +x "$out"
touch -d @0 "$out"
echo "poly_build: $out"
