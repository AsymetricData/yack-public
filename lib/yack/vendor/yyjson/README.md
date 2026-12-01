# yyjson (vendored)

Unmodified copy of [yyjson](https://github.com/ibireme/yyjson) 0.13.0:

- `yyjson.c`, `yyjson.h`: the official amalgamation (`src/yyjson.c`,
  `src/yyjson.h` upstream);
- `LICENSE`: upstream MIT license;
- `yack_json_ffi.c`: the only layer written for Yack.  It exposes
  opaque-pointer functions because yyjson accessors are `static inline` and
  their structs (`yyjson_obj_iter`, …) must not cross the boundary.

These files are compiled and linked only when the generated program
references a `yack_yyjson_*` symbol, so never for a program that does not
import `yack/json_fast`.  The compiler caches the object in
`$XDG_CACHE_HOME/yack` (or `$HOME/.cache/yack`) because `yyjson.c` takes
about four seconds under `clang -O2`.

Updating: replace `yyjson.c`/`yyjson.h`/`LICENSE` with the upstream files,
then bump `YACK_YYJSON_VERSION` in `src/driver_build.sml` (the cache key).
