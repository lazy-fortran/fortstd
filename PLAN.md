# fortstd delivery plan

fortstd starts from the general modules of
[fx](https://github.com/lazy-fortran/fx) (`fx_string`, `fx_json_*`, `fx_cli`,
`fx_mcp`, `fx_hash`, `fx_dag`, `fx_test`) and of tx's runtime `txrt`
(string views, the builder, UTF-8, arena with integer ids, symbol interning,
span-first diagnostics, status codes, described in tx's `doc/TX_RT.md`), taking the
better of each where both exist. They move here. fx keeps fo's build
infrastructure and depends on fortstd. Consumers drop their own copies when
they next change, without aliases or shims.

## D1: strings, bytes and errors

- [x] `string_t`, `string_list_t` and `builder_t`.
- [x] UTF-8 code-point iteration, validation, case folding, and search with
      case folding for fortedit's and fortoffice's find.
- [x] Byte buffers with little- and big-endian readers and writers for 8, 16,
      32 and 64 bit unsigned fields held in wider signed integers.
- [x] `status_t`.

Acceptance: the time to build a string from pieces grows linearly with its
length, and UTF-8 decoding accepts exactly the well-formed sequences of
Unicode table 3-7, checked over all one- to four-byte sequences.

## D2: containers

Depends on fortplate P1.

- [x] Vector templates instantiated for `int8`, `int32`, `int64`, `real64`.
- [x] Hash maps from bytes and from `int64` to `int64`.
- [x] Sort by key returning a permutation, stable.

Acceptance: the generated modules compile under gfortran 16 and LFortran, and
randomized tests agree with a sorted-array reference. Open: LFortran resolves a
type-bound procedure of one instantiation against another module's specific
of the same name, so `test_fortstd` compiles only under gfortran (reproducer:
two modules each binding `push => vector_push` with different argument types).

## D3: fx modules moved

- [x] JSON, command line, hashing, the string functions and the test framework
      moved from fx. MCP goes to its own package,
      [fortmcp](https://github.com/lazy-fortran/fortmcp); the DAG stays in fx
      as part of fo's build infrastructure (Chris, 2026-12-16).
- [x] fx and fo switch to fortstd in the same delivery (fx#110, fo's pin of
      it), fortoffice through fortmcp.
- [ ] tx's `txrt` once its parity work allows.

Acceptance: fo's focused tests pass with fx on fortstd, and fx no longer
contains these modules.

## D4: C interface helpers

- [ ] Conversion between C strings and Fortran strings, integer handle tables
      that check every handle, last-error message per handle.

Acceptance: a C test program opens, uses and closes handles, and a stale or
foreign handle returns an error instead of crashing.
