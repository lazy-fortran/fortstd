# fortstd

The base library of the lazy-fortran packages: strings, byte buffers,
containers, errors, JSON, XML, command lines, hashing, C interface helpers and a
test framework, in standard Fortran with no dependency but [fortrt](https://github.com/lazy-fortran/fortrt) (one small C file
gives SHA-256 its hardware instructions). It builds with
gfortran and LFortran, so the same code runs natively and in WebAssembly.

| Area | Contents |
|---|---|
| Strings | `string_t` with `=`, `//`, comparisons and output, mixed with text, numbers and logical values: `s = 'x = '//x//', '//name`. `str(x, 3)` gives three decimals. `string_list_t` with `split`, `join`, `sort` and `has`, `builder_t` that grows geometrically. UTF-8: iteration, validation, capitals, small letters and search without regard to case for Latin, Greek and Cyrillic |
| Numbers | `fortstd_number`: the fewest digits that read back as the same real, given decimals, integers, and reading, all correctly rounded and without the input and output of the run-time library |
| Bytes | Growable `int8` buffers, readers and writers with explicit endianness for unsigned fields |
| Containers | Vectors, hash maps from bytes or `int64` to `int64` index, sort by key returning a permutation |
| Errors | `status_t` with a code and a message, mapped one to one to C status codes and JSON errors |
| Interfaces | Command-line parsing, JSON reader and writer, C string conversion and integer handle tables |
| XML | Documents kept as their bytes with a node tree of byte spans and namespaces, so reading changes nothing and a patch replaces exactly its bytes (Office Open XML, OpenDocument) |
| Hashing | SHA-256 (with CPU instructions where present), FNV-1a and xxHash64 of strings, bytes, files and streams |
| Tests | A minimal test framework |
| System | `fortstd_system`: files, also mapped into memory, folders, links, locks, clock, random bytes and search for programs on Linux, macOS, Windows and in the browser, without C. `fortstd_program`: start and stop of programs, pipes, changed folders and one queue for waiting on Linux, macOS and Windows. `fortstd_service`: programs that the system starts and watches. `fortstd_keeper`: a program that is replaced by newer versions of itself. `fortstd_parallel`: loops in threads. `fortstd_network`: connections over TCP, `fortstd_ready`: thousands of them in one thread, `fortstd_lookup`: addresses of names in the background. `fortstd_terminal`: single keys and size of the terminal ([SYSTEM.md](SYSTEM.md)) |

Containers are written as Fortran 2028 templates under `template/` and expanded
by [fortplate](https://github.com/lazy-fortran/fortplate) into committed
Fortran 2018 under `src/gen/`. Objects live in plain allocatable arrays, and
maps store indices into them, so a few instantiations serve every package.

Rules that every module follows: no `class(*)` containers, no parameterized
derived types, no finalizers (memory goes with allocatable components),
callbacks are module procedures with a context argument (no internal
procedures, so no trampolines), and a Fortran 2023 feature enters only after
gfortran and LFortran both compile a probe of it in CI.

Status: D1 and D2 (strings, builder, UTF-8 with case folding and search,
bytes, status, vectors, hash maps, stable sort) are done. The library builds
with gfortran and LFortran. [PLAN.md](PLAN.md) gives the delivery order.

Packages use it through fpm or CMake (`fortstd::fortstd`, with `find_package` or
`FetchContent`).

Regenerate `src/gen` after a template change with
`fortplate expand src/gen template/*.f90t`. `test_fortstd` fails while
`src/gen` is out of date.

fortstd is MIT licensed ([LICENSE](LICENSE)).
