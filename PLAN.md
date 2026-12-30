# fortstd delivery plan

fortstd starts from the general modules of
[fortsched](https://github.com/lazy-fortran/fortsched) (`fx_string`, `fx_json_*`, `fx_cli`,
`fx_mcp`, `fx_hash`, `fx_dag`, `fx_test`) and of tx's runtime `txrt`
(string views, the builder, UTF-8, arena with integer ids, symbol interning,
span-first diagnostics, status codes, described in tx's `doc/TX_RT.md`), taking the
better of each where both exist. They move here. fortsched keeps fo's build
infrastructure and depends on fortstd. Consumers drop their own copies when
they next change, without aliases or shims.

## D1: strings, bytes and errors

- [x] `string_t`, `string_list_t` and `builder_t`.
- [x] UTF-8 code-point iteration, validation, case folding, and search with
      case folding for fortedit's and fortoffice's find.
- [x] Byte buffers with little- and big-endian readers and writers for 8, 16,
      32 and 64 bit unsigned fields held in wider signed integers.
- [x] `status_t`.
- [x] Numbers as text and back, faster than the run-time library.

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

## D3: fortsched modules moved

- [x] JSON, command line, hashing, the string functions and the test framework
      moved from fortsched. MCP goes to its own package,
      [fortmcp](https://github.com/lazy-fortran/fortmcp); the DAG stays in fortsched
      as part of fo's build infrastructure (Chris, 2026-12-16).
- [x] fortsched and fo switch to fortstd in the same delivery (fortsched#110, fo's pin of
      it), fortoffice through fortmcp.
- [ ] tx's `txrt` once its parity work allows.

Acceptance: fo's focused tests pass with fortsched on fortstd, and fortsched no longer
contains these modules.

## D4: C interface helpers

- [x] Conversion between C strings and Fortran strings, integer handle tables
      that check every handle, last-error message per handle.

Acceptance: a C test program opens, uses and closes handles, and a stale or
foreign handle returns an error instead of crashing.

## D5: system interface

[SYSTEM.md](SYSTEM.md) describes it. Hosts are Linux, macOS and Windows, the browser reports what it lacks, FortOS follows by group:
files, folders, clock and random bytes with its step K3, programs, waiting and limits with K4, network with K5.

- [x] Types, status codes and abilities. Linux, macOS, Windows and browser: files, folders, clock, random bytes, search for programs.
      `fortstd_file.c` is deleted. On FortOS files and folders of its store and random bits of the processor.
- [x] Users of this part without own code for it: dat, fluff, fo (`fo_fs.c` deleted), fortcov, FortEdit, fortfem, FortFont, fortjam, FortOffice,
      fortplot, FortScan, FortShell, FortUI, fortweb, Forty, fortsched (cache and temporary folders) and tx.
- [x] Programs: start, stop, consumption, end with the caller, queue for waiting. Linux, macOS and Windows. On FortOS with queues of its
      kernel, without folder, environment and measured consumption. There a name without `/` is looked for in `/opt/fortos/bin`,
      then among the programs of the kernel. The browser reports `unsupported`.
- [x] Watching folders as a source of the queue. Linux, macOS and Windows.
- [x] Files mapped into memory, read and written from any variable, and loops in threads, for fortio.
- [x] Common memory of two programs. Linux and FortOS.
- [x] Programs with a root of their own on Linux, without network and other processes.
- [ ] Confinement to chosen files, limits through control groups. Examination of macOS and Windows.
- [x] Connections over TCP, alone and in the queue. Linux, macOS and Windows.
- [x] Terminal: single keys and size on Linux, macOS and Windows, programs in a new terminal.
- [x] Datagrams, also to a group of computers. Linux, macOS and Windows.
- [x] Names of local connections. Encryption is no part of the interface, `fortcrypt` will supply it.
- [ ] Check in the shared CI that no other repository declares system functions or adds C for them, with a list of
      present exceptions that only gets shorter.

Order of the users. Each one deletes its own C in the same change:

| Repository | C lines now | Replaced by |
|---|---|---|
| fortsched | none, done | |
| fortui | 2,153 | AppKit, choice of files, dark mode. All else is done |
| fo | none, done | |
| dat, Forty | none, direct calls | files, programs with access lists |
| fortweb, fortshell, fortterm, fortscan, fortoffice | none for the system, done | |
| fortjam | 884, done | audio, MIDI, signals and memory order stay in C |
| fortmcp | none, done | |

Acceptance: the same tests pass for each group on every system that its first user supports today, for fortsched and fo also Windows, before
this user changes. Among them: a started program with
descendants is stopped completely where the ability is reported, a file outside the access list cannot be read, an interrupted
write leaves the old or the new file. fortsched and fo then pass their own tests on Linux, macOS and Windows, and the time of an
empty `fo test` does not grow.

## Runtime library below fortstd

[fortrt](https://github.com/lazy-fortran/fortrt) contains what the language itself needs, for all compilers. fortstd
uses it and keeps everything beyond the language. A function exists in one of the two only.

- [x] `fortstd_number` passes on the module of fortrt under its old name, so no program changes.

Acceptance: fortstd contains no conversion of numbers, and its tests and users pass
unchanged.
