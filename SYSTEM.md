# System interface

All programs of this organisation reach the operating system through one Fortran interface in fortstd. The same source then runs on Linux,
macOS, Windows, in the browser and later on FortOS. The module `fortstd_system` contains
files, folders, clock, random bytes and the search for programs on Linux, macOS, Windows and in the browser. `fortstd_program` starts programs and waits for them, their
pipes and changed folders on Linux, macOS and Windows, `fortstd_network` connects programs over TCP and `fortstd_terminal` draws on the terminal on the same three. The other groups are design. The order of work is step D5 of
[PLAN.md](PLAN.md).

```text
program, for example fo, dat, Forty
   |                         |
   | open, read, write       | everything else
   v                         v
Fortran compiler's       system interface (fortstd)
library                      |
   |        +--------+-------+---+----------+---------+
   v        v        v           v          v         v
system    Linux    macOS      Windows    browser    FortOS
```

Two neighbours have interfaces of their own: display and input in [FortUI](https://github.com/lazy-fortran/fortui), GPU in the compiler and in
[fortgfx](https://github.com/lazy-fortran/fortgfx).

## Rules

1. **Standard Fortran first.** A program that only reads and writes files by `open`, `read` and `write` does not need the interface. The names are absolute or come
   from the caller.
2. **No other way to the system.** Outside `src/system/` no repository declares a C function of the operating system or contains C source for it. The
   automatic check in each repository reports violations. Exceptions are FortUI, fortgfx and [fortrt](https://github.com/lazy-fortran/fortrt).
3. **Everything is passed on explicitly.** Our programs do not use a current directory. A started program receives its working folder, open files and environment
   from the record of the job and nothing else. Files are named relative to an open folder.
   FortOS needs this, and it also removes errors on Linux.
4. **One place to wait.** End of a program, new data, changed folder, elapsed time: all arrive in one queue. It reports
   completed operations, for example "these bytes have been read", as FortOS and Windows do. On Linux and macOS the implementation reads after the system has reported that data are ready.
5. **Abilities are asked for, not the name of the system.** `system_can(...)` answers, for example, whether access to files can be confined. A program has a simpler way
   or an error message if the answer is no. An operation that is missing returns `unsupported` and never pretends success.
6. **Every operation returns a status** with a code common to all systems and the original number for the message.

## Operations

About 40, chosen from the calls that fortsched, fo and fortweb make today.

| Group | Operations |
|---|---|
| system | name, abilities, processor, number of cores, memory, page size, user number, number and identity of a process |
| file | open, close, read at position, write at position, both also from and to the memory of any variable, map into memory for reading, make permanent, state, change size, set permissions and time, lock, ownership, read whole, replace whole, copy, also with common blocks, make a whole disk permanent at once (Linux) |
| folder | open, list, create, remove, remove with content, rename, publish without overwriting, read and create symbolic link, resolve a name, compare names as the system does, free space, temporary folder. Planned: hard link |
| program | find in `PATH`, start, stop with descendants, result with consumption, consumption while it runs, run to the end, become another program, own file, arguments and environment in UTF-8, notice a request to stop. Planned: access and limits |
| service | enter, remove, start, stop, state, read what was entered, and in the service: ready, end |
| threads | loop over independent items in several threads, number of threads that a loop is worth, work in the background, lock |
| waiting | open queue, add source (read, write, end of a program), remove source, wait with time limit, wake from another thread |
| watching | changes in a folder and everything below it, as a source of the queue |
| memory | common memory of two programs |
| network | connect, listen, accept, send, receive, finish sending, close. Many at once without waiting. Addresses of a name. Datagrams. In the queue: new connection, receive, send. A file name instead of a port for programs on one computer |
| time and chance | date, steady clock, random bytes |
| terminal | open for single keys, close, size, write, read. In the queue: keys, change of size. A program in a new terminal, its size |

Starting a program takes one record:

```fortran
type :: job_t
   character(len=:), allocatable :: program         ! a path, or a name that is searched in PATH
   type(string_list_t) :: arguments
   type(string_list_t), allocatable :: environment  ! NAME=value. The caller's, if not allocated
   type(folder_t) :: folder                         ! working folder. The caller's, if not open
   type(stream_t) :: input, output, error           ! nothing, the caller's, a file or a pipe
   logical :: terminal                              ! may use the caller's terminal, such as an editor
   logical :: leave_descendants                     ! what it started may outlive it
end type job_t
```

`program_run` starts a program, feeds and collects its streams and returns at its end or at a time limit. For a dialogue or several programs
a queue reports what happened:

```fortran
job%program = 'gfortran'
job%output%kind = STREAM_PIPE
call program_start(run, job, status)
call queue_open(queue, status)
call queue_read(queue, run%output, OUTPUT, status)     ! OUTPUT and COMPILER are numbers of the caller
call queue_program(queue, run, COMPILER, status)
call queue_wait(queue, event, status, limit)           ! event%kind, event%tag, event%text
call input_read(text, ended, status, limit)             ! bytes from this program's standard input
```

A program and its descendants end with `program_close` and with the caller, also if the caller crashes or is killed. Descendants also end with the program itself.
With `leave_descendants` the program outlives its caller and its descendants outlive it.
A descendant that moves to a session of its own and loses its parent, as a system service does, stays on Linux and macOS.

`program_hold` keeps a file and its lock for the caller until its programs have ended, also after a crash. The next owner of the lock finds none of them running.
On FortOS a start with `leave_descendants` fails without the right for it.

`program_replace` makes the caller another program with the same number, folder and streams, for example its own new version. Windows cannot do this.

`process_identity` tells whether a number noted earlier still means the same process, since systems reuse numbers. `system_catch_stop` turns the first polite request
to stop into a question that the program answers in its own time. The second one ends it.

`fortstd_network` has connections. Every operation that waits takes a limit in nanoseconds and returns `STD_ERR_BUSY` after it:

```fortran
call network_listen(listener, 0, status)               ! a free port, for this computer only
call network_connect(connection, 'localhost', listener%port, status, limit)
call network_send(connection, text, status, limit)
call network_receive(connection, text, status, limit)  ! empty: the other side has finished
```

Programs of one user on one computer need no port. A file is the name of the listener:

```fortran
call network_listen_local(listener, folder // '/editor', status)    ! STD_ERR_BUSY if another program listens there
call network_connect_local(connection, folder // '/editor', status) ! STD_ERR_NOT_FOUND if none does
call network_partner(connection, name, status)                      ! which program has connected. Linux and FortOS
```

A lock beside the name belongs to the listener. So of two programs that start at once one gets the name, and what a crashed program left is replaced.
On Windows the rights of the folder decide who may connect, elsewhere only the owner may.

Single messages need no connection. Each one arrives whole or not at all, and the receiver learns where to send an answer:

```fortran
call datagrams_open(port, status, address='0.0.0.0')
call datagrams_send(port, question, '224.0.0.251', 5353, status)
call datagrams_receive(port, answer, host, number, status, limit)
```

With `group='224.0.0.251'` the port also receives what is sent to this address of many computers, and shares its number with other programs.

The interface does not encrypt, as no system offers that in a common way. The planned library `fortcrypt` will supply TLS above these connections. Until
then programs fetch from `https` addresses with `curl`.

A server gives its listener and its connections to the queue, together with its programs:

```fortran
call queue_accept(queue, listener, NEW, status)        ! EVENT_CONNECTED with event%connection
call queue_read(queue, connection, tag, status)        ! EVENT_DATA, at the end EVENT_CLOSED
call queue_write(queue, connection, text, tag, status) ! EVENT_WRITTEN
```

On Windows a connection stays with the first queue it was given to.

The queue reads and writes by itself, which costs memory and time for each source. A server or crawler with thousands of connections uses `fortstd_ready`
instead: `epoll` on Linux, `kqueue` on macOS and the driver behind all sockets, AFD, on Windows. It tells which connections can be read or written, and these
operations return at once:

```fortran
call ready_open(ready, status)
call ready_add(ready, connection, tag, status, reads=.true., writes=.false.)   ! or a listener
call ready_wait(ready, events, n, status, limit)       ! events(k)%tag, %can_read, %can_write, %has_ended
call network_receive_now(connection, buffer, got, has_finished, status)
call network_send_now(connection, text, sent, status)
call ready_change(ready, connection, tag, status, reads=.true., writes=.true.)
call ready_remove(ready, connection)                   ! before it is closed
call ready_wake(ready)                                 ! from any thread
```

What was not read or written is told again by the next wait. `network_connect_begin` connects to an address in numbers without waiting, and `network_connect_end` tells
the outcome when the connection can be written. The systems search for a name only while the caller waits, so `fortstd_lookup` does it in several threads:

```fortran
call lookup_open(lookup, status, threads=16, ready=ready)
call lookup_ask(lookup, 'example.org', tag)
call lookup_next(lookup, answer, found)                ! answer%tag, %status, %addresses
```

`network_allow(count)` raises the number of connections that Linux and macOS allow a program.

`fortstd_terminal` is for programs that draw on the terminal in which they run. Every key arrives at once, as text or as an escape sequence, on Windows too:

```fortran
call terminal_open(terminal, status)                   ! STD_ERR_NOT_FOUND without one
call terminal_size(terminal, size, status)             ! size%columns, size%rows, pixels if known
call terminal_write(terminal, text, status)
call terminal_read(terminal, text, resized, status, limit)
call queue_read(queue, terminal, tag, status)          ! or EVENT_DATA and EVENT_RESIZED
call terminal_close(terminal, status)                  ! the former mode returns, also at the end of the program
```

`terminal_default_shell()` gives the program name for a new shell. On FortOS it gives `shell`. On Windows it reads `COMSPEC`, with `cmd.exe` as the fallback.
On other systems it reads `SHELL`, with `/bin/sh` as the fallback.

The other side is a program that shows terminals. It starts a program with `new_terminal`, which holds the size, reads the screen from `run%output` and
writes keys to `run%input`:

```fortran
job%new_terminal = terminal_size_t(columns=80, rows=24)
call program_start(run, job, status)
call program_resize(run, terminal_size_t(columns=100, rows=30), status)
```

`fortstd_parallel` runs a loop in threads that start with it and end with it:

```fortran
threads = parallel_threads(n, least)            ! at least `least` items for each, OMP_NUM_THREADS is respected
allocate (work(threads))
call parallel_do(step, n, threads, c_loc(state))   ! call step(item, thread, context) for item = 1, n
```

`step` is a module procedure, and thread t takes the items t, t + threads and so on. With `uneven=.true.` a thread takes the next item as soon as it is free, for items that take different times. `waiting=.true.` is for threads that mostly wait, for example for a network. Many loops may run at the same time, also one in another, and each has the threads that it wants. `parallel_threads` leaves out the cores that other loops use, except those that wait, and returns 1 in a parallel region of OpenMP. So libraries that call each other never use more threads than there are cores.
A build with the macro `FORTSTD_SERIAL` needs no threads of the system and runs every loop in its caller.

`background_start(background, work, context)` calls `work(context)` in a thread of its own, for a program that must answer its user meanwhile. `background_done` asks
whether it has returned, `background_wait` waits for it. Data that both use belong between `lock_take` and `lock_give`. With `bell_wait(bell, lock)` a thread
waits for a change of them, until another one has made it and calls `bell_ring(bell)`. `background_leave` lets the work go on unattended. Without threads the work is done before
`background_start` returns, unless the caller passes a `status`, which then says that nothing was done.

`fortstd_service` makes a program a service: a unit of systemd, an entry of launchd or a service of Windows. The system starts it with the computer or the user and
again after a failure:

```fortran
service%name = 'example'
call service%arguments%push('serve')                   ! the program is the caller, unless service%program says otherwise
call service_install(service, status)
call service_start(service, status)                    ! returns when it is ready
```

In the service, `service_begin(name, status)` comes first, `service_ready(text)` when it does its work, `service_end()` last, and in between
`system_stop_requested()` tells when to stop. Its start may take as long as it needs. Started by hand, the same program runs in its terminal.
Services of the whole computer (`service%for_computer`) need the rights of an administrator, and Windows has no others.

`fortstd_keeper` keeps a program running and replaces it by newer versions. The versions lie side by side in a folder, and a small file names the one in use. Only
this file is replaced, in one step, so a complete program can be started after a failure at any moment, on Windows too:

```fortran
keeper%folder = /var/lib/example/versions            ! of the versions and nothing else
call keeper%work%push(serve)                         ! arguments for the work
call keeper%check%push(update)                       ! and once an hour for a look at newer versions
call keep(keeper, status)                              ! until somebody stops the service
```

The version in use looks for a newer one, writes it into the folder and calls `versions_offer`. A new version is accepted if it keeps running and its own `check` ends
with 0 within five minutes. Otherwise the old one returns, and the new one is refused for good, unless the check of the old one fails too. The caller checks
signatures before it offers a version. The keeper itself is the program of the installation and is replaced only by a new installation.

With `keeper%until_done = .true.` a person opens and closes the program, for example a window. Its end is that of the keeper, and a new version waits, seen by `versions_next`, until the program ends with the code `KEEPER_AGAIN` or is opened the next time.

`follow = .false.` refuses a symbolic link in the last part of a name. The implementation compares the name with what was opened, so an exchange in between is noticed.
Files and folders created with rights for their owner only, such as 600, are closed to all others on Windows too, except the system and administrators.

Four rules hold on every system:

- **Reading ahead is limited.** The queue holds at most one block of 64 KiB for each pipe. A program that writes faster waits at its full pipe.
- **Removed means silent.** After `queue_remove` no event with that tag arrives, also none that was completed before.
- **Lost changes are reported.** If a system could not remember all changes, `EVENT_RESCAN` asks the caller to list the folder again.
- **Not given means the caller's.** A missing `access` or `limits` stands for the rights and the remaining budget of the caller, never for none and never for unlimited.
  A job with `access` and without `environment` is refused, since the environment often holds secrets. `folder` is where names start and gives no right.

`peak_memory` of the result is that of the largest process on Linux, macOS and Windows and that of the whole job on FortOS. After `program_usage` was asked while the
program ran, it adds up its processes. On Linux it is otherwise at least that of the caller.

`root` is the first part of confinement, on Linux only so far. The program sees this folder as `/` and is user 0 in it. It finds `/dev/null`, `zero`, `full`, `random` and
`urandom`, no other file, no other process and no network. All it started ends with it, and everything ends with the caller. `name` is what the program is told as its own
name, `root_folder` its working folder:

```fortran
job%program = 'bin/sum'
job%root = '/var/tmp/job-17'
job%root_folder = 'work'
```

`system_can(CAN_CONFINE)` tries it once, since a computer can forbid it. The kernel is shared, so this does not protect against a program that attacks the kernel.
The caller limits time, memory and output by asking `program_usage` and stopping the program.

Later confinement adds `access` (folder or file: read, write, execute), `limits` (memory, cores, network) and `must_confine` to the record. With `must_confine = .true.`
a start fails if the system cannot enforce them, otherwise the result lists every restriction that was not enforced.
The starter adds the files that the program needs to load.

FortOS enforces `access` and `limits` always. The other systems enforce what they can:

| Ability | Linux | macOS | Windows | browser | FortOS |
|---|---|---|---|---|---|
| files, clock, random | yes | yes | yes | in memory | yes |
| start programs | yes | yes | yes | no | yes |
| stop all descendants | process group and tree of processes. A descendant that leaves both is missed until control groups are used | process group and tree of processes | yes, job object | no | yes |
| wait for all sources at one place | `poll` | `poll` | completion port | events | queue |
| connections | yes | yes | yes | no | yes |
| terminal | yes | yes | from Windows 10 1809 | no | later |
| certificates of authorities (`system_authorities`) | in files | in files | yes | no | no |
| watch folders | `inotify` | file events | change notice | no | yes |
| confine files | Landlock: opening, changing, executing. Metadata stay readable | `sandbox-exec`, which Apple marks as deprecated, otherwise a virtual machine | to be examined | always | always |
| block the network | network namespace or system call filter | `sandbox-exec` | to be examined | no | always |
| limit memory and cores | control groups, if the user may use them | partly | job object | no | always |
| limit time | yes | yes | yes | no | always |
| branch a running program | no | no | no | no | from step K6 |

## macOS

macOS is a full host for development and daily use, on Apple's processors only. Three differences concern the implementation:

- **C library only.** macOS has no stable system calls, so its version declares functions of the C library with `bind(c)`. The Linux version does the same.
- **Variable argument lists.** Apple's ARM processors receive the further arguments of `open`, `fcntl` and `ioctl` in memory instead of registers. A plain
  Fortran declaration compiles, runs and passes a wrong value: a file requested with rights 600 was created with 440 (gfortran 16.2,
  macOS 26.6). With unused arguments in between that fill the eight argument registers, the rights are 600. That is six
  for `open`, as measured, likewise for `fcntl` and `ioctl`, and five for `openat`. Standard Fortran does not cover such calls. Where another function exists, it is used. The rest has a declaration
  of its own for macOS and a test of the result with every compiler. Linux keeps the plain declaration.
- **Records and constants** of the C library differ from Linux. Each system has its own declarations. The tests
  check the effect of every operation, for example size, time and permissions of a file just written. Later the C mode of ffc
  compares the declarations with the headers of the system.

For daily agents `sandbox-exec` suffices at first. [hackl](https://github.com/computor-org/hackl) uses it to block writing, reading of chosen folders and the network.
Untrusted programs run on macOS in a virtual machine with the hypervisor of the system, later with FortOS as its kernel.

## Implementation

```text
src/system/fortstd_system.F90      files, folders, clock
src/system/fortstd_program.F90     programs and waiting
src/system/fortstd_parallel.F90    loops in threads
src/system/fortstd_service.F90     programs that the system starts
src/system/fortstd_service_entries.f90  reads their entries
src/system/fortstd_keeper.f90      a program that is replaced while it runs, with fortstd_versions.f90
src/system/fortstd_network.F90     connections
src/system/fortstd_ready.F90       many connections in one thread
src/system/fortstd_lookup.f90      addresses of names in the background
src/system/fortstd_terminal.F90    terminal
src/system/fortstd_*_types.f90
src/system/<system>/*.F90          posix, windows and none, same procedure names
test/system/                       one set of tests for all
```

- gfortran defines no macro that names the system. The feature `platform` in `fpm.toml` defines `FORTSTD_LINUX`, `FORTSTD_MACOS` or `FORTSTD_WINDOWS`,
  and `FORTSTD_POSIX` for the first two. It names the building system, so cross-compilation has to pass the macro of the target,
  for the browser `FORTSTD_WEB` and `FORTSTD_POSIX`. Without a macro every operation returns `unsupported`.
- In the browser the files are those of Emscripten, in memory or stored by the page. Times have milliseconds, and a lock always succeeds, since the page is alone with its files.
- Names are UTF-8 on Windows too, also beyond 260 characters. The `open` statement of gfortran reaches only names in the code page of the system and up to 260 characters.
- Procedures that threads may call return text through an argument. gfortran keeps the length of a function result of deferred length in static memory
  ([GCC bug 113797](https://gcc.gnu.org/bugzilla/show_bug.cgi?id=113797)).
- No C source. Programs start through `posix_spawn` on Linux and macOS, tested from Fortran, and through `CreateProcessW` on Windows. `fork` is used for the guard and for `root` only, since few functions are safe after it.
- The guard ends the programs of a caller that is gone, on Linux and macOS. It is a copy of the caller that starts with the first program, waits at a pipe that only the
  caller holds open, and never reads or writes by Fortran, since another thread may have held a lock of the Fortran library. Between the start of a program and its entry in the list of the guard are a few microseconds without this protection.
- A program with `root` starts through two copies of the caller. The first one enters new namespaces for users, files, network, messages and processes, the second one is
  process 1 in them. Linux ends all others with process 1. A program started by process 1 instead of being it can still end itself with a signal.
- macOS gives a new terminal to a program only if the program itself opens it. So a copy of the caller opens it and becomes the program through `posix_spawn`
  with the flag for replacing the caller. `poll` of macOS does not know `/dev/tty`, so the terminal is opened by its own name.
- A signal that ends a program leaves its terminal in the mode for single keys. `system_catch_stop` helps against the usual one.
- The console of Windows translates keys to escape sequences itself. Its handle is no source for the completion port, so a thread of the system reports
  new keys. Before Windows 11 24H2 the output of a program in a new terminal has no end, only the program has.
- Restrictions by `access` are set up in the same way, by the copy that then becomes the requested program.
- Open files are not passed on: `POSIX_SPAWN_CLOEXEC_DEFAULT` on macOS, a list of handles on Windows. On Linux fortstd marks its own files, and a file that
  foreign C code opened without the mark is passed on until the starter closes it.
- The end of a program is a source for `poll` through `pidfd_open` on Linux and one `kqueue` for each program on macOS.
- Watching: `inotify` tells changes of single folders, so fortstd adds every folder below, and it asks the folder above for the end of the watched one.
  macOS calls a Fortran procedure on a thread of its own, which writes to a pipe. Its library is loaded while the program runs, since fpm cannot link it on macOS only.
- The systems cannot tell reliably whether a file is new or has other contents, so both are `EVENT_CHANGED`.
- Windows does not tell other attributes of folders. macOS repeats earlier changes of a file with each event,
  so other attributes of a file that is new or was just written are reported there without being asked for.
- Windows measures a program with its descendants through its job object. Wine does not, so consumption is 0 there.
- `get_command_argument` of gfortran gives the code page of the system on Windows. `program_arguments` gives UTF-8.
- The error number is read directly after each call, through `__errno_location` on Linux and `__error` on macOS.
- Windows uses named pipes, because others cannot be waited for in the completion port.
- With ffc on Linux and without a C library, fortrt supplies the C functions listed here under the same names.
- The present C in fortsched and fo contains many solved special cases for all three systems. Each moved operation takes its test along or gets one first.
- `fortstd_sha256.c` uses special instructions of the processor and stays until ffc offers them. The portable Fortran path is then the reference.
- A version number of the interface changes only when an operation changes its meaning.
