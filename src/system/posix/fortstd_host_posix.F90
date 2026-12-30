module fortstd_host_posix
#ifndef FORTSTD_WINDOWS
#ifdef FORTSTD_POSIX
    !! Files, folders, clock and random bytes on Linux, on macOS and in the
    !! browser through their C library, which in the browser is Emscripten's. Each function returns 0 or the error number of the system.
    use iso_c_binding
    use iso_fortran_env, only: int64
    use fortstd_status
    use fortstd_string, only: string_list_t
    use fortstd_system_types
    implicit none
    private

    public :: host_open, host_close, host_read, host_read_at_hand, host_write, host_map, host_unmap, host_sync, host_resize, &
        host_free_part, host_lock, &
        host_unlock, host_info, host_handle_info, host_set_permissions, host_set_modified, &
        host_open_folder, host_create_folder, host_list, host_remove, host_rename, &
        host_link, host_read_link, host_free_space, host_time, host_sleep, host_random, &
        host_process_id, host_cores, host_page_size, host_memory, host_can, &
        host_memory_free, host_own_program, host_variable, host_error_code, &
        host_error_text, host_temporary_folder, host_resolve, host_user_id, host_is_terminal, &
        host_is_program, host_parent_id, host_process_identity, host_processor, host_catch_stop, &
        host_stop_requested, host_share, host_is_own, host_handle_is_own, host_open_own, last_error, &
        host_set_handle_permissions, host_sync_disk, host_locks_shared, host_name_key

    ! set by the procedure that the system calls when this program shall stop
    integer(c_int), volatile, save :: stop_asked = 0

#ifdef FORTSTD_WEB
    ! The addresses have 32 bits, whatever processor the compiler runs on.
    integer, parameter :: size_kind = c_int32_t, long_kind = c_int32_t
    integer(c_int), parameter :: EINTR = 27, EEXIST = 20, EINVAL = 28, EIO = 29, ENOENT = 44, &
        ENOTDIR = 54, EPERM = 63, EACCES = 2, EROFS = 69, EBUSY = 10, ETXTBSY = 74, ENOTEMPTY = 55
#else
    integer, parameter :: size_kind = c_size_t, long_kind = c_long
    integer(c_int), parameter :: EINTR = 4, EEXIST = 17, EINVAL = 22, EIO = 5, ENOENT = 2, &
        ENOTDIR = 20, EPERM = 1, EACCES = 13, EROFS = 30, EBUSY = 16, ETXTBSY = 26
#endif
    integer(c_int), parameter :: SIGTERM = 15
    integer(c_int), parameter :: LOCK_SH = 1, LOCK_EX = 2, LOCK_NB = 4, LOCK_UN = 8
    integer, parameter :: S_IFMT = int(o'170000'), S_IFDIR = int(o'040000'), &
        S_IFREG = int(o'100000'), S_IFLNK = int(o'120000')
    integer(c_int), parameter :: DT_UNKNOWN = 0, DT_DIR = 4, DT_REG = 8, DT_LNK = 10
    integer(int64), parameter :: LARGEST_TRANSFER = 1073741824_int64   ! macOS refuses 2**31
    integer(int64), parameter :: SECOND = 1000000000_int64

#ifdef FORTSTD_LINUX
    integer(c_int), parameter :: O_CREAT = int(o'100'), O_EXCL = int(o'200'), &
        O_TRUNC = int(o'1000'), O_CLOEXEC = int(o'2000000')
    integer(c_int), parameter :: AT_FDCWD = -100, AT_REMOVEDIR = 512, AT_NOFOLLOW = 256, &
        AT_EMPTY_PATH = 4096
    integer(c_int), parameter :: RENAME_KEEP = 1
    integer(c_int), parameter :: CLOCK_STEADY = 1
    integer(c_int), parameter :: SC_PAGE = 30, SC_CORES = 84, SC_PAGES = 85
    integer(c_int), parameter :: EAGAIN = 11, ENOSYS = 38, ENOTSUP = 95, &
        ENAMETOOLONG = 36, ENOTEMPTY = 39
    integer, parameter :: NAME_LENGTH_AT = 16, TYPE_AT = 18, NAME_AT = 19
    integer(c_int), parameter :: STATX_BASIC = int(z'7FF')
    integer(c_int), parameter :: RWF_NOWAIT = 8

    type, bind(C) :: piece_t
        type(c_ptr) :: bytes
        integer(c_size_t) :: n
    end type piece_t

    type, bind(C) :: statx_time_t
        integer(c_int64_t) :: sec
        integer(c_int32_t) :: nsec, pad
    end type statx_time_t

    type, bind(C) :: stat_t
        ! struct statx, the same on every processor, unlike struct stat
        integer(c_int32_t) :: mask, blksize
        integer(c_int64_t) :: attributes
        integer(c_int32_t) :: nlink, uid, gid
        integer(c_int16_t) :: mode, pad
        integer(c_int64_t) :: ino, size, blocks, attributes_mask
        type(statx_time_t) :: atime, btime, ctime, mtime
        integer(c_int32_t) :: rdev_major, rdev_minor, dev_major, dev_minor
        integer(c_int64_t) :: spare(14)
    end type stat_t
#endif

#ifdef FORTSTD_MACOS
    integer(c_int), parameter :: O_CREAT = int(z'200'), O_EXCL = int(z'800'), &
        O_TRUNC = int(z'400'), O_CLOEXEC = int(z'1000000')
    integer(c_int), parameter :: AT_FDCWD = -2, AT_REMOVEDIR = 128, AT_NOFOLLOW = 32
    integer(c_int), parameter :: RENAME_KEEP = 4
    integer(c_int), parameter :: CLOCK_STEADY = 6
    integer(c_int), parameter :: SC_PAGE = 29, SC_CORES = 58, SC_PAGES = 200
    integer(c_int), parameter :: EAGAIN = 35, ENOSYS = 78, ENOTSUP = 45, &
        ENAMETOOLONG = 63, ENOTEMPTY = 66
    integer, parameter :: TYPE_AT = 20, NAME_AT = 21

    type, bind(C) :: stat_t
        integer(c_int32_t) :: dev
        integer(c_int16_t) :: mode, nlink
        integer(c_int64_t) :: ino
        integer(c_int32_t) :: uid, gid, rdev, pad
        integer(c_int64_t) :: atime, atime_ns, mtime, mtime_ns, ctime, ctime_ns, btime, btime_ns
        integer(c_int64_t) :: size, blocks
        integer(c_int32_t) :: blksize, flags, gen, spare
        integer(c_int64_t) :: spares(2)
    end type stat_t
#endif

    type, bind(C) :: timespec_t
        integer(c_int64_t) :: sec
        integer(long_kind) :: nsec
    end type timespec_t

#ifdef FORTSTD_WEB
    integer(c_int), parameter :: O_CREAT = int(o'100'), O_EXCL = int(o'200'), &
        O_TRUNC = int(o'1000'), O_CLOEXEC = int(o'2000000'), O_DIRECTORY = int(o'200000')
    integer(c_int), parameter :: AT_FDCWD = -100, AT_REMOVEDIR = 512, AT_NOFOLLOW = 256
    integer(c_int), parameter :: CLOCK_STEADY = 1
    integer(c_int), parameter :: SC_PAGE = 30, SC_CORES = 84, SC_PAGES = 85
    integer(c_int), parameter :: EAGAIN = 6, ENOSYS = 52, ENOTSUP = 138, &
        ENAMETOOLONG = 37
    integer, parameter :: TYPE_AT = 18, NAME_AT = 19

    type, bind(C) :: stat_t
        integer(c_int32_t) :: dev, mode, nlink, uid, gid, rdev
        integer(c_int64_t) :: size
        integer(c_int32_t) :: blksize, blocks
        type(timespec_t) :: atime, mtime, ctime
        integer(c_int64_t) :: ino
    end type stat_t
#endif

    interface
#ifndef FORTSTD_MACOS
        function c_errno() bind(C, name='__errno_location') result(p)
            import :: c_ptr
            type(c_ptr) :: p
        end function c_errno
#endif

#ifdef FORTSTD_LINUX
        function c_openat(at, path, flags, mode) bind(C, name='openat') result(fd)
            import :: c_int, c_char
            integer(c_int), value :: at, flags, mode
            character(kind=c_char), intent(in) :: path(*)
            integer(c_int) :: fd
        end function c_openat

        function c_statx(at, path, flags, mask, st) bind(C, name='statx') result(rc)
            import :: c_int, c_char, stat_t
            integer(c_int), value :: at, flags, mask
            character(kind=c_char), intent(in) :: path(*)
            type(stat_t), intent(out) :: st
            integer(c_int) :: rc
        end function c_statx
#endif

#ifdef FORTSTD_MACOS
        function c_errno() bind(C, name='__error') result(p)
            import :: c_ptr
            type(c_ptr) :: p
        end function c_errno

        ! The mode is a variable argument. Apple's ARM processors take those
        ! from memory, so unused arguments fill the remaining registers.
        function c_openat(at, path, flags, r4, r5, r6, r7, r8, mode) bind(C, name='openat') &
                result(fd)
            import :: c_int, c_char, c_long
            integer(c_int), value :: at, flags
            character(kind=c_char), intent(in) :: path(*)
            integer(c_long), value :: r4, r5, r6, r7, r8, mode
            integer(c_int) :: fd
        end function c_openat
#endif

#ifdef FORTSTD_WEB
        ! The mode is a variable argument, which WebAssembly passes in memory.
        function c_openat(at, path, flags, mode) bind(C, name='openat') result(fd)
            import :: c_int, c_char
            integer(c_int), value :: at, flags
            character(kind=c_char), intent(in) :: path(*)
            integer(c_int), intent(in) :: mode
            integer(c_int) :: fd
        end function c_openat
#endif

#ifndef FORTSTD_LINUX
        function c_fstatat(at, path, st, flags) bind(C, name='fstatat') result(rc)
            import :: c_int, c_char, stat_t
            integer(c_int), value :: at, flags
            character(kind=c_char), intent(in) :: path(*)
            type(stat_t), intent(out) :: st
            integer(c_int) :: rc
        end function c_fstatat

        function c_fstat(fd, st) bind(C, name='fstat') result(rc)
            import :: c_int, stat_t
            integer(c_int), value :: fd
            type(stat_t), intent(out) :: st
            integer(c_int) :: rc
        end function c_fstat
#endif

        function c_close(fd) bind(C, name='close') result(rc)
            import :: c_int
            integer(c_int), value :: fd
            integer(c_int) :: rc
        end function c_close

        function c_pread(fd, buffer, n, offset) bind(C, name='pread') result(got)
            import :: c_int, c_char, c_int64_t, size_kind
            integer(c_int), value :: fd
            character(kind=c_char), intent(inout) :: buffer(*)
            integer(size_kind), value :: n
            integer(c_int64_t), value :: offset
            integer(size_kind) :: got
        end function c_pread

#ifdef FORTSTD_LINUX
        function c_preadv2(fd, pieces, count, offset, flags) bind(C, name='preadv2') result(got)
            import :: c_int, c_int64_t, long_kind, piece_t
            integer(c_int), value :: fd, count, flags
            type(piece_t), intent(in) :: pieces(*)
            integer(c_int64_t), value :: offset
            integer(long_kind) :: got
        end function c_preadv2
#endif

        function c_mmap(address, n, protection, flags, fd, offset) bind(C, name='mmap') result(at)
            import :: c_int, c_int64_t, c_ptr, c_intptr_t, size_kind
            type(c_ptr), value :: address
            integer(size_kind), value :: n
            integer(c_int), value :: protection, flags, fd
            integer(c_int64_t), value :: offset
            integer(c_intptr_t) :: at
        end function c_mmap

        function c_munmap(address, n) bind(C, name='munmap') result(rc)
            import :: c_int, c_ptr, size_kind
            type(c_ptr), value :: address
            integer(size_kind), value :: n
            integer(c_int) :: rc
        end function c_munmap

        function c_pwrite(fd, buffer, n, offset) bind(C, name='pwrite') result(got)
            import :: c_int, c_char, c_int64_t, size_kind
            integer(c_int), value :: fd
            character(kind=c_char), intent(in) :: buffer(*)
            integer(size_kind), value :: n
            integer(c_int64_t), value :: offset
            integer(size_kind) :: got
        end function c_pwrite

        function c_fsync(fd) bind(C, name='fsync') result(rc)
            import :: c_int
            integer(c_int), value :: fd
            integer(c_int) :: rc
        end function c_fsync

        function c_ftruncate(fd, length) bind(C, name='ftruncate') result(rc)
            import :: c_int, c_int64_t
            integer(c_int), value :: fd
            integer(c_int64_t), value :: length
            integer(c_int) :: rc
        end function c_ftruncate

#ifdef FORTSTD_LINUX
        function c_fallocate(fd, mode, offset, length) bind(C, name='fallocate') result(rc)
            import :: c_int, c_int64_t
            integer(c_int), value :: fd, mode
            integer(c_int64_t), value :: offset, length
            integer(c_int) :: rc
        end function c_fallocate
#endif

#ifdef FORTSTD_MACOS
        ! The last value is a variable argument, which Apple's ARM processors
        ! take from memory, so unused arguments fill the remaining registers.
        function c_control_file(fd, command, r3, r4, r5, r6, r7, r8, what) bind(C, name='fcntl') result(rc)
            import :: c_int, c_long, c_ptr
            integer(c_int), value :: fd, command
            integer(c_long), value :: r3, r4, r5, r6, r7, r8
            type(c_ptr), value :: what
            integer(c_int) :: rc
        end function c_control_file
#endif

        function c_flock(fd, operation) bind(C, name='flock') result(rc)
            import :: c_int
            integer(c_int), value :: fd, operation
            integer(c_int) :: rc
        end function c_flock

        function c_fchmodat(at, path, mode, flags) bind(C, name='fchmodat') result(rc)
            import :: c_int, c_char
            integer(c_int), value :: at, mode, flags
            character(kind=c_char), intent(in) :: path(*)
            integer(c_int) :: rc
        end function c_fchmodat

        function c_fchmod(fd, mode) bind(C, name='fchmod') result(rc)
            import :: c_int
            integer(c_int), value :: fd, mode
            integer(c_int) :: rc
        end function c_fchmod

        function c_utimensat(at, path, times, flags) bind(C, name='utimensat') result(rc)
            import :: c_int, c_char, timespec_t
            integer(c_int), value :: at, flags
            character(kind=c_char), intent(in) :: path(*)
            type(timespec_t), intent(in) :: times(2)
            integer(c_int) :: rc
        end function c_utimensat

        function c_mkdirat(at, path, mode) bind(C, name='mkdirat') result(rc)
            import :: c_int, c_char
            integer(c_int), value :: at, mode
            character(kind=c_char), intent(in) :: path(*)
            integer(c_int) :: rc
        end function c_mkdirat

        function c_unlinkat(at, path, flags) bind(C, name='unlinkat') result(rc)
            import :: c_int, c_char
            integer(c_int), value :: at, flags
            character(kind=c_char), intent(in) :: path(*)
            integer(c_int) :: rc
        end function c_unlinkat

        function c_renameat(at, from, to_at, to) bind(C, name='renameat') result(rc)
            import :: c_int, c_char
            integer(c_int), value :: at, to_at
            character(kind=c_char), intent(in) :: from(*), to(*)
            integer(c_int) :: rc
        end function c_renameat

#ifndef FORTSTD_WEB
        function c_rename_keep(at, from, to_at, to, flags) &
#ifdef FORTSTD_LINUX
                bind(C, name='renameat2') result(rc)
#else
                bind(C, name='renameatx_np') result(rc)
#endif
            import :: c_int, c_char
            integer(c_int), value :: at, to_at, flags
            character(kind=c_char), intent(in) :: from(*), to(*)
            integer(c_int) :: rc
        end function c_rename_keep
#endif

        function c_linkat(at, from, to_at, to, flags) bind(C, name='linkat') result(rc)
            import :: c_int, c_char
            integer(c_int), value :: at, to_at, flags
            character(kind=c_char), intent(in) :: from(*), to(*)
            integer(c_int) :: rc
        end function c_linkat

        function c_symlinkat(target, at, path) bind(C, name='symlinkat') result(rc)
            import :: c_int, c_char
            integer(c_int), value :: at
            character(kind=c_char), intent(in) :: target(*), path(*)
            integer(c_int) :: rc
        end function c_symlinkat

        function c_readlinkat(at, path, buffer, n) bind(C, name='readlinkat') result(got)
            import :: c_int, c_char, c_int64_t, size_kind
            integer(c_int), value :: at
            character(kind=c_char), intent(in) :: path(*)
            character(kind=c_char), intent(inout) :: buffer(*)
            integer(size_kind), value :: n
            integer(size_kind) :: got
        end function c_readlinkat

        function c_fdopendir(fd) bind(C, name='fdopendir') result(dir)
            import :: c_int, c_ptr
            integer(c_int), value :: fd
            type(c_ptr) :: dir
        end function c_fdopendir

        function c_readdir(dir) bind(C, name='readdir') result(entry)
            import :: c_ptr
            type(c_ptr), value :: dir
            type(c_ptr) :: entry
        end function c_readdir

        function c_closedir(dir) bind(C, name='closedir') result(rc)
            import :: c_int, c_ptr
            type(c_ptr), value :: dir
            integer(c_int) :: rc
        end function c_closedir

        function c_fstatvfs(fd, words) bind(C, name='fstatvfs') result(rc)
            import :: c_int, c_int64_t
            integer(c_int), value :: fd
            integer(c_int64_t), intent(out) :: words(*)
            integer(c_int) :: rc
        end function c_fstatvfs

        function c_clock_gettime(clock, time) bind(C, name='clock_gettime') result(rc)
            import :: c_int, timespec_t
            integer(c_int), value :: clock
            type(timespec_t), intent(out) :: time
            integer(c_int) :: rc
        end function c_clock_gettime

        function c_nanosleep(time, rest) bind(C, name='nanosleep') result(rc)
            import :: c_int, timespec_t
            type(timespec_t), intent(in) :: time
            type(timespec_t), intent(out) :: rest
            integer(c_int) :: rc
        end function c_nanosleep

        function c_getentropy(buffer, n) bind(C, name='getentropy') result(rc)
            import :: c_int, c_char, size_kind
            character(kind=c_char), intent(inout) :: buffer(*)
            integer(size_kind), value :: n
            integer(c_int) :: rc
        end function c_getentropy

        function c_getpid() bind(C, name='getpid') result(pid)
            import :: c_int
            integer(c_int) :: pid
        end function c_getpid

        function c_getppid() bind(C, name='getppid') result(pid)
            import :: c_int
            integer(c_int) :: pid
        end function c_getppid

        function c_geteuid() bind(C, name='geteuid') result(uid)
            import :: c_int
            integer(c_int) :: uid
        end function c_geteuid

#ifndef FORTSTD_WEB
        function c_signal(number, handler) bind(C, name='signal') result(before)
            import :: c_int, c_funptr
            integer(c_int), value :: number
            type(c_funptr), value :: handler
            type(c_funptr) :: before
        end function c_signal
#endif

        function c_getuid() bind(C, name='getuid') result(uid)
            import :: c_int
            integer(c_int) :: uid
        end function c_getuid

        function c_faccessat(at, path, mode, flags) bind(C, name='faccessat') result(rc)
            import :: c_char, c_int
            integer(c_int), value :: at, mode, flags
            character(kind=c_char), intent(in) :: path(*)
            integer(c_int) :: rc
        end function c_faccessat

        function c_isatty(fd) bind(C, name='isatty') result(yes)
            import :: c_int
            integer(c_int), value :: fd
            integer(c_int) :: yes
        end function c_isatty

        function c_realpath(path, buffer) bind(C, name='realpath') result(p)
            import :: c_char, c_ptr
            character(kind=c_char), intent(in) :: path(*)
            character(kind=c_char), intent(inout) :: buffer(*)
            type(c_ptr) :: p
        end function c_realpath

        function c_sysconf(name) bind(C, name='sysconf') result(value)
            import :: c_int, long_kind
            integer(c_int), value :: name
            integer(long_kind) :: value
        end function c_sysconf

        function c_setenv(name, value, replace) bind(C, name='setenv') result(rc)
            import :: c_int, c_char
            character(kind=c_char), intent(in) :: name(*), value(*)
            integer(c_int), value :: replace
            integer(c_int) :: rc
        end function c_setenv

        function c_unsetenv(name) bind(C, name='unsetenv') result(rc)
            import :: c_int, c_char
            character(kind=c_char), intent(in) :: name(*)
            integer(c_int) :: rc
        end function c_unsetenv

#ifdef FORTSTD_LINUX
        function c_affinity(process, n, set) bind(C, name='sched_getaffinity') result(rc)
            import :: c_int, c_int64_t, size_kind
            integer(c_int), value :: process
            integer(size_kind), value :: n
            integer(c_int64_t), intent(inout) :: set(*)
            integer(c_int) :: rc
        end function c_affinity
#endif

#ifdef FORTSTD_LINUX
        function c_share_blocks(to, request, from) bind(C, name='ioctl') result(rc)
            import :: c_int, c_long
            integer(c_int), value :: to, from
            integer(c_long), value :: request
            integer(c_int) :: rc
        end function c_share_blocks
#endif

#ifdef FORTSTD_LINUX
        function c_syncfs(fd) bind(C, name='syncfs') result(rc)
            import :: c_int
            integer(c_int), value :: fd
            integer(c_int) :: rc
        end function c_syncfs

        function c_fstatfs(fd, about) bind(C, name='fstatfs') result(rc)
            import :: c_int, c_long
            integer(c_int), value :: fd
            integer(c_long), intent(inout) :: about(*)
            integer(c_int) :: rc
        end function c_fstatfs
#endif

#ifdef FORTSTD_MACOS
        function c_dlopen(path, mode) bind(C, name='dlopen') result(library)
            import :: c_int, c_char, c_ptr
            character(kind=c_char), intent(in) :: path(*)
            integer(c_int), value :: mode
            type(c_ptr) :: library
        end function c_dlopen

        function c_dlsym(library, name) bind(C, name='dlsym') result(address)
            import :: c_char, c_ptr, c_funptr
            type(c_ptr), value :: library
            character(kind=c_char), intent(in) :: name(*)
            type(c_funptr) :: address
        end function c_dlsym

        function c_clone(from, at, path, flags) bind(C, name='fclonefileat') result(rc)
            import :: c_int, c_char
            integer(c_int), value :: from, at, flags
            character(kind=c_char), intent(in) :: path(*)
            integer(c_int) :: rc
        end function c_clone

        function c_fact(name, value, size, new, new_size) bind(C, name='sysctlbyname') result(rc)
            import :: c_int, c_char, c_ptr, size_kind
            character(kind=c_char), intent(in) :: name(*)
            character(kind=c_char), intent(inout) :: value(*)
            integer(size_kind), intent(inout) :: size
            type(c_ptr), value :: new
            integer(size_kind), value :: new_size
            integer(c_int) :: rc
        end function c_fact

        ! declared as in fortstd_family_posix
        function c_process_facts(pid, what, detail, facts, size) bind(C, name='proc_pidinfo') result(n)
            import :: c_int, c_int64_t
            integer(c_int), value :: pid, what, size
            integer(c_int64_t), value :: detail
            integer(c_int64_t), intent(out) :: facts(*)
            integer(c_int) :: n
        end function c_process_facts

        function c_executable(path, n) bind(C, name='_NSGetExecutablePath') result(rc)
            import :: c_int, c_int32_t, c_char
            character(kind=c_char), intent(inout) :: path(*)
            integer(c_int32_t), intent(inout) :: n
            integer(c_int) :: rc
        end function c_executable
#endif

        function c_strerror(number) bind(C, name='strerror') result(text)
            import :: c_int, c_ptr
            integer(c_int), value :: number
            type(c_ptr) :: text
        end function c_strerror
    end interface

contains

    recursive integer(c_int) function last_error()
        integer(c_int), pointer :: e
        call c_f_pointer(c_errno(), e)
        last_error = e
    end function last_error

    subroutine clear_error()
        integer(c_int), pointer :: e
        call c_f_pointer(c_errno(), e)
        e = 0
    end subroutine clear_error

    integer(c_int) function outcome(rc)
        integer(c_int), intent(in) :: rc
        outcome = 0
        if (rc /= 0) outcome = last_error()
    end function outcome

    integer(c_int) function start(at)
        !! The descriptor that names begin at.
        type(folder_t), intent(in), optional :: at
        start = AT_FDCWD
        if (present(at)) start = int(at%handle, c_int)
    end function start

    integer(c_int) function open_at(at, path, flags, mode) result(fd)
        integer(c_int), intent(in) :: at, flags, mode
        character(kind=c_char), intent(in) :: path(*)
        do
#ifndef FORTSTD_MACOS
            fd = c_openat(at, path, flags, mode)
#else
            fd = c_openat(at, path, flags, 0_c_long, 0_c_long, 0_c_long, 0_c_long, 0_c_long, &
                int(mode, c_long))
#endif
            if (fd >= 0) return
            if (last_error() /= EINTR) return
        end do
    end function open_at

    integer(c_int) function host_open(name, access, creation, permissions, handle, at) result(e)
        character(*), intent(in) :: name
        integer, intent(in) :: access, creation, permissions
        integer(int64), intent(out) :: handle
        type(folder_t), intent(in), optional :: at
        character(len=:), allocatable :: path
        integer(c_int) :: flags, fd
        path = name // c_null_char
        flags = ior(int(access - 1, c_int), O_CLOEXEC)
        if (creation /= MUST_EXIST) flags = ior(flags, O_CREAT)
        if (creation == CREATE_OR_EMPTY) flags = ior(flags, O_TRUNC)
        if (creation == MUST_CREATE) flags = ior(flags, O_EXCL)
        fd = open_at(start(at), path, flags, int(permissions, c_int))
        e = 0
        if (fd < 0) e = last_error()
        handle = fd
    end function host_open

    integer(c_int) function host_close(handle) result(e)
        integer(int64), intent(in) :: handle
        e = outcome(c_close(int(handle, c_int)))
        ! the descriptor is gone in this case too
        if (e == EINTR) e = 0
    end function host_close

    integer(c_int) function host_read(handle, offset, buffer, n, got) result(e)
        integer(int64), intent(in) :: handle, offset, n
        character(kind=c_char), intent(inout) :: buffer(*)
        integer(int64), intent(out) :: got
        do
            got = c_pread(int(handle, c_int), buffer, int(min(n, LARGEST_TRANSFER), size_kind), offset)
            e = 0
            if (got >= 0) return
            e = last_error()
            if (e /= EINTR) exit
        end do
        got = 0
    end function host_read

    integer(c_int) function host_read_at_hand(handle, offset, buffer, n, got, is_at_hand) result(e)
        integer(int64), intent(in) :: handle, offset, n
        character(kind=c_char), intent(inout), target :: buffer(*)
        integer(int64), intent(out) :: got
        logical, intent(out) :: is_at_hand
#ifdef FORTSTD_LINUX
        type(piece_t) :: piece(1)
        piece(1) = piece_t(c_loc(buffer), int(min(n, LARGEST_TRANSFER), c_size_t))
        got = c_preadv2(int(handle, c_int), piece, 1_c_int, offset, RWF_NOWAIT)
        is_at_hand = got >= 0
        e = 0
        if (is_at_hand) return
        got = 0
        if (last_error() == EAGAIN) return
#endif
        is_at_hand = .true.              ! this system or file system does not tell
        e = host_read(handle, offset, buffer, n, got)
    end function host_read_at_hand

    integer(c_int) function host_write(handle, offset, buffer, n, got) result(e)
        integer(int64), intent(in) :: handle, offset, n
        character(kind=c_char), intent(in) :: buffer(*)
        integer(int64), intent(out) :: got
        do
            got = c_pwrite(int(handle, c_int), buffer, int(min(n, LARGEST_TRANSFER), size_kind), offset)
            e = 0
            if (got == 0 .and. n > 0) e = EIO
            if (got >= 0) return
            e = last_error()
            if (e /= EINTR) exit
        end do
        got = 0
    end function host_write

    integer(c_int) function host_map(handle, n, address) result(e)
        integer(int64), intent(in) :: handle, n
        type(c_ptr), intent(out) :: address
        integer(c_int), parameter :: PROT_READ = 1, MAP_PRIVATE = 2
        integer(c_intptr_t) :: at
        address = c_null_ptr
        at = c_mmap(c_null_ptr, int(n, size_kind), PROT_READ, MAP_PRIVATE, int(handle, c_int), 0_c_int64_t)
        if (at == -1) then
            e = last_error()
        else
            e = 0
            address = transfer(at, address)
        end if
    end function host_map

    integer(c_int) function host_unmap(address, n) result(e)
        type(c_ptr), intent(in) :: address
        integer(int64), intent(in) :: n
        e = outcome(c_munmap(address, int(n, size_kind)))
    end function host_unmap

    integer(c_int) function host_sync(handle) result(e)
        integer(int64), intent(in) :: handle
        do
            e = outcome(c_fsync(int(handle, c_int)))
            if (e /= EINTR) return
        end do
    end function host_sync

    integer(c_int) function host_sync_disk(folder) result(e)
        type(folder_t), intent(in) :: folder
#ifdef FORTSTD_LINUX
        e = outcome(c_syncfs(int(folder%handle, c_int)))
#else
        e = ENOTSUP
#endif
    end function host_sync_disk

    integer(c_int) function host_locks_shared(folder, shared) result(e)
        !! BeeGFS keeps the locks of a file on each computer by itself, unless
        !! the administrator turned global locks on, which cannot be asked.
        type(folder_t), intent(in) :: folder
        logical, intent(out) :: shared
#ifdef FORTSTD_LINUX
        integer(c_long), parameter :: BEEGFS = int(z'19830326', c_long)
        ! struct statfs starts with the type and needs 120 bytes
        integer(c_long) :: about(32)
        about = 0
        e = outcome(c_fstatfs(int(folder%handle, c_int), about))
        shared = e == 0 .and. about(1) /= BEEGFS
#else
        shared = folder%handle >= 0
        e = 0
#endif
    end function host_locks_shared

    integer(c_int) function host_resize(handle, size) result(e)
        integer(int64), intent(in) :: handle, size
        do
            e = outcome(c_ftruncate(int(handle, c_int), size))
            if (e /= EINTR) return
        end do
    end function host_resize

    integer(c_int) function host_free_part(handle, offset, length) result(e)
        integer(int64), intent(in) :: handle, offset, length
#ifdef FORTSTD_LINUX
        integer(c_int), parameter :: KEEP_SIZE = 1, PUNCH_HOLE = 2
        do
            e = outcome(c_fallocate(int(handle, c_int), KEEP_SIZE + PUNCH_HOLE, offset, length))
            if (e /= EINTR) return
        end do
#elif defined(FORTSTD_MACOS)
        integer(c_int), parameter :: F_PUNCHHOLE = 99
        integer(c_int64_t), target :: part(3)
        part = [0_int64, offset, length]
        do
            e = outcome(c_control_file(int(handle, c_int), F_PUNCHHOLE, 0_c_long, 0_c_long, 0_c_long, &
                0_c_long, 0_c_long, 0_c_long, c_loc(part)))
            if (e /= EINTR) return
        end do
#else
        e = EINVAL
        if (min(handle, offset, length) < 0) e = EPERM
#endif
    end function host_free_part

    integer(c_int) function host_lock(handle, exclusive, wait) result(e)
        integer(int64), intent(in) :: handle
        logical, intent(in) :: exclusive, wait
        integer(c_int) :: operation
        operation = LOCK_SH
        if (exclusive) operation = LOCK_EX
        if (.not. wait) operation = ior(operation, LOCK_NB)
        do
            e = outcome(c_flock(int(handle, c_int), operation))
            if (e /= EINTR) return
        end do
    end function host_lock

    integer(c_int) function host_unlock(handle) result(e)
        integer(int64), intent(in) :: handle
        e = outcome(c_flock(int(handle, c_int), LOCK_UN))
    end function host_unlock

    integer(c_int) function host_info(name, follow, info, at) result(e)
        character(*), intent(in) :: name
        logical, intent(in) :: follow
        type(file_info_t), intent(out) :: info
        type(folder_t), intent(in), optional :: at
        character(len=:), allocatable :: path
        type(stat_t) :: st
        integer(c_int) :: flags
        path = name // c_null_char
        flags = 0
        if (.not. follow) flags = AT_NOFOLLOW
#ifdef FORTSTD_LINUX
        e = outcome(c_statx(start(at), path, flags, STATX_BASIC, st))
#else
        e = outcome(c_fstatat(start(at), path, st, flags))
#endif
        if (e == 0) call fill_info(st, info)
    end function host_info

    integer(c_int) function host_handle_info(handle, info) result(e)
        integer(int64), intent(in) :: handle
        type(file_info_t), intent(out) :: info
        type(stat_t) :: st
#ifdef FORTSTD_LINUX
        e = outcome(c_statx(int(handle, c_int), c_null_char, AT_EMPTY_PATH, STATX_BASIC, st))
#else
        e = outcome(c_fstat(int(handle, c_int), st))
#endif
        if (e == 0) call fill_info(st, info)
    end function host_handle_info

    subroutine fill_info(st, info)
        type(stat_t), intent(in) :: st
        type(file_info_t), intent(inout) :: info
        integer :: mode
#ifdef FORTSTD_LINUX
        integer(int64) :: major, minor
#endif
        mode = iand(int(st%mode), 65535)
        select case (iand(mode, S_IFMT))
        case (S_IFREG); info%kind = KIND_FILE
        case (S_IFDIR); info%kind = KIND_FOLDER
        case (S_IFLNK); info%kind = KIND_LINK
        case default; info%kind = KIND_OTHER
        end select
        info%permissions = iand(mode, int(o'7777'))
        info%size = st%size
        info%occupied = 512 * int(st%blocks, int64)
        info%id = st%ino
        info%owner = iand(int(st%uid, int64), int(z'FFFFFFFF', int64))
#ifdef FORTSTD_LINUX
        info%modified = st%mtime%sec * SECOND + st%mtime%nsec
        info%changed = st%ctime%sec * SECOND + st%ctime%nsec
        info%links = st%nlink
        major = int(st%dev_major, int64)
        minor = int(st%dev_minor, int64)
        ! the number that C programs see in st_dev
        info%device = ior(ior(iand(minor, 255_int64), ishft(iand(major, 4095_int64), 8)), &
            ior(ishft(iand(minor, not(255_int64)), 12), ishft(iand(major, not(4095_int64)), 32)))
#endif
#ifdef FORTSTD_WEB
        info%modified = st%mtime%sec * SECOND + st%mtime%nsec
        info%changed = st%ctime%sec * SECOND + st%ctime%nsec
        info%links = st%nlink
        info%device = st%dev
#endif
#ifdef FORTSTD_MACOS
        info%modified = st%mtime * SECOND + st%mtime_ns
        info%changed = st%ctime * SECOND + st%ctime_ns
        info%links = iand(int(st%nlink), 65535)
        info%device = st%dev
#endif
    end subroutine fill_info

    integer(c_int) function host_set_permissions(name, permissions, at) result(e)
        character(*), intent(in) :: name
        integer, intent(in) :: permissions
        type(folder_t), intent(in), optional :: at
        character(len=:), allocatable :: path
        path = name // c_null_char
        e = outcome(c_fchmodat(start(at), path, int(permissions, c_int), 0_c_int))
    end function host_set_permissions

    integer(c_int) function host_set_handle_permissions(handle, permissions) result(e)
        integer(int64), intent(in) :: handle
        integer, intent(in) :: permissions
        e = outcome(c_fchmod(int(handle, c_int), int(permissions, c_int)))
    end function host_set_handle_permissions

    integer(c_int) function host_set_modified(name, time, at) result(e)
        character(*), intent(in) :: name
        integer(int64), intent(in) :: time
        type(folder_t), intent(in), optional :: at
        character(len=:), allocatable :: path
        type(timespec_t) :: times(2)
        path = name // c_null_char
        times(1)%nsec = modulo(time, SECOND)
        times(1)%sec = (time - times(1)%nsec) / SECOND
        times(2) = times(1)
        e = outcome(c_utimensat(start(at), path, times, 0_c_int))
    end function host_set_modified

    integer(c_int) function host_open_folder(name, folder, at) result(e)
        character(*), intent(in) :: name
        type(folder_t), intent(out) :: folder
        type(folder_t), intent(in), optional :: at
        character(len=:), allocatable :: path
        integer(c_int) :: fd
        ! "/." makes the system refuse anything but a folder. O_DIRECTORY has
        ! a different value on each processor. Emscripten ignores "/.".
        path = name // '/.' // c_null_char
#ifdef FORTSTD_WEB
        fd = open_at(start(at), path, ior(O_CLOEXEC, O_DIRECTORY), 0_c_int)
#else
        fd = open_at(start(at), path, O_CLOEXEC, 0_c_int)
#endif
        e = 0
        if (fd < 0) e = last_error()
        folder%handle = fd
        folder%path = name
    end function host_open_folder

    integer(c_int) function host_create_folder(name, permissions, at) result(e)
        character(*), intent(in) :: name
        integer, intent(in) :: permissions
        type(folder_t), intent(in), optional :: at
        character(len=:), allocatable :: path
        path = name // c_null_char
        e = outcome(c_mkdirat(start(at), path, int(permissions, c_int)))
    end function host_create_folder

    integer(c_int) function host_list(folder, names, kinds) result(e)
        !! The entries in the order of the file system, without "." and "..".
        type(folder_t), intent(in) :: folder
        type(string_list_t), intent(out) :: names
        integer, allocatable, intent(out) :: kinds(:)
        character(len=:), allocatable :: name
        character(len=2) :: here
        type(c_ptr) :: dir, entry
        type(file_info_t) :: info
        integer, allocatable :: grown(:)
        integer(c_int) :: fd, rc
        integer :: kind

        allocate (kinds(8))
        ! a descriptor of its own, because closedir closes it and reading moves it
        here = '.' // c_null_char
        fd = open_at(int(folder%handle, c_int), here, O_CLOEXEC, 0_c_int)
        if (fd < 0) then
            e = last_error()
            return
        end if
        dir = c_fdopendir(fd)
        if (.not. c_associated(dir)) then
            e = last_error()
            rc = c_close(fd)
            return
        end if
        do
            call clear_error()
            entry = c_readdir(dir)
            if (.not. c_associated(entry)) exit
            call read_entry(entry, name, kind)
            if (name == '.' .or. name == '..') cycle
            if (kind == 0) then
                e = host_info(name, .false., info, folder)
                if (e /= 0) cycle       ! removed in the meantime
                kind = info%kind
            end if
            call names%push(name)
            if (names%n > size(kinds)) then
                allocate (grown(2 * size(kinds)))
                grown(1:size(kinds)) = kinds
                call move_alloc(grown, kinds)
            end if
            kinds(names%n) = kind
        end do
        e = last_error()
        rc = c_closedir(dir)
    end function host_list

    subroutine read_entry(entry, name, kind)
        type(c_ptr), intent(in) :: entry
        character(len=:), allocatable, intent(out) :: name
        integer, intent(out) :: kind        ! 0 if the file system does not say
        character(kind=c_char), pointer :: bytes(:)
        integer :: n, k
        call c_f_pointer(entry, bytes, [NAME_AT + 1025])
        select case (iachar(bytes(TYPE_AT + 1)))
        case (DT_UNKNOWN); kind = 0
        case (DT_REG); kind = KIND_FILE
        case (DT_DIR); kind = KIND_FOLDER
        case (DT_LNK); kind = KIND_LINK
        case default; kind = KIND_OTHER
        end select
        n = 0
        do while (bytes(NAME_AT + n + 1) /= c_null_char)
            n = n + 1
        end do
        allocate (character(len=n) :: name)
        do k = 1, n
            name(k:k) = bytes(NAME_AT + k)
        end do
    end subroutine read_entry

    integer(c_int) function host_remove(name, folder, at) result(e)
        character(*), intent(in) :: name
        logical, intent(in) :: folder
        type(folder_t), intent(in), optional :: at
        character(len=:), allocatable :: path
        integer(c_int) :: flags
        path = name // c_null_char
        flags = 0
        if (folder) flags = AT_REMOVEDIR
        e = outcome(c_unlinkat(start(at), path, flags))
    end function host_remove

    integer(c_int) function host_rename(from, to, replace, at, to_at) result(e)
        character(*), intent(in) :: from, to
        logical, intent(in) :: replace
        type(folder_t), intent(in), optional :: at, to_at
        character(len=:), allocatable :: old, new
        type(file_info_t) :: info
        old = from // c_null_char
        new = to // c_null_char
        if (replace) then
            e = outcome(c_renameat(start(at), old, start(to_at), new))
            return
        end if
#ifdef FORTSTD_WEB
        ! no other program can make the new name between these two calls
        e = EEXIST
        if (host_info(to, .false., info, to_at) == 0) return
        e = outcome(c_renameat(start(at), old, start(to_at), new))
#else
        e = outcome(c_rename_keep(start(at), old, start(to_at), new, RENAME_KEEP))
        if (e /= EINVAL .and. e /= ENOSYS .and. e /= ENOTSUP) return
        ! file systems without this call, for example NFS and BeeGFS
        e = host_info(from, .false., info, at)
        if (e /= 0) return
        if (info%kind == KIND_FOLDER) then
            ! only an empty folder that appears between these calls is replaced
            e = EEXIST
            if (host_info(to, .false., info, to_at) == 0) return
            e = outcome(c_renameat(start(at), old, start(to_at), new))
            if (e == ENOTEMPTY) e = EEXIST
            return
        end if
        ! a second name fails if the new one exists, then the old one goes
        e = outcome(c_linkat(start(at), old, start(to_at), new, 0_c_int))
        if (e == 0) e = outcome(c_unlinkat(start(at), old, 0_c_int))
#endif
    end function host_rename

    integer(c_int) function host_link(target, name, at) result(e)
        character(*), intent(in) :: target, name
        type(folder_t), intent(in), optional :: at
        character(len=:), allocatable :: path, to
        path = name // c_null_char
        to = target // c_null_char
        e = outcome(c_symlinkat(to, start(at), path))
    end function host_link

    integer(c_int) function host_read_link(name, target, at) result(e)
        character(*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: target
        type(folder_t), intent(in), optional :: at
        character(len=:), allocatable :: path, buffer
        integer(int64) :: got
        integer :: size
        path = name // c_null_char
        size = 256
        do
            allocate (character(len=size) :: buffer)
            got = c_readlinkat(start(at), path, buffer, int(size, size_kind))
            e = 0
            if (got < 0) e = last_error()
            if (got < size) exit
            deallocate (buffer)         ! full, so perhaps cut
            size = 2 * size
        end do
        target = buffer(1:max(got, 0_int64))
    end function host_read_link

    integer(c_int) function host_free_space(folder, bytes, total) result(e)
        type(folder_t), intent(in) :: folder
        integer(int64), intent(out) :: bytes, total
        integer(c_int64_t) :: words(32)
        e = outcome(c_fstatvfs(int(folder%handle, c_int), words))
        bytes = 0
        total = 0
        if (e /= 0) return
        ! f_frsize times f_bavail and f_blocks, which have 32 bits on macOS
#ifdef FORTSTD_LINUX
        bytes = words(2) * words(5)
        total = words(2) * words(3)
#endif
#ifdef FORTSTD_WEB
        ! f_frsize has 32 bits here and shares the first word with f_bsize
        bytes = ishft(words(1), -32) * words(4)
        total = ishft(words(1), -32) * words(2)
#endif
#ifdef FORTSTD_MACOS
        bytes = words(2) * iand(words(4), int(z'FFFFFFFF', int64))
        total = words(2) * iand(words(3), int(z'FFFFFFFF', int64))
#endif
    end function host_free_space

    integer(int64) function host_time(steady) result(time)
        logical, intent(in) :: steady
        type(timespec_t) :: now
        integer(c_int) :: rc, clock
        clock = 0
        if (steady) clock = CLOCK_STEADY
        rc = c_clock_gettime(clock, now)
        time = now%sec * SECOND + now%nsec
    end function host_time

    subroutine host_sleep(time)
        integer(int64), intent(in) :: time
        type(timespec_t) :: now, rest
        now%sec = time / SECOND
        now%nsec = modulo(time, SECOND)
        do
            if (c_nanosleep(now, rest) == 0) return
            if (last_error() /= EINTR) return
            now = rest
        end do
    end subroutine host_sleep

    integer(c_int) function host_random(buffer, n) result(e)
        character(kind=c_char), intent(inout) :: buffer(*)
        integer(int64), intent(in) :: n
        integer(int64) :: done, part
        done = 0
        e = 0
        do while (done < n .and. e == 0)
            part = min(n - done, 256_int64)     ! most that one call gives
            e = outcome(c_getentropy(buffer(done + 1:n), int(part, size_kind)))
            done = done + part
        end do
    end function host_random

    integer function host_process_id()
        host_process_id = c_getpid()
    end function host_process_id

    integer function host_parent_id()
        host_parent_id = c_getppid()
    end function host_parent_id

    integer(c_int) function host_process_identity(number, identity) result(e)
        !! When the process started, in units that the system does not repeat.
        integer, intent(in) :: number
        character(len=:), allocatable, intent(out) :: identity
#ifdef FORTSTD_LINUX
        character(len=:), allocatable :: line
        character(len=20) :: digits
        integer :: k, field, first
        identity = ''
        e = ENOENT
        write (digits, '(i0)') number
        if (.not. line_of('/proc/' // trim(digits) // '/stat', 1, line)) return
        ! The name of the program in parentheses comes before the state, field 3.
        k = index(line, ') ', back=.true.) + 2
        if (scan(line(k:k), 'ZX') > 0) return
        do field = 3, 21
            k = k + index(line(k:), ' ')
        end do
        first = k
        identity = line(first:first + index(line(first:), ' ') - 2)
        e = 0
#else
#ifdef FORTSTD_MACOS
        integer(c_int), parameter :: START_TIME = 3, ENDED = 5
        integer(c_int64_t) :: facts(17)     ! struct proc_bsdinfo
        integer(c_int32_t) :: words(2)
        character(len=40) :: text
        identity = ''
        facts = 0
        ! detail 1 also shows an ended process, whose state is then ENDED
        if (c_process_facts(int(number, c_int), START_TIME, 1_c_int64_t, facts, 136_c_int) /= 136) then
            e = ENOENT
            if (last_error() == EPERM) e = EPERM
            return
        end if
        words = transfer(facts(1), words)
        e = ENOENT
        if (words(2) == ENDED) return
        write (text, '(i0,".",i6.6)') facts(16), facts(17)
        identity = trim(text)
        e = 0
#else
        identity = ''
        e = ENOTSUP
#endif
#endif
    end function host_process_identity

    integer(c_int) function host_processor(text) result(e)
        character(len=:), allocatable, intent(out) :: text
#ifdef FORTSTD_LINUX
        character(*), parameter :: FACTS(6) = [character(len=10) :: 'vendor_id', 'cpu family', 'model', &
            'flags', 'Features', 'CPU part']
        character(len=8192) :: line
        integer :: unit, status, k
        text = ''
        e = ENOTSUP
        open (newunit=unit, file='/proc/cpuinfo', status='old', action='read', iostat=status)
        if (status /= 0) return
        do
            read (unit, '(a)', iostat=status) line
            if (status /= 0) exit
            if (len_trim(line) == 0 .and. len(text) > 0) exit   ! end of the first processor
            do k = 1, size(FACTS)
                if (index(line, trim(FACTS(k))) == 1) then
                    text = text // trim(line) // ';'
                    exit
                end if
            end do
        end do
        close (unit)
        if (len(text) > 0) e = 0
#else
#ifdef FORTSTD_MACOS
        character(*), parameter :: NUMBERS(3) = [character(len=13) :: 'hw.cputype', 'hw.cpusubtype', &
            'hw.cpufamily']
        character(*), parameter :: ABILITIES(3) = [character(len=27) :: 'machdep.cpu.features', &
            'machdep.cpu.extfeatures', 'machdep.cpu.leaf7_features']
        character(len=:), allocatable :: value
        character(len=20) :: digits
        integer(int64) :: number
        integer(c_int32_t) :: word
        integer(c_int32_t) :: kind
        integer :: k
        text = 'darwin:'
        kind = 0
        do k = 1, 3
            e = fact(trim(NUMBERS(k)), value)
            if (e /= 0) return
            word = transfer(value, word)
            if (k == 1) kind = word
            number = iand(int(word, int64), int(z'FFFFFFFF', int64))
            write (digits, '(i0)') number
            text = text // trim(digits) // ':'
        end do
        e = fact('machdep.cpu.brand_string', value)
        if (e /= 0) return
        text = text // value(1:index(value // c_null_char, c_null_char) - 1)
        ! The family names an Apple processor. Intel's have abilities that the
        ! system may have switched off.
        if (iand(kind, 16777215_c_int32_t) /= 7) return
        do k = 1, 3
            e = fact(trim(ABILITIES(k)), value)
            if (e /= 0) return
            text = text // ':' // value(1:index(value // c_null_char, c_null_char) - 1)
        end do
#else
        text = ''
        e = ENOTSUP
#endif
#endif
    end function host_processor

#ifdef FORTSTD_MACOS
    integer(c_int) function fact(name, value) result(e)
        character(*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: value
        character(len=1024) :: buffer
        integer(size_kind) :: n
        n = len(buffer)
        e = outcome(c_fact(name // c_null_char, buffer, n, c_null_ptr, 0_size_kind))
        value = ''
        if (e == 0) value = buffer(1:n)
    end function fact
#endif

    integer(c_int) function host_catch_stop() result(e)
#ifdef FORTSTD_WEB
        e = ENOTSUP
#else
        type(c_funptr) :: before
        before = c_signal(SIGTERM, c_funloc(note_stop))
        e = 0
        ! SIG_ERR is the address -1
        if (transfer(before, 0_c_intptr_t) == -1) e = last_error()
#endif
    end function host_catch_stop

#ifndef FORTSTD_WEB
    subroutine note_stop(number) bind(C)
        !! May run between any two instructions, so it does only what C allows.
        integer(c_int), value :: number
        type(c_funptr) :: before
        stop_asked = 1
        before = c_signal(number, c_null_funptr)    ! the next one ends the program
    end subroutine note_stop
#endif

    logical function host_stop_requested()
        host_stop_requested = stop_asked /= 0
    end function host_stop_requested

    integer(c_int) function host_share(from, to, at) result(e)
        !! Makes the new file `to` from the blocks of an open one, or nothing.
        integer(int64), intent(in) :: from
        character(*), intent(in) :: to
        type(folder_t), intent(in), optional :: at
#ifdef FORTSTD_LINUX
        integer(c_long), parameter :: FICLONE = 1074041865_c_long
        integer(int64) :: target
        integer(c_int) :: rc
        e = host_open(to, OPEN_WRITE, MUST_CREATE, int(o'600'), target, at)
        if (e /= 0) return
        e = outcome(c_share_blocks(int(target, c_int), FICLONE, int(from, c_int)))
        rc = host_close(target)
        if (e /= 0) rc = host_remove(to, .false., at)
#else
#ifdef FORTSTD_MACOS
        integer(c_int), parameter :: OWNER_IS_CALLER = 2
        e = outcome(c_clone(int(from, c_int), start(at), to // c_null_char, OWNER_IS_CALLER))
#else
        e = ENOTSUP
#endif
#endif
    end function host_share

    integer(c_int) function host_name_key(name, key) result(e)
        !! macOS stores names in either Unicode form and finds them in both, and
        !! with letters of either case.
        character(*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: key
#ifdef FORTSTD_MACOS
        integer(c_int), parameter :: RTLD_LAZY = 1
        integer(c_int32_t), parameter :: UTF8 = int(z'08000100', c_int32_t)
        integer(c_long), parameter :: FORM_D = 0, IGNORE_CASE = 1
        abstract interface
            function make_text(allocator, bytes, n, encoding, marked) bind(C) result(text)
                import :: c_ptr, c_char, c_long, c_int32_t, c_signed_char
                type(c_ptr), value :: allocator
                character(kind=c_char), intent(in) :: bytes(*)
                integer(c_long), value :: n
                integer(c_int32_t), value :: encoding
                integer(c_signed_char), value :: marked
                type(c_ptr) :: text
            end function make_text
            function copy_text(allocator, longest, text) bind(C) result(copy)
                import :: c_ptr, c_long
                type(c_ptr), value :: allocator, text
                integer(c_long), value :: longest
                type(c_ptr) :: copy
            end function copy_text
            subroutine normalize_text(text, form) bind(C)
                import :: c_ptr, c_long
                type(c_ptr), value :: text
                integer(c_long), value :: form
            end subroutine normalize_text
            subroutine fold_text(text, options, locale) bind(C)
                import :: c_ptr, c_long
                type(c_ptr), value :: text, locale
                integer(c_long), value :: options
            end subroutine fold_text
            function bytes_of_text(text, bytes, n, encoding) bind(C) result(ok)
                import :: c_ptr, c_char, c_long, c_int32_t, c_signed_char
                type(c_ptr), value :: text
                character(kind=c_char), intent(inout) :: bytes(*)
                integer(c_long), value :: n
                integer(c_int32_t), value :: encoding
                integer(c_signed_char) :: ok
            end function bytes_of_text
            subroutine release(object) bind(C)
                import :: c_ptr
                type(c_ptr), value :: object
            end subroutine release
        end interface
        procedure(make_text), pointer :: make
        procedure(copy_text), pointer :: copy
        procedure(normalize_text), pointer :: normalize
        procedure(fold_text), pointer :: fold
        procedure(bytes_of_text), pointer :: bytes_of
        procedure(release), pointer :: free
        type(c_ptr) :: library, raw, text
        integer :: room
        key = ''
        e = ENOTSUP
        library = c_dlopen('/System/Library/Frameworks/CoreFoundation.framework/CoreFoundation' // c_null_char, RTLD_LAZY)
        if (.not. c_associated(library)) return
        call c_f_procpointer(c_dlsym(library, 'CFStringCreateWithBytes' // c_null_char), make)
        call c_f_procpointer(c_dlsym(library, 'CFStringCreateMutableCopy' // c_null_char), copy)
        call c_f_procpointer(c_dlsym(library, 'CFStringNormalize' // c_null_char), normalize)
        call c_f_procpointer(c_dlsym(library, 'CFStringFold' // c_null_char), fold)
        call c_f_procpointer(c_dlsym(library, 'CFStringGetCString' // c_null_char), bytes_of)
        call c_f_procpointer(c_dlsym(library, 'CFRelease' // c_null_char), free)
        if (.not. (associated(make) .and. associated(copy) .and. associated(normalize) .and. &
            associated(fold) .and. associated(bytes_of) .and. associated(free))) return
        e = EINVAL                      ! not UTF-8, which macOS refuses in names
        raw = make(c_null_ptr, name, len(name, c_long), UTF8, 0_c_signed_char)
        if (.not. c_associated(raw)) return
        text = copy(c_null_ptr, 0_c_long, raw)
        call free(raw)
        if (.not. c_associated(text)) return
        call normalize(text, FORM_D)
        call fold(text, IGNORE_CASE, c_null_ptr)
        room = 12 * len(name) + 1       ! more than any decomposition needs
        deallocate (key)
        allocate (character(len=room) :: key)
        if (bytes_of(text, key, int(room, c_long), UTF8) /= 0) e = 0
        call free(text)
        room = index(key, c_null_char) - 1
        if (e /= 0) room = 0
        key = key(1:room)
#else
        key = name
        e = 0
#endif
    end function host_name_key

    logical function host_is_own(name, info, alone, at) result(own)
        character(*), intent(in) :: name
        type(file_info_t), intent(in) :: info
        logical, intent(in) :: alone
        type(folder_t), intent(in), optional :: at
        own = host_handle_is_own(NO_HANDLE, info, alone)
    end function host_is_own

    logical function host_handle_is_own(handle, info, alone) result(own)
        integer(int64), intent(in) :: handle
        type(file_info_t), intent(in) :: info
        logical, intent(in) :: alone
        own = info%owner == iand(int(c_geteuid(), int64), int(z'FFFFFFFF', int64))
        if (alone) own = own .and. iand(info%permissions, int(o'077')) == 0
    end function host_handle_is_own

    integer(c_int) function host_open_own(handle) result(e)
        integer(int64), intent(out) :: handle
#ifdef FORTSTD_LINUX
        e = host_open('/proc/self/exe', OPEN_READ, MUST_EXIST, 0, handle)
#else
#ifdef FORTSTD_MACOS
        integer(c_int), parameter :: FILE_IN_MEMORY = 8
        character(len=:), allocatable :: path
        type(file_info_t) :: info
        integer(c_int64_t) :: facts(159), address
        integer(c_int32_t) :: device(2)
        integer(c_int) :: rc
        handle = NO_HANDLE
        e = host_own_program(path)
        if (e == 0) e = host_open(path, OPEN_READ, MUST_EXIST, 0, handle)
        if (e /= 0) return
        e = host_handle_info(handle, info)
        ! The system knows which file this procedure was loaded from. In struct
        ! proc_regionwithpathinfo its device is at byte 96, its number at 104.
        facts = 0
        address = transfer(c_funloc(note_stop), address)
        if (e == 0) then
            if (c_process_facts(c_getpid(), FILE_IN_MEMORY, address, facts, 1272_c_int) /= 1272) e = ENOENT
        end if
        device = transfer(facts(13), device)
        if (e == 0 .and. (facts(14) /= info%id .or. device(1) /= info%device)) e = ENOENT
        if (e /= 0) rc = host_close(handle)
#else
        handle = NO_HANDLE
        e = ENOTSUP
#endif
#endif
    end function host_open_own

    integer(int64) function host_user_id()
        host_user_id = iand(int(c_getuid(), int64), int(z'FFFFFFFF', int64))
    end function host_user_id

    logical function host_is_program(name, at)
        character(*), intent(in) :: name
        type(folder_t), intent(in), optional :: at
        integer(c_int), parameter :: X_OK = 1
        type(file_info_t) :: info
        character(len=:), allocatable :: path
        host_is_program = .false.
        ! a folder may be entered with the same permission
        if (host_info(name, .true., info, at) /= 0 .or. info%kind /= KIND_FILE) return
        path = name // c_null_char
        host_is_program = c_faccessat(start(at), path, X_OK, 0_c_int) == 0
    end function host_is_program

    logical function host_is_terminal(stream)
        integer, intent(in) :: stream
        host_is_terminal = c_isatty(int(stream, c_int)) == 1
    end function host_is_terminal

    integer(c_int) function host_resolve(name, whole) result(e)
        character(*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: whole
        character(len=:), allocatable :: path
        character(len=4097) :: buffer       ! PATH_MAX, which realpath requires
        path = name // c_null_char
        e = 0
        whole = ''
        if (.not. c_associated(c_realpath(path, buffer))) then
            e = last_error()
        else
            whole = buffer(1:index(buffer, c_null_char) - 1)
        end if
    end function host_resolve

    integer function host_cores()
#ifdef FORTSTD_LINUX
        integer(c_int64_t) :: set(128)
        integer :: quota
#endif
        host_cores = int(c_sysconf(SC_CORES))
#ifdef FORTSTD_LINUX
        set = 0
        if (c_affinity(0_c_int, int(size(set) * 8, size_kind), set) >= 0) &
            host_cores = min(host_cores, sum(popcnt(set)))
        quota = cores_of_group()
        if (quota > 0) host_cores = min(host_cores, quota)
#endif
        host_cores = max(1, host_cores)
    end function host_cores

#ifdef FORTSTD_LINUX
    integer function cores_of_group() result(cores)
        !! Containers limit the time of all processors together, not which ones
        !! are used. The narrowest limit of the group and those above it, 0
        !! without one.
        character(*), parameter :: ROOT = '/sys/fs/cgroup'
        character(len=:), allocatable :: line, group
        integer(int64) :: time, period
        integer :: k, status
        cores = 0
        k = 0
        do
            k = k + 1
            if (.not. line_of('/proc/self/cgroup', k, line)) return
            if (index(line, '0::') == 1) exit
        end do
        group = line(4:)
        do
            if (line_of(ROOT // group // '/cpu.max', 1, line)) then
                read (line, *, iostat=status) time, period      ! "max" is no number
                if (status == 0 .and. period > 0) then
                    k = max(1, int((time + period - 1) / period))
                    if (cores == 0 .or. k < cores) cores = k
                end if
            end if
            k = index(group, '/', back=.true.)
            if (k == 0) exit
            group = group(1:k - 1)
        end do
    end function cores_of_group

    logical function line_of(name, number, line)
        !! These files tell no size, so they are not read like others.
        character(*), intent(in) :: name
        integer, intent(in) :: number
        character(len=:), allocatable, intent(out) :: line
        character(len=4200) :: buffer
        integer :: unit, k, status
        line_of = .false.
        line = ''
        open (newunit=unit, file=name, status='old', action='read', iostat=status)
        if (status /= 0) return
        do k = 1, number
            read (unit, '(a)', iostat=status) buffer
            if (status /= 0) exit
        end do
        close (unit)
        line_of = status == 0
        if (line_of) line = trim(buffer)
    end function line_of
#endif

    integer(int64) function host_memory_free() result(bytes)
#ifdef FORTSTD_LINUX
        character(len=:), allocatable :: line
        integer :: k, status
        k = 0
        do while (line_of('/proc/meminfo', k + 1, line))
            k = k + 1
            if (index(line, 'MemAvailable:') /= 1) cycle
            read (line(14:), *, iostat=status) bytes
            if (status /= 0) exit
            bytes = bytes * 1024
            return
        end do
#endif
        ! macOS takes memory back from caches and compresses the rest.
        bytes = host_memory()
    end function host_memory_free

    integer(c_int) function host_own_program(path) result(e)
        character(len=:), allocatable, intent(out) :: path
#ifdef FORTSTD_LINUX
        e = host_resolve('/proc/self/exe', path)
#else
#ifdef FORTSTD_MACOS
        character(len=4097) :: buffer
        integer(c_int32_t) :: n
        n = len(buffer)
        path = ''
        e = ENOENT
        if (c_executable(buffer, n) == 0) e = host_resolve(buffer(1:index(buffer, c_null_char) - 1), path)
#else
        path = ''
        e = ENOENT
#endif
#endif
    end function host_own_program

    integer(c_int) function host_variable(name, value) result(e)
        character(*), intent(in) :: name
        character(*), intent(in), optional :: value
        if (present(value)) then
            e = outcome(c_setenv(name // c_null_char, value // c_null_char, 1_c_int))
        else
            e = outcome(c_unsetenv(name // c_null_char))
        end if
    end function host_variable

    integer(int64) function host_page_size()
        host_page_size = c_sysconf(SC_PAGE)
    end function host_page_size

    integer(int64) function host_memory()
        host_memory = int(c_sysconf(SC_PAGES), int64) * host_page_size()
    end function host_memory

    logical function host_can(ability)
        integer, intent(in) :: ability
        host_can = any(ability == [CAN_USE_FILES, CAN_LINK, CAN_SET_PERMISSIONS, CAN_MAP_FILES])
#ifndef FORTSTD_WEB
        host_can = host_can .or. any(ability == [CAN_START_PROGRAMS, CAN_USE_NETWORK, CAN_USE_TERMINAL])
#ifdef FORTSTD_LINUX
        host_can = host_can .or. ability == CAN_SYNC_DISK
#endif
#ifndef FORTSTD_SERIAL
        host_can = host_can .or. ability == CAN_USE_THREADS
#endif
#endif
    end function host_can

    integer function host_error_code(number) result(code)
        integer(c_int), intent(in) :: number
        if (number == EAGAIN) then
            code = STD_ERR_BUSY
        else if (number == ENOSYS .or. number == ENOTSUP) then
            code = STD_ERR_UNSUPPORTED
        else
            select case (number)
            case (ENOENT, ENOTDIR); code = STD_ERR_NOT_FOUND
            case (EPERM, EACCES, EROFS); code = STD_ERR_DENIED
            case (EEXIST); code = STD_ERR_EXISTS
            case (EBUSY, ETXTBSY); code = STD_ERR_BUSY
            case (EINVAL, ENAMETOOLONG); code = STD_ERR_ARGUMENT
            case default; code = STD_ERR_IO
            end select
        end if
    end function host_error_code

    subroutine host_error_text(number, text)
        integer(c_int), intent(in) :: number
        character(len=:), allocatable, intent(out) :: text
        character(kind=c_char), pointer :: bytes(:)
        integer :: n
        call c_f_pointer(c_strerror(number), bytes, [256])
        text = ''
        do n = 1, 256
            if (bytes(n) == c_null_char) exit
            text = text // bytes(n)
        end do
    end subroutine host_error_text

    subroutine host_temporary_folder(path)
        character(len=:), allocatable, intent(out) :: path
        integer :: n
        call get_environment_variable('TMPDIR', length=n)
        if (n == 0) then
            path = '/tmp'
            return
        end if
        allocate (character(len=n) :: path)
        call get_environment_variable('TMPDIR', path)
    end subroutine host_temporary_folder

#endif
#endif
end module fortstd_host_posix
