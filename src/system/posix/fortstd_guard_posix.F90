module fortstd_guard_posix
#ifndef FORTSTD_WINDOWS
#ifndef FORTSTD_WEB
#ifdef FORTSTD_POSIX
    !! Ends the programs of a caller that has ended itself, however that
    !! happened. A small process, the guard, waits at a pipe whose other end
    !! only the caller holds. It starts with the first program.
    use iso_c_binding
    use fortstd_host_posix, only: last_error
    use fortstd_pipe_posix, only: make_pipe, close_fd, keep_from_waiting
    implicit none
    private

    public :: guard_add, guard_remove

    integer(c_int), parameter :: EINTR = 4, SIGKILL = 9
    integer(c_int), parameter :: ALONE = 1, GROUP = 2, ENDED = 3
    integer, parameter :: LONGEST_LIST = 4096
#ifdef FORTSTD_LINUX
    integer(c_int), parameter :: SIGSTOP = 19, SIG_SETMASK = 2
    integer(c_long), parameter :: SYS_CLOSE_RANGE = 436
#endif
#ifdef FORTSTD_MACOS
    integer(c_int), parameter :: SIGSTOP = 17, SIG_SETMASK = 3
#endif

    integer(c_int), save :: pipe(2) = -1        ! read by the guard, written by its caller
    integer(c_int), save :: caller = -1

    interface
        function c_fork() bind(C, name='fork') result(pid)
            import :: c_int
            integer(c_int) :: pid
        end function c_fork

        function c_getpid() bind(C, name='getpid') result(pid)
            import :: c_int
            integer(c_int) :: pid
        end function c_getpid

        function c_setsid() bind(C, name='setsid') result(session)
            import :: c_int
            integer(c_int) :: session
        end function c_setsid

        subroutine c_exit(code) bind(C, name='_exit')
            import :: c_int
            integer(c_int), value :: code
        end subroutine c_exit

        function c_close(fd) bind(C, name='close') result(rc)
            import :: c_int
            integer(c_int), value :: fd
            integer(c_int) :: rc
        end function c_close

        function c_dup2(from, to) bind(C, name='dup2') result(fd)
            import :: c_int
            integer(c_int), value :: from, to
            integer(c_int) :: fd
        end function c_dup2

        function c_read(fd, buffer, n) bind(C, name='read') result(got)
            import :: c_int, c_size_t, c_ptr
            integer(c_int), value :: fd
            type(c_ptr), value :: buffer
            integer(c_size_t), value :: n
            integer(c_size_t) :: got
        end function c_read

        function c_write(fd, buffer, n) bind(C, name='write') result(done)
            import :: c_int, c_size_t, c_ptr
            integer(c_int), value :: fd
            type(c_ptr), value :: buffer
            integer(c_size_t), value :: n
            integer(c_size_t) :: done
        end function c_write

        function c_kill(pid, number) bind(C, name='kill') result(rc)
            import :: c_int
            integer(c_int), value :: pid, number
            integer(c_int) :: rc
        end function c_kill

        function c_sigfillset(signals) bind(C, name='sigfillset') result(rc)
            import :: c_int, c_int64_t
            integer(c_int64_t), intent(inout) :: signals(*)
            integer(c_int) :: rc
        end function c_sigfillset

        function c_sigmask(how, signals, old) bind(C, name='pthread_sigmask') result(rc)
            import :: c_int, c_int64_t
            integer(c_int), value :: how
            integer(c_int64_t), intent(in) :: signals(*)
            integer(c_int64_t), intent(inout) :: old(*)
            integer(c_int) :: rc
        end function c_sigmask

#ifdef FORTSTD_LINUX
        function c_syscall(number, a, b, c) bind(C, name='syscall') result(rc)
            import :: c_long
            integer(c_long), value :: number, a, b, c
            integer(c_long) :: rc
        end function c_syscall

        function c_open(path, flags, mode) bind(C, name='open') result(fd)
            import :: c_int, c_char
            character(kind=c_char), intent(in) :: path(*)
            integer(c_int), value :: flags, mode
            integer(c_int) :: fd
        end function c_open
#endif

#ifdef FORTSTD_MACOS
        function c_table_size() bind(C, name='getdtablesize') result(n)
            import :: c_int
            integer(c_int) :: n
        end function c_table_size

        function c_children(pid, children, size) bind(C, name='proc_listchildpids') result(n)
            import :: c_int
            integer(c_int), value :: pid, size
            integer(c_int), intent(out) :: children(*)
            integer(c_int) :: n
        end function c_children
#endif
    end interface

contains

    integer(c_int) function guard_add(pid, with_group) result(e)
        integer(c_int), intent(in) :: pid
        logical, intent(in) :: with_group
        e = 0
        !$omp critical (fortstd_guard)
        ! After a fork by foreign code the guard belongs to another process.
        if (caller /= c_getpid()) e = guard_start()
        if (e == 0) call tell(pid, merge(GROUP, ALONE, with_group))
        !$omp end critical (fortstd_guard)
    end function guard_add

    subroutine guard_remove(pid)
        !! To be called while the number still belongs to the program.
        integer(c_int), intent(in) :: pid
        !$omp critical (fortstd_guard)
        if (caller == c_getpid()) call tell(pid, ENDED)
        !$omp end critical (fortstd_guard)
    end subroutine guard_remove

    subroutine tell(pid, what)
        integer(c_int), intent(in) :: pid, what
        integer(c_int), target :: note(2)
        integer(c_size_t) :: done
        note = [pid, what]
        done = c_write(pipe(2), c_loc(note), 8_c_size_t)
    end subroutine tell

    integer(c_int) function guard_start() result(e)
        integer(c_int64_t) :: all_signals(16), before(16)
        integer(c_int) :: pid, rc
        call close_pipe()
        e = make_pipe(pipe)
        if (e /= 0) return
        ! The caller keeps the read end open too, so that writing to a guard
        ! that somebody stopped neither ends nor blocks the caller.
        call keep_from_waiting(pipe(2))
        rc = c_sigfillset(all_signals)
        before = 0
        rc = c_sigmask(SIG_SETMASK, all_signals, before)
        pid = c_fork()
        if (pid == 0) call guard_run()
        if (pid < 0) e = last_error()
        rc = c_sigmask(SIG_SETMASK, before, all_signals)
        if (e /= 0) call close_pipe()
        caller = c_getpid()
        if (e /= 0) caller = -1

    contains

        subroutine close_pipe()
            call close_fd(pipe(1))
            call close_fd(pipe(2))
        end subroutine close_pipe
    end function guard_start

    ! The guard. Another thread of the caller may have held any lock during the
    ! fork, so from here on nothing is allocated, read or written by Fortran.

    subroutine guard_run()
        integer(c_int) :: numbers(LONGEST_LIST), rc
        integer(c_int), target :: notes(2, 512)
        logical :: groups(LONGEST_LIST)
        integer(c_size_t) :: got
        integer :: n, k, j
        rc = c_setsid()
        rc = c_dup2(pipe(1), 0_c_int)
        call close_others()
        n = 0
        do
            got = c_read(0_c_int, c_loc(notes), 4096_c_size_t)
            if (got < 0) then
                if (last_error() == EINTR) cycle
            end if
            if (got <= 0) exit
            do k = 1, int(got / 8)
                if (notes(2, k) /= ENDED) then
                    if (n == LONGEST_LIST) cycle
                    n = n + 1
                    numbers(n) = notes(1, k)
                    groups(n) = notes(2, k) == GROUP
                    cycle
                end if
                do j = 1, n
                    if (numbers(j) /= notes(1, k)) cycle
                    numbers(j) = numbers(n)
                    groups(j) = groups(n)
                    n = n - 1
                    exit
                end do
            end do
        end do
        do k = 1, n
            call end_family(numbers(k), 0)
            if (groups(k)) rc = c_kill(-numbers(k), SIGKILL)
        end do
        call c_exit(0_c_int)
    end subroutine guard_run

    subroutine close_others()
        !! Otherwise a reader of the caller's output would wait for the guard.
        integer(c_int) :: fd, rc
#ifdef FORTSTD_LINUX
        if (c_syscall(SYS_CLOSE_RANGE, 1_c_long, 2147483647_c_long, 0_c_long) == 0) return
        do fd = 1, 65535
            rc = c_close(fd)
        end do
#endif
#ifdef FORTSTD_MACOS
        do fd = 1, min(c_table_size(), 65536)
            rc = c_close(fd)
        end do
#endif
    end subroutine close_others

    recursive subroutine end_family(pid, depth)
        !! Descendants can have a session of their own. Nobody in the family can
        !! start another process while it is collected.
        integer(c_int), intent(in) :: pid
        integer, intent(in) :: depth
        integer(c_int) :: children(256), rc
        integer :: n, k
        rc = c_kill(pid, SIGSTOP)
        if (rc /= 0) return
        call children_of(pid, children, n)
        if (depth < 64) then
            do k = 1, n
                call end_family(children(k), depth + 1)
            end do
        end if
        rc = c_kill(pid, SIGKILL)
    end subroutine end_family

    subroutine children_of(pid, children, n)
        integer(c_int), intent(in) :: pid
        integer(c_int), intent(out) :: children(256)
        integer, intent(out) :: n
#ifdef FORTSTD_LINUX
        character(kind=c_char), target :: path(64), text(4096)
        integer(c_size_t) :: got
        integer(c_int) :: fd, rc, child
        integer :: k, length
        length = 0
        call add('/proc/')
        call add_number(pid)
        call add('/task/')
        call add_number(pid)
        call add('/children' // c_null_char)
        n = 0
        fd = c_open(path, 0_c_int, 0_c_int)
        if (fd < 0) return
        got = c_read(fd, c_loc(text), 4096_c_size_t)
        rc = c_close(fd)
        child = 0
        do k = 1, int(got)
            if (text(k) >= '0' .and. text(k) <= '9') then
                child = 10 * child + ichar(text(k)) - ichar('0')
            else
                if (child > 0 .and. n < size(children)) then
                    n = n + 1
                    children(n) = child
                end if
                child = 0
            end if
        end do

    contains

        subroutine add(part)
            character(*), intent(in) :: part
            integer :: i
            do i = 1, len(part)
                path(length + i) = part(i:i)
            end do
            length = length + len(part)
        end subroutine add

        subroutine add_number(number)
            integer(c_int), intent(in) :: number
            integer(c_int) :: divisor
            divisor = 1
            do while (number / divisor >= 10)
                divisor = 10 * divisor
            end do
            do while (divisor > 0)
                call add(achar(ichar('0') + mod(number / divisor, 10_c_int)))
                divisor = divisor / 10
            end do
        end subroutine add_number
#endif
#ifdef FORTSTD_MACOS
        n = min(256, max(0, c_children(pid, children, 1024_c_int)))
#endif
    end subroutine children_of
#endif
#endif
#endif
end module fortstd_guard_posix
