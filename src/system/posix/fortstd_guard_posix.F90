module fortstd_guard_posix
#ifndef FORTSTD_WINDOWS
#ifndef FORTSTD_WEB
#ifdef FORTSTD_POSIX
    !! Ends the programs of a caller that has ended itself, however that
    !! happened. A small process, the guard, waits at a pipe whose other end
    !! only the caller holds. It starts with the first program and keeps the
    !! chosen files open, with their locks, until those programs have ended.
    use iso_c_binding
    use iso_fortran_env, only: int64
    use fortstd_family_posix, only: family_kill, session_end, is_there
    use fortstd_host_posix, only: last_error
    use fortstd_system, only: time_sleep
    use fortstd_pipe_posix, only: make_pipe, close_fd, keep_from_waiting
    ! One of the two has contents, as in fortstd_parallel.
    use fortstd_threads_posix
    use fortstd_threads_none
    implicit none
    private

    public :: guard_add, guard_remove, guard_hold, guard_let_go

    integer(c_int), parameter :: EINTR = 4
    integer(c_int), parameter :: ALONE = 1, GROUP = 2, ENDED = 3, LET_GO = 4, RETIRED = 5
#ifdef FORTSTD_LINUX
    integer(c_int), parameter :: SIG_SETMASK = 2
    integer(c_long), parameter :: SYS_CLOSE_RANGE = 436
#endif
#ifdef FORTSTD_MACOS
    integer(c_int), parameter :: SIG_SETMASK = 3
#endif

    integer(int64), target, save :: lock(16) = LOCK_START   ! of what follows
    integer(c_int), save :: pipe(2) = -1        ! read by the guard, written by its caller
    integer(c_int), save :: caller = -1
    integer(c_int), allocatable, save :: programs(:, :)     ! number and ALONE or GROUP
    integer(c_int), allocatable, save :: held(:)            ! open files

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

#endif

#ifdef FORTSTD_MACOS
        function c_table_size() bind(C, name='getdtablesize') result(n)
            import :: c_int
            integer(c_int) :: n
        end function c_table_size

#endif
    end interface

contains

    integer(c_int) function guard_add(pid, with_group) result(e)
        integer(c_int), intent(in) :: pid
        logical, intent(in) :: with_group
        integer(c_int) :: what
        what = merge(GROUP, ALONE, with_group)
        e = 0
        call host_lock_take(lock)
        call check_caller()
        if (caller == -1) e = guard_start()
        if (e == 0) then
            call tell(pid, what)
            call note(pid, what)
        end if
        call host_lock_give(lock)
    end function guard_add

    subroutine guard_remove(pid)
        !! To be called while the number still belongs to the program.
        integer(c_int), intent(in) :: pid
        call host_lock_take(lock)
        call check_caller()
        if (caller /= -1) then
            call tell(pid, ENDED)
            call note(pid, ENDED)
        end if
        call host_lock_give(lock)
    end subroutine guard_remove

    integer(c_int) function guard_hold(file) result(e)
        !! The guard has the files that were open when it started, so a new one
        !! takes over.
        integer(int64), intent(in) :: file
        integer(c_int) :: old
        call host_lock_take(lock)
        call check_caller()
        held = [held, int(file, c_int)]
        old = pipe(2)
        pipe(2) = -1
        e = guard_start()
        if (e /= 0) then
            held = held(:size(held) - 1)
            pipe(2) = old
        else if (old /= -1) then
            call tell(0_c_int, RETIRED, old)
            call close_fd(old)
        end if
        call host_lock_give(lock)
    end function guard_hold

    integer(c_int) function guard_let_go(file) result(e)
        integer(int64), intent(in) :: file
        e = 0
        call host_lock_take(lock)
        call check_caller()
        held = pack(held, held /= int(file, c_int))
        if (caller /= -1) call tell(int(file, c_int), LET_GO)
        call host_lock_give(lock)
    end function guard_let_go

    subroutine check_caller()
        !! After a fork by foreign code the guard belongs to another process,
        !! and so do the programs and the files it holds.
        if (caller == c_getpid()) return
        caller = -1
        call close_fd(pipe(1))
        call close_fd(pipe(2))
        if (allocated(programs)) deallocate (programs, held)
        allocate (programs(2, 0), held(0))
    end subroutine check_caller

    subroutine tell(number, what, to)
        integer(c_int), intent(in) :: number, what
        integer(c_int), intent(in), optional :: to
        integer(c_int), target :: message(2)
        integer(c_int) :: fd
        integer(c_size_t) :: done
        message = [number, what]
        fd = pipe(2)
        if (present(to)) fd = to
        done = c_write(fd, c_loc(message), 8_c_size_t)
    end subroutine tell

    subroutine note(pid, what)
        !! Adds a program to the list or removes it.
        integer(c_int), intent(in) :: pid, what
        integer(c_int), allocatable :: rest(:, :)
        integer :: n, k
        n = 0
        allocate (rest(2, size(programs, 2) + 1))
        do k = 1, size(programs, 2)
            if (programs(1, k) == pid) cycle
            n = n + 1
            rest(:, n) = programs(:, k)
        end do
        if (what /= ENDED) then
            n = n + 1
            rest(:, n) = [pid, what]
        end if
        programs = rest(:, :n)
    end subroutine note

    integer(c_int) function guard_start() result(e)
        integer(c_int64_t) :: all_signals(16), before(16)
        integer(c_int) :: pid, rc, fds(2), before_this
        before_this = pipe(1)
        e = make_pipe(fds)
        if (e /= 0) return
        pipe = fds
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
        if (e /= 0) then
            call close_fd(pipe(1))
            call close_fd(pipe(2))
            pipe(1) = before_this
        else
            call close_fd(before_this)
            caller = c_getpid()
        end if
    end function guard_start

    ! The guard. See fortstd_family_posix for what it may do.

    subroutine guard_run()
        integer(c_int), target :: messages(2, 512)
        integer(c_int), allocatable :: killed(:), family(:)
        integer(c_int) :: rc
        integer(c_size_t) :: got
        integer :: k
        logical :: ended
        rc = c_setsid()
        rc = c_dup2(pipe(1), 0_c_int)
        call close_others()
        do
            got = c_read(0_c_int, c_loc(messages), 4096_c_size_t)
            if (got < 0) then
                if (last_error() == EINTR) cycle
            end if
            if (got <= 0) exit
            do k = 1, int(got / 8)
                select case (messages(2, k))
                case (RETIRED); call c_exit(0_c_int)
                case (LET_GO); rc = c_close(messages(1, k))
                case default; call note(messages(1, k), messages(2, k))
                end select
            end do
        end do
        allocate (killed(0))
        do k = 1, size(programs, 2)
            call family_kill(programs(1, k), family)
            killed = [killed, family]
        end do
        ! Whoever waits for a lock that is held here relies on their end.
        do
            ended = .true.
            do k = 1, size(programs, 2)
                if (programs(2, k) == GROUP) then
                    call session_end(programs(1, k), .false., ended)
                    if (.not. ended) exit
                end if
            end do
            killed = pack(killed, [(is_there(killed(k)), k = 1, size(killed))])
            if (ended .and. size(killed) == 0) exit
            call time_sleep(1000000_int64)
        end do
        call c_exit(0_c_int)
    end subroutine guard_run

    subroutine close_others()
        !! Otherwise a reader of the caller's output would wait for the guard.
        integer(c_int) :: fd, last, rc
#ifdef FORTSTD_LINUX
        last = 65535
        if (size(held) == 0) then
            if (c_syscall(SYS_CLOSE_RANGE, 1_c_long, 2147483647_c_long, 0_c_long) == 0) return
        else if (c_syscall(SYS_CLOSE_RANGE, maxval(held) + 1_c_long, 2147483647_c_long, 0_c_long) == 0) then
            last = maxval(held)
        end if
#endif
#ifdef FORTSTD_MACOS
        last = min(c_table_size(), 65535)
#endif
        do fd = 1, last
            if (.not. any(held == fd)) rc = c_close(fd)
        end do
    end subroutine close_others
#endif
#endif
#endif
end module fortstd_guard_posix
