module fortstd_program_posix
#ifndef FORTSTD_WINDOWS
#ifndef FORTSTD_WEB
#ifdef FORTSTD_POSIX
    !! Programs and waiting on Linux and macOS through their C library. Each
    !! function returns 0 or the error number of the system.
    use iso_c_binding
    use iso_fortran_env, only: int64
    use fortstd_program_types
    use fortstd_string, only: string_list_t
    use fortstd_system_types, only: NO_HANDLE
    use fortstd_host_posix, only: host_close, last_error
    use fortstd_pipe_posix, only: make_pipe, close_fd, keep_from_waiting, keep_private, write_at_end, duplicate, &
        pollfd_t, c_poll, milliseconds, POLLIN, POLLOUT
    use fortstd_network_posix, only: net_accept
    use fortstd_terminal_posix, only: term_create, term_set_size, term_resized
    use fortstd_terminal_types, only: terminal_size_t
    use fortstd_network_types, only: NET_LATE
#ifdef FORTSTD_LINUX
    use fortstd_box_posix, only: box_start, box_report
#endif
    use fortstd_guard_posix, only: guard_add, guard_remove, jobs_hold => guard_hold, jobs_let_go => guard_let_go
    use fortstd_family_posix, only: family_kill, session_end, BRIEF
    use fortstd_system, only: time_steady
    use fortstd_usage_posix, only: usage_add, own_peak
    use fortstd_watch_posix, only: watch_begin, watch_take, watch_end
    implicit none
    private

    public :: jobs_start, jobs_collect, jobs_stop, jobs_release, jobs_measure, jobs_hold, jobs_let_go, &
        jobs_environment, jobs_replace, jobs_resize
    public :: queue_make, queue_add, queue_take, queue_drop, queue_destroy, queue_signal
    public :: own_input

    integer, parameter :: READ_END = 1, WRITE_END = 2
    integer(c_int), parameter :: EPERM = 1, ESRCH = 3, EINTR = 4, EIO = 5, ECHILD = 10, EINVAL = 22, EPIPE = 32
    integer(c_int), parameter :: SIGHUP = 1, SIGKILL = 9, SIGPIPE = 13, SIGTERM = 15
    integer(c_int), parameter :: O_RDWR = 2
    integer(c_int), parameter :: SEEK_START = 0
    integer(c_int), parameter :: P_PID = 1, WNOHANG = 1, WEXITED = 4
    integer(c_short), parameter :: SPAWN_DEFAULTS = 4, SPAWN_MASK = 8
    integer, parameter :: BLOCK = 65536
#ifdef FORTSTD_LINUX
    integer(c_int), parameter :: EAGAIN = 11, WNOWAIT = int(z'1000000')
    integer(c_short), parameter :: SPAWN_SESSION = 128
    integer(c_long), parameter :: SYS_PIDFD_OPEN = 434
    integer(c_int), parameter :: SIG_BLOCK = 0, SIG_SETMASK = 2, SIGSTOP = 19
    integer(int64), parameter :: MEMORY_UNIT = 1024
#endif
#ifdef FORTSTD_MACOS
    integer(c_int), parameter :: EAGAIN = 35, WNOWAIT = 32
    integer(c_int), parameter :: SIGSTOP = 17
    integer(c_short), parameter :: SPAWN_SESSION = 1024, SPAWN_CLOSE_OTHERS = 16384, SPAWN_INSTEAD = 64
    integer(c_int16_t), parameter :: EVFILT_PROC = -5, EV_ADD = 1
    integer(c_int32_t), parameter :: NOTE_EXIT = -2147483647 - 1
    integer(int64), parameter :: MEMORY_UNIT = 1

    type, bind(C) :: kevent_t
        integer(c_intptr_t) :: ident
        integer(c_int16_t) :: filter, flags
        integer(c_int32_t) :: fflags
        integer(c_intptr_t) :: data
        type(c_ptr) :: udata
    end type kevent_t
#endif

    interface
        function c_spawn(pid, file, actions, attributes, arguments, environment) &
                bind(C, name='posix_spawn') result(e)
            import :: c_int, c_char, c_int64_t, c_ptr
            integer(c_int), intent(out) :: pid
            character(kind=c_char), intent(in) :: file(*)
            integer(c_int64_t), intent(in) :: actions(*), attributes(*)
            type(c_ptr), intent(in) :: arguments(*)
            type(c_ptr), value :: environment
            integer(c_int) :: e
        end function c_spawn

        function c_execve(file, arguments, environment) bind(C, name='execve') result(rc)
            import :: c_int, c_char, c_ptr
            character(kind=c_char), intent(in) :: file(*)
            type(c_ptr), intent(in) :: arguments(*)
            type(c_ptr), value :: environment
            integer(c_int) :: rc
        end function c_execve

        function c_actions_init(actions) bind(C, name='posix_spawn_file_actions_init') result(e)
            import :: c_int, c_int64_t
            integer(c_int64_t), intent(inout) :: actions(*)
            integer(c_int) :: e
        end function c_actions_init

        function c_actions_destroy(actions) bind(C, name='posix_spawn_file_actions_destroy') result(e)
            import :: c_int, c_int64_t
            integer(c_int64_t), intent(inout) :: actions(*)
            integer(c_int) :: e
        end function c_actions_destroy

        function c_actions_dup2(actions, from, to) bind(C, name='posix_spawn_file_actions_adddup2') &
                result(e)
            import :: c_int, c_int64_t
            integer(c_int64_t), intent(inout) :: actions(*)
            integer(c_int), value :: from, to
            integer(c_int) :: e
        end function c_actions_dup2

        function c_actions_open(actions, fd, path, flags, mode) &
                bind(C, name='posix_spawn_file_actions_addopen') result(e)
            import :: c_int, c_int64_t, c_char
            integer(c_int64_t), intent(inout) :: actions(*)
            integer(c_int), value :: fd, flags, mode
            character(kind=c_char), intent(in) :: path(*)
            integer(c_int) :: e
        end function c_actions_open

        function c_actions_folder(actions, fd) bind(C, name='posix_spawn_file_actions_addfchdir_np') &
                result(e)
            import :: c_int, c_int64_t
            integer(c_int64_t), intent(inout) :: actions(*)
            integer(c_int), value :: fd
            integer(c_int) :: e
        end function c_actions_folder

        function c_attributes_init(attributes) bind(C, name='posix_spawnattr_init') result(e)
            import :: c_int, c_int64_t
            integer(c_int64_t), intent(inout) :: attributes(*)
            integer(c_int) :: e
        end function c_attributes_init

        function c_attributes_destroy(attributes) bind(C, name='posix_spawnattr_destroy') result(e)
            import :: c_int, c_int64_t
            integer(c_int64_t), intent(inout) :: attributes(*)
            integer(c_int) :: e
        end function c_attributes_destroy

        function c_attributes_flags(attributes, flags) bind(C, name='posix_spawnattr_setflags') result(e)
            import :: c_int, c_int64_t, c_short
            integer(c_int64_t), intent(inout) :: attributes(*)
            integer(c_short), value :: flags
            integer(c_int) :: e
        end function c_attributes_flags

        function c_attributes_defaults(attributes, signals) &
                bind(C, name='posix_spawnattr_setsigdefault') result(e)
            import :: c_int, c_int64_t
            integer(c_int64_t), intent(inout) :: attributes(*)
            integer(c_int64_t), intent(in) :: signals(*)
            integer(c_int) :: e
        end function c_attributes_defaults

        function c_attributes_mask(attributes, signals) bind(C, name='posix_spawnattr_setsigmask') &
                result(e)
            import :: c_int, c_int64_t
            integer(c_int64_t), intent(inout) :: attributes(*)
            integer(c_int64_t), intent(in) :: signals(*)
            integer(c_int) :: e
        end function c_attributes_mask

        function c_sigfillset(signals) bind(C, name='sigfillset') result(rc)
            import :: c_int, c_int64_t
            integer(c_int64_t), intent(inout) :: signals(*)
            integer(c_int) :: rc
        end function c_sigfillset

        function c_sigemptyset(signals) bind(C, name='sigemptyset') result(rc)
            import :: c_int, c_int64_t
            integer(c_int64_t), intent(inout) :: signals(*)
            integer(c_int) :: rc
        end function c_sigemptyset

        function c_sigdelset(signals, number) bind(C, name='sigdelset') result(rc)
            import :: c_int, c_int64_t
            integer(c_int64_t), intent(inout) :: signals(*)
            integer(c_int), value :: number
            integer(c_int) :: rc
        end function c_sigdelset

        function c_kill(pid, number) bind(C, name='kill') result(rc)
            import :: c_int
            integer(c_int), value :: pid, number
            integer(c_int) :: rc
        end function c_kill

        function c_waitid(kind, id, info, options) bind(C, name='waitid') result(rc)
            import :: c_int
            integer(c_int), value :: kind, id, options
            integer(c_int), intent(inout) :: info(*)
            integer(c_int) :: rc
        end function c_waitid

        function c_wait4(pid, status, options, usage) bind(C, name='wait4') result(rc)
            import :: c_int, c_int64_t
            integer(c_int), value :: pid, options
            integer(c_int), intent(out) :: status
            integer(c_int64_t), intent(inout) :: usage(*)
            integer(c_int) :: rc
        end function c_wait4

        function c_read(fd, buffer, n) bind(C, name='read') result(got)
            import :: c_int, c_char, c_size_t
            integer(c_int), value :: fd
            character(kind=c_char), intent(inout) :: buffer(*)
            integer(c_size_t), value :: n
            integer(c_size_t) :: got
        end function c_read

        function c_write(fd, buffer, n) bind(C, name='write') result(done)
            import :: c_int, c_char, c_size_t
            integer(c_int), value :: fd
            character(kind=c_char), intent(in) :: buffer(*)
            integer(c_size_t), value :: n
            integer(c_size_t) :: done
        end function c_write

        function c_lseek(fd, offset, from) bind(C, name='lseek') result(position)
            import :: c_int, c_int64_t
            integer(c_int), value :: fd, from
            integer(c_int64_t), value :: offset
            integer(c_int64_t) :: position
        end function c_lseek

        function c_strlen(text) bind(C, name='strlen') result(n)
            import :: c_ptr, c_size_t
            type(c_ptr), value :: text
            integer(c_size_t) :: n
        end function c_strlen

#ifdef FORTSTD_LINUX
        ! LFortran wants one form of it in all modules.
        function c_syscall(number, a, b, c) bind(C, name='syscall') result(rc)
            import :: c_long
            integer(c_long), value :: number, a, b, c
            integer(c_long) :: rc
        end function c_syscall

        ! A variable of the C library. Only its address is taken, since a
        ! Fortran declaration of it as a variable would create a second one.
        subroutine c_environ() bind(C, name='environ')
        end subroutine c_environ

        function c_sigaddset(signals, number) bind(C, name='sigaddset') result(rc)
            import :: c_int, c_int64_t
            integer(c_int64_t), intent(inout) :: signals(*)
            integer(c_int), value :: number
            integer(c_int) :: rc
        end function c_sigaddset

        function c_sigismember(signals, number) bind(C, name='sigismember') result(rc)
            import :: c_int, c_int64_t
            integer(c_int64_t), intent(in) :: signals(*)
            integer(c_int), value :: number
            integer(c_int) :: rc
        end function c_sigismember

        function c_sigpending(signals) bind(C, name='sigpending') result(rc)
            import :: c_int, c_int64_t
            integer(c_int64_t), intent(inout) :: signals(*)
            integer(c_int) :: rc
        end function c_sigpending

        function c_sigprocmask(how, signals, old) bind(C, name='sigprocmask') result(rc)
            import :: c_int, c_int64_t
            integer(c_int), value :: how
            integer(c_int64_t), intent(in) :: signals(*)
            integer(c_int64_t), intent(inout) :: old(*)
            integer(c_int) :: rc
        end function c_sigprocmask

        function c_sigtimedwait(signals, info, limit) bind(C, name='sigtimedwait') result(rc)
            import :: c_int, c_int64_t, c_ptr
            integer(c_int64_t), intent(in) :: signals(*), limit(2)
            type(c_ptr), value :: info
            integer(c_int) :: rc
        end function c_sigtimedwait
#endif

#ifdef FORTSTD_MACOS
        ! declared as in fortstd_guard_posix
        function c_fork() bind(C, name='fork') result(pid)
            import :: c_int
            integer(c_int) :: pid
        end function c_fork

        function c_setsid() bind(C, name='setsid') result(session)
            import :: c_int
            integer(c_int) :: session
        end function c_setsid

        subroutine c_exit(code) bind(C, name='_exit')
            import :: c_int
            integer(c_int), value :: code
        end subroutine c_exit

        function c_open(path, flags, mode) bind(C, name='open') result(fd)
            import :: c_int, c_char
            character(kind=c_char), intent(in) :: path(*)
            integer(c_int), value :: flags, mode
            integer(c_int) :: fd
        end function c_open

        function c_actions_inherit(actions, fd) bind(C, name='posix_spawn_file_actions_addinherit_np') &
                result(e)
            import :: c_int, c_int64_t
            integer(c_int64_t), intent(inout) :: actions(*)
            integer(c_int), value :: fd
            integer(c_int) :: e
        end function c_actions_inherit

        function c_get_environ() bind(C, name='_NSGetEnviron') result(p)
            import :: c_ptr
            type(c_ptr) :: p
        end function c_get_environ

        function c_kqueue() bind(C, name='kqueue') result(fd)
            import :: c_int
            integer(c_int) :: fd
        end function c_kqueue

        function c_kevent(fd, changes, n_changes, events, n_events, limit) bind(C, name='kevent') &
                result(rc)
            import :: c_int, c_ptr, kevent_t
            integer(c_int), value :: fd, n_changes, n_events
            type(kevent_t), intent(in) :: changes(*)
            type(c_ptr), value :: events, limit
            integer(c_int) :: rc
        end function c_kevent
#endif
    end interface

contains

    subroutine keep(e, result)
        !! The first error wins.
        integer(c_int), intent(inout) :: e
        integer(c_int), intent(in) :: result
        if (e == 0) e = result
    end subroutine keep

    ! programs

    subroutine list_of_pointers(texts, first, buffer, pointers)
        !! The strings one after the other, each with a final NUL, and the
        !! array of their addresses with a final null pointer.
        type(string_list_t), intent(in) :: texts
        character(*), intent(in), optional :: first
        character(kind=c_char), allocatable, target, intent(out) :: buffer(:)
        type(c_ptr), allocatable, target, intent(out) :: pointers(:)
        integer :: k, at, extra
        integer(int64) :: total
        extra = 0
        total = 0
        if (present(first)) then
            extra = 1
            total = len(first) + 1
        end if
        do k = 1, texts%n
            total = total + len(texts%items(k)%s) + 1
        end do
        allocate (buffer(max(1_int64, total)), pointers(texts%n + extra + 1))
        at = 1
        if (present(first)) call add(first, 1)
        do k = 1, texts%n
            call add(texts%items(k)%s, k + extra)
        end do
        pointers(size(pointers)) = c_null_ptr
    contains
        subroutine add(text, slot)
            character(*), intent(in) :: text
            integer, intent(in) :: slot
            integer :: i
            pointers(slot) = c_loc(buffer(at))
            do i = 1, len(text)
                buffer(at) = text(i:i)
                at = at + 1
            end do
            buffer(at) = c_null_char
            at = at + 1
        end subroutine add
    end subroutine list_of_pointers

    type(c_ptr) function own_environment() result(list)
        type(c_ptr), pointer :: variable
#ifdef FORTSTD_LINUX
        call c_f_pointer(transfer(c_funloc(c_environ), c_null_ptr), variable)
#endif
#ifdef FORTSTD_MACOS
        call c_f_pointer(c_get_environ(), variable)
#endif
        list = variable
    end function own_environment

    subroutine jobs_environment(list)
        type(string_list_t), intent(out) :: list
        type(c_ptr), pointer :: entries(:)
        character(kind=c_char), pointer :: letters(:)
        character(len=:), allocatable :: text
        type(c_ptr) :: whole, entry
        integer :: k, i
        whole = own_environment()
        if (.not. c_associated(whole)) return
        k = 1
        do
            call c_f_pointer(whole, entries, [k])
            entry = entries(k)
            if (.not. c_associated(entry)) exit
            call c_f_pointer(entry, letters, [c_strlen(entry)])
            allocate (character(len=size(letters)) :: text)
            do i = 1, size(letters)
                text(i:i) = letters(i)
            end do
            call list%push(text)
            deallocate (text)
            k = k + 1
        end do
    end subroutine jobs_environment

    integer(c_int) function jobs_start(job, run) result(e)
        type(job_t), intent(in) :: job
        type(program_t), intent(inout) :: run
        integer(c_int64_t) :: actions(64), attributes(64), signals(16), none(16)
        character(kind=c_char), allocatable, target :: argument_text(:), environment_text(:)
        type(c_ptr), allocatable, target :: arguments(:), environment(:)
        type(c_ptr) :: passed
        character(len=:), allocatable :: terminal_name
        integer(c_int) :: ends(2, 3), pid, rc, terminal, given
        integer(c_short) :: flags

        ends = -1
        terminal = -1
        given = -1
        e = 0
        if (allocated(job%new_terminal)) then
            e = term_create(job%new_terminal, terminal, given, terminal_name)
            if (e == 0) then
                ends(WRITE_END, 1) = duplicate(terminal)
                ends(READ_END, 2) = duplicate(terminal)
                if (min(ends(WRITE_END, 1), ends(READ_END, 2)) < 0) e = last_error()
            end if
        else
            if (job%input%kind == STREAM_PIPE) call keep(e, make_pipe(ends(:, 1)))
            if (job%output%kind == STREAM_PIPE) call keep(e, make_pipe(ends(:, 2)))
            if (job%error%kind == STREAM_PIPE) call keep(e, make_pipe(ends(:, 3)))
        end if
        if (e /= 0) then
            call close_all()
            return
        end if

        if (allocated(job%name)) then
            call list_of_pointers(job%arguments, job%name, argument_text, arguments)
        else
            call list_of_pointers(job%arguments, job%program, argument_text, arguments)
        end if
        passed = own_environment()
        if (allocated(job%environment)) then
            call list_of_pointers(job%environment, buffer=environment_text, pointers=environment)
            passed = c_loc(environment(1))
        end if
#ifdef FORTSTD_LINUX
        if (allocated(job%root)) then
            call start_with_root()
            return
        end if
#endif
        actions = 0
        attributes = 0
        rc = c_actions_init(actions)
        rc = c_attributes_init(attributes)
        if (allocated(job%new_terminal)) then
            ! The first terminal that the first program of a session opens
            ! becomes that of the session.
            call keep(e, c_actions_open(actions, 0_c_int, terminal_name // c_null_char, O_RDWR, 0_c_int))
            call keep(e, c_actions_dup2(actions, 0_c_int, 1_c_int))
            call keep(e, c_actions_dup2(actions, 0_c_int, 2_c_int))
        else
            call lead(job%input, 0_c_int, ends(READ_END, 1))
            call lead(job%output, 1_c_int, ends(WRITE_END, 2))
            call lead(job%error, 2_c_int, ends(WRITE_END, 3))
        end if
        if (job%folder%handle /= NO_HANDLE) &
            call keep(e, c_actions_folder(actions, int(job%folder%handle, c_int)))

        ! The caller may have changed the handling of signals.
        rc = c_sigfillset(signals)
        rc = c_sigdelset(signals, SIGKILL)
        rc = c_sigdelset(signals, SIGSTOP)
        rc = c_sigemptyset(none)
        call keep(e, c_attributes_defaults(attributes, signals))
        call keep(e, c_attributes_mask(attributes, none))
        flags = ior(SPAWN_DEFAULTS, SPAWN_MASK)
        ! In a session of its own a question for a password fails instead of
        ! stopping at the caller's terminal, and one signal reaches descendants.
        if (.not. job%terminal) flags = ior(flags, SPAWN_SESSION)
#ifdef FORTSTD_MACOS
        flags = ior(flags, SPAWN_CLOSE_OTHERS)
#endif
#ifdef FORTSTD_MACOS
        if (terminal >= 0) flags = ior(iand(flags, not(SPAWN_SESSION)), SPAWN_INSTEAD)
#endif
        call keep(e, c_attributes_flags(attributes, flags))

        run%started = time_steady()
#ifdef FORTSTD_MACOS
        if (e == 0 .and. terminal >= 0) then
            e = spawn_in_terminal(pid, job%program // c_null_char, terminal_name // c_null_char, actions, &
                attributes, arguments, passed)
        else if (e == 0) then
            e = c_spawn(pid, job%program // c_null_char, actions, attributes, arguments, passed)
        end if
#else
        if (e == 0) e = c_spawn(pid, job%program // c_null_char, actions, attributes, arguments, passed)
#endif
        rc = c_actions_destroy(actions)
        rc = c_attributes_destroy(attributes)
        if (e /= 0) then
            call close_all()
            return
        end if

        if (.not. job%terminal) run%group = pid
        run%leave_descendants = job%leave_descendants
        call take_ends()
        e = end_alert(pid, run%alert)
        if (e == 0 .and. .not. job%leave_descendants) e = guard_add(pid, .not. job%terminal)
        if (e /= 0) then
            rc = c_kill(merge(pid, -pid, job%terminal), SIGKILL)
            rc = c_wait4(pid, rc, 0_c_int, signals)
            call jobs_release(run)
        end if

    contains

        subroutine take_ends()
            !! The caller keeps its ends of the pipes.
            integer :: k
            call close_fd(ends(READ_END, 1))
            call close_fd(ends(WRITE_END, 2))
            call close_fd(ends(WRITE_END, 3))
            call close_fd(given)
            run%handle = pid
            run%terminal = terminal
            run%input%handle = ends(WRITE_END, 1)
            run%output%handle = ends(READ_END, 2)
            run%error%handle = ends(READ_END, 3)
            do k = 1, 3
                rc = maxval(ends(:, k))
                if (rc >= 0) call keep_from_waiting(rc)
            end do
        end subroutine take_ends

#ifdef FORTSTD_LINUX
        subroutine start_with_root()
            integer(c_int) :: streams(3), report, control
            character(len=:), allocatable :: inside
            streams = [source_of(job%input, 0_c_int, ends(READ_END, 1)), &
                source_of(job%output, 1_c_int, ends(WRITE_END, 2)), &
                source_of(job%error, 2_c_int, ends(WRITE_END, 3))]
            if (job%error%kind == STREAM_OUTPUT) streams(3) = streams(2)
            inside = ''
            if (allocated(job%root_folder)) inside = job%root_folder
            run%started = time_steady()
            e = box_start(job%program, job%root, inside, c_loc(arguments(1)), passed, streams, pid, &
                report, control)
            if (e /= 0) then
                call close_all()
                return
            end if
            run%report = report
            run%control = control
            call take_ends()
            e = end_alert(pid, run%alert)
            if (e == 0) return
            call close_fd(control)
            rc = c_wait4(pid, rc, 0_c_int, signals)
            call jobs_release(run)
        end subroutine start_with_root

        integer(c_int) function source_of(stream, own, end) result(fd)
            type(stream_t), intent(in) :: stream
            integer(c_int), intent(in) :: own, end
            integer(c_int64_t) :: position
            fd = -1
            select case (stream%kind)
            case (STREAM_PIPE)
                fd = end
            case (STREAM_SAME)
                fd = own
            case (STREAM_FILE)
                fd = int(stream%file%handle, c_int)
                if (stream%append) then
                    call write_at_end(fd)
                else
                    position = c_lseek(fd, 0_c_int64_t, SEEK_START)
                end if
            end select
        end function source_of
#endif

        subroutine close_all()
            integer :: i, j
            call close_fd(terminal)
            call close_fd(given)
            do j = 1, 3
                do i = 1, 2
                    call close_fd(ends(i, j))
                end do
            end do
        end subroutine close_all

        subroutine lead(stream, fd, end)
            type(stream_t), intent(in) :: stream
            integer(c_int), intent(in) :: fd, end
            integer(c_int64_t) :: position
            select case (stream%kind)
            case (STREAM_PIPE)
                call keep(e, c_actions_dup2(actions, end, fd))
            case (STREAM_FILE)
                if (stream%append) then
                    call write_at_end(int(stream%file%handle, c_int))
                else
                    position = c_lseek(int(stream%file%handle, c_int), 0_c_int64_t, SEEK_START)
                end if
                call keep(e, c_actions_dup2(actions, int(stream%file%handle, c_int), fd))
            case (STREAM_OUTPUT)
                call keep(e, c_actions_dup2(actions, 1_c_int, fd))
            case (STREAM_SAME)
#ifdef FORTSTD_MACOS
                call keep(e, c_actions_inherit(actions, fd))
#endif
            case default
                call keep(e, c_actions_open(actions, fd, '/dev/null' // c_null_char, O_RDWR, 0_c_int))
            end select
        end subroutine lead
    end function jobs_start

#ifdef FORTSTD_MACOS
    integer(c_int) function spawn_in_terminal(pid, program, terminal, actions, attributes, arguments, &
            environment) result(e)
        !! macOS makes a terminal that of a session only if a running program of
        !! the session opens it. So a copy of the caller does that and then
        !! becomes the program. It calls the C library only, since another
        !! thread may have held a lock of the Fortran library.
        integer(c_int), intent(out) :: pid
        character(kind=c_char), intent(in) :: program(*), terminal(*)
        integer(c_int64_t), intent(in) :: actions(*), attributes(*)
        type(c_ptr), intent(in) :: arguments(*)
        type(c_ptr), intent(in) :: environment
        integer(c_int) :: failed(2), other, code
        character(kind=c_char) :: answer(4)
        integer(c_int64_t) :: unused(18)
        integer(c_size_t) :: n
        pid = -1
        e = make_pipe(failed)
        if (e /= 0) return
        pid = c_fork()
        if (pid < 0) e = last_error()
        if (pid == 0) then
            code = 0
            if (c_setsid() < 0) code = last_error()
            if (code == 0) then
                if (c_open(terminal, O_RDWR, 0_c_int) < 0) code = last_error()
            end if
            if (code == 0) code = c_spawn(other, program, actions, attributes, arguments, environment)
            n = c_write(failed(WRITE_END), transfer(code, answer), 4_c_size_t)
            call c_exit(127_c_int)
        end if
        call close_fd(failed(WRITE_END))
        if (e == 0) then
            ! the end of the pipe without a number: it has become the program
            do
                n = c_read(failed(READ_END), answer, 4_c_size_t)
                if (n >= 0) exit
                if (last_error() /= EINTR) exit
            end do
            if (n == 4) then
                e = transfer(answer, e)
                n = c_wait4(pid, code, 0_c_int, unused)
            end if
        end if
        call close_fd(failed(READ_END))
    end function spawn_in_terminal
#endif

    integer(c_int) function end_alert(pid, alert) result(e)
        !! A descriptor that `poll` reports as readable once the program ended.
        integer(c_int), intent(in) :: pid
        integer(int64), intent(out) :: alert
#ifdef FORTSTD_LINUX
        alert = c_syscall(SYS_PIDFD_OPEN, int(pid, c_long), 0_c_long, 0_c_long)
        e = 0
        if (alert < 0) e = last_error()
#endif
#ifdef FORTSTD_MACOS
        type(kevent_t) :: change(1)
        integer(c_int) :: fd, rc
        alert = NO_HANDLE
        fd = c_kqueue()
        if (fd < 0) then
            e = last_error()
            return
        end if
        e = 0
        call keep_private(fd)
        change(1) = kevent_t(int(pid, c_intptr_t), EVFILT_PROC, EV_ADD, NOTE_EXIT, 0_c_intptr_t, c_null_ptr)
        if (c_kevent(fd, change, 1_c_int, c_null_ptr, 0_c_int, c_null_ptr) /= 0) then
            e = last_error()
            call close_fd(fd)
            if (e == ESRCH) e = 0       ! it has ended already, NO_HANDLE says so
        else
            alert = fd
        end if
#endif
        if (e /= 0) alert = NO_HANDLE
    end function end_alert

    integer(c_int) function jobs_collect(run, ended) result(e)
        !! The result, if the program has ended. Its number stays reserved
        !! until then, so that the signal cannot reach a stranger.
        type(program_t), intent(inout) :: run
        logical, intent(out) :: ended
        integer(c_int) :: info(32), pid, status, rc, options
        logical :: alone
#ifdef FORTSTD_MACOS
        type(pollfd_t) :: alert(1)
#endif
        integer(c_int64_t) :: usage(32)
        integer(int64), parameter :: LOW = 4294967295_int64
        ended = .false.
        e = 0
        pid = int(run%handle, c_int)
        info = 0
        options = ior(ior(WEXITED, WNOWAIT), WNOHANG)
#ifdef FORTSTD_MACOS
        ! The end is told a moment before there is a result, so wait then.
        if (run%alert /= NO_HANDLE) then
            alert(1)%fd = int(run%alert, c_int)
            alert(1)%events = POLLIN
            if (c_poll(alert, 1_c_long, 0_c_int) > 0) options = ior(WEXITED, WNOWAIT)
        end if
#endif
        do
            rc = c_waitid(P_PID, pid, info, options)
            if (rc == 0) exit
            e = last_error()
            if (e /= EINTR) return
            e = 0
        end do
#ifdef FORTSTD_LINUX
        if (info(1) == 0) return        ! signal number
#endif
#ifdef FORTSTD_MACOS
        if (info(4) == 0) return        ! process number
#endif
        if (.not. run%leave_descendants .and. run%report == NO_HANDLE) then
            if (run%group /= NO_HANDLE) call session_end(pid, time_steady() - run%started < BRIEF, alone)
            call guard_remove(pid)
        end if
        usage = 0
        do
            rc = c_wait4(pid, status, 0_c_int, usage)
            if (rc == pid) exit
            e = last_error()
            if (e /= EINTR) return
            e = 0
        end do
        ended = .true.
#ifdef FORTSTD_LINUX
        if (run%report /= NO_HANDLE) then
            call box_report(run%report, status, run%result%cpu_time, run%result%peak_memory, alone)
            if (.not. alone) run%result%cpu_time = run%usage%cpu_time
        end if
#endif
        if (iand(status, 127) == 0) then
            run%result%exit_code = iand(status / 256, 255)
        else
            run%result%exit_code = 128 + iand(status, 127)
            run%result%stopped = .true.
        end if
        if (run%report /= NO_HANDLE) then
            run%result%peak_memory = max(run%result%peak_memory, run%usage%peak_memory)
            return
        end if
        ! user and system time, each as seconds and microseconds
        run%result%cpu_time = (usage(1) + usage(3)) * 1000000000_int64 + &
            (iand(usage(2), LOW) + iand(usage(4), LOW)) * 1000_int64
        run%result%peak_memory = usage(5) * MEMORY_UNIT
        ! Linux counts the caller's memory for a program that it starts.
        if (run%result%peak_memory > own_peak()) then
            run%usage%peak_memory = max(run%result%peak_memory, run%usage%peak_memory)
        end if
        if (run%usage%peak_memory > 0) run%result%peak_memory = run%usage%peak_memory
    end function jobs_collect

    integer(c_int) function jobs_replace(job) result(e)
        type(job_t), intent(in) :: job
        character(kind=c_char), allocatable, target :: argument_text(:), environment_text(:)
        type(c_ptr), allocatable, target :: arguments(:), environment(:)
        type(c_ptr) :: passed
        call list_of_pointers(job%arguments, job%program, argument_text, arguments)
        passed = own_environment()
        if (allocated(job%environment)) then
            call list_of_pointers(job%environment, buffer=environment_text, pointers=environment)
            passed = c_loc(environment(1))
        end if
        e = c_execve(job%program // c_null_char, arguments, passed)
        e = last_error()
    end function jobs_replace

    integer(c_int) function jobs_stop(run, politely) result(e)
        type(program_t), intent(inout) :: run
        logical, intent(in) :: politely
        integer(c_int), allocatable :: family(:)
        integer(c_int) :: pid, number
        pid = int(run%handle, c_int)
        e = 0
        if (run%report /= NO_HANDLE) then
            ! its keeper sees the end of the pipe, stops everything and waits for it
            pid = int(run%control, c_int)
            call close_fd(pid)
            run%control = NO_HANDLE
            return
        end if
        if (.not. politely .and. .not. run%leave_descendants) call family_kill(pid, family)
        if (run%group /= NO_HANDLE) pid = -pid
        number = SIGKILL
        ! a shell ignores SIGTERM and ends with its terminal
        if (politely) number = merge(SIGHUP, SIGTERM, run%terminal /= NO_HANDLE)
        if (c_kill(pid, number) /= 0) e = last_error()
        ! macOS refuses a group that has only ended members
        if (e == ESRCH .or. e == EPERM) e = 0
    end function jobs_stop

    integer(c_int) function jobs_measure(run) result(e)
        type(program_t), intent(inout) :: run
        type(program_usage_t) :: now
        call usage_add(int(run%handle, c_int), 0, now)
        e = merge(0_c_int, ESRCH, now%user_time >= 0)
        if (e /= 0) return
        now%peak_memory = max(now%peak_memory, run%usage%peak_memory)
        now%written = max(now%written, run%usage%written)
        now%cpu_time = max(now%cpu_time, run%usage%cpu_time)
        now%sent = max(now%sent, run%usage%sent)
        run%usage = now
    end function jobs_measure

    integer(c_int) function jobs_resize(run, size) result(e)
        type(program_t), intent(in) :: run
        type(terminal_size_t), intent(in) :: size
        e = term_set_size(int(run%terminal, c_int), size)
    end function jobs_resize

    subroutine jobs_release(run)
        type(program_t), intent(inout) :: run
        integer(c_int) :: e
        if (run%terminal /= NO_HANDLE) e = host_close(run%terminal)
        run%terminal = NO_HANDLE
        if (run%alert /= NO_HANDLE) e = host_close(run%alert)
        run%alert = NO_HANDLE
        if (run%control /= NO_HANDLE) e = host_close(run%control)
        run%control = NO_HANDLE
        if (run%report /= NO_HANDLE) e = host_close(run%report)
        run%report = NO_HANDLE
    end subroutine jobs_release

    ! waiting

    integer(c_int) function queue_make(queue) result(e)
        type(queue_t), intent(inout) :: queue
        integer(c_int) :: fds(2), rc
        integer :: k
        e = make_pipe(fds)
        if (e /= 0) return
        do k = 1, 2
            call keep_from_waiting(fds(k))
        end do
        queue%handle = fds(READ_END)
        queue%waker = fds(WRITE_END)
    end function queue_make

    integer(c_int) function queue_add(queue, index) result(e)
        !! The source is in the list already, and `queue_take` looks there.
        type(queue_t), intent(inout) :: queue
        integer, intent(in) :: index
        integer(c_int) :: fds(2)
        e = 0
        if (queue%sources(index)%kind == SOURCE_FOLDER) then
            fds = -1
#ifdef FORTSTD_MACOS
            e = make_pipe(fds)
#endif
            if (e == 0) e = watch_begin(queue, index, fds)
            return
        end if
        if (queue%sources(index)%kind /= SOURCE_PROGRAM .and. &
            queue%sources(index)%handle == NO_HANDLE) e = EINVAL
    end function queue_add

    subroutine queue_drop(queue, index)
        type(queue_t), intent(inout) :: queue
        integer, intent(in) :: index
        if (queue%sources(index)%kind == SOURCE_FOLDER) call watch_end(queue, index)
        if (index <= queue%last) queue%last = queue%last - 1
        queue%sources(index:queue%n - 1) = queue%sources(index + 1:queue%n)
        queue%n = queue%n - 1
    end subroutine queue_drop

    subroutine queue_destroy(queue)
        type(queue_t), intent(inout) :: queue
        integer(c_int) :: e
        do while (queue%n > 0)
            call queue_drop(queue, queue%n)
        end do
        if (queue%watcher /= NO_HANDLE) e = host_close(queue%watcher)
        queue%watcher = NO_HANDLE
        if (queue%handle /= NO_HANDLE) e = host_close(queue%handle)
        if (queue%waker /= NO_HANDLE) e = host_close(queue%waker)
    end subroutine queue_destroy

    integer(c_int) function queue_signal(queue) result(e)
        !! May be called by any thread.
        type(queue_t), intent(in) :: queue
        e = 0
        if (c_write(int(queue%waker, c_int), '!', 1_c_size_t) < 0) e = last_error()
        if (e == EAGAIN) e = 0          ! many calls are waiting already
    end function queue_signal

    integer(c_int) function own_input(buffer, limit, got) result(e)
        !! Bytes from standard input, 0 at its end, -1 if none came within
        !! `limit` nanoseconds or earlier. A negative limit waits.
        character(kind=c_char), intent(inout) :: buffer(:)
        integer(int64), intent(in) :: limit
        integer(int64), intent(out) :: got
        type(pollfd_t) :: input(1)
        integer(c_int) :: rc
        got = -1
        input(1)%fd = 0
        input(1)%events = POLLIN
        rc = c_poll(input, 1_c_long, milliseconds(limit))
        if (rc > 0) got = c_read(0_c_int, buffer, size(buffer, kind=c_size_t))
        e = 0
        if (rc < 0 .or. (rc > 0 .and. got < 0)) e = last_error()
        if (e == EINTR) e = 0
    end function own_input

    integer(c_int) function queue_take(queue, limit, event) result(e)
        !! One completed operation, EVENT_NONE after `limit` nanoseconds or
        !! earlier. The sources take turns.
        type(queue_t), intent(inout) :: queue
        integer(int64), intent(in) :: limit
        type(event_t), intent(inout) :: event
        type(pollfd_t), allocatable :: fds(:)
        character(kind=c_char) :: buffer(BLOCK)
        integer(c_int) :: rc, wait
        integer(c_size_t) :: got
        integer :: k, step
        e = 0
        allocate (fds(0:queue%n))
        fds(0)%fd = int(queue%handle, c_int)
        fds(0)%events = POLLIN
        wait = milliseconds(limit)
        do k = 1, queue%n
            fds(k)%fd = int(queue%sources(k)%handle, c_int)
            fds(k)%events = merge(POLLOUT, POLLIN, queue%sources(k)%kind == SOURCE_WRITE)
            if (queue%sources(k)%handle == NO_HANDLE) wait = 0      ! a program that has ended
        end do
        rc = c_poll(fds, int(queue%n + 1, c_long), wait)
        if (rc < 0) then
            e = last_error()
            if (e == EINTR) e = 0
            return
        end if
        if (fds(0)%revents /= 0) then
            got = c_read(int(queue%handle, c_int), buffer, int(BLOCK, c_size_t))
            event%kind = EVENT_WOKEN
            return
        end if
        do step = 1, queue%n
            k = modulo(queue%last + step - 1, queue%n) + 1
            if (fds(k)%revents == 0 .and. queue%sources(k)%handle /= NO_HANDLE) cycle
            ! What the others had may be gone after this step.
            call advance(queue, k, buffer, event)
            return
        end do
    end function queue_take

    subroutine advance(queue, k, buffer, event)
        type(queue_t), intent(inout) :: queue
        integer, intent(in) :: k
        character(kind=c_char), intent(inout) :: buffer(BLOCK)
        type(event_t), intent(inout) :: event
        integer(c_size_t) :: n
        integer(c_int) :: fd, e
        integer :: i
        queue%last = k
        event%tag = queue%sources(k)%tag
        fd = int(queue%sources(k)%handle, c_int)
        select case (queue%sources(k)%kind)
        case (SOURCE_PROGRAM)
            event%kind = EVENT_ENDED
            call queue_drop(queue, k)
        case (SOURCE_FOLDER)
            n = c_read(fd, buffer, int(BLOCK, c_size_t))
            if (n > 0) then
                call watch_take(queue, k, buffer, int(n))
                do i = queue%n, 1, -1
                    if (queue%sources(i)%gone) call queue_drop(queue, i)
                end do
                return
            end if
            e = last_error()
            if (n < 0 .and. (e == EAGAIN .or. e == EINTR)) return
            event%status%system_error = e
            event%kind = EVENT_CLOSED
            call queue_drop(queue, k)
        case (SOURCE_ACCEPT)
            e = net_accept(queue%sources(k)%handle, 0_int64, event%connection%handle)
            if (e == NET_LATE) return           ! the other side has given up
            event%kind = EVENT_CONNECTED
            event%status%system_error = e
        case (SOURCE_RESIZE)
            call term_resized(fd)
            event%kind = EVENT_RESIZED
        case (SOURCE_READ, SOURCE_TERMINAL)
            n = c_read(fd, buffer, int(BLOCK, c_size_t))
            if (n > 0) then
                event%kind = EVENT_DATA
                allocate (character(len=n) :: event%text)
                do i = 1, int(n)
                    event%text(i:i) = buffer(i)
                end do
                return
            end if
            if (n < 0) then
                e = last_error()
                if (e == EAGAIN .or. e == EINTR) return
                ! so Linux tells the end of a terminal
                if (e /= EIO) event%status%system_error = e
            end if
            event%kind = EVENT_CLOSED
            call queue_drop(queue, k)
        case (SOURCE_WRITE)
            associate (source => queue%sources(k))
                n = min(len(source%text, int64) - source%done, int(BLOCK, int64))
                do i = 1, int(n)
                    buffer(i) = source%text(source%done + i:source%done + i)
                end do
                e = write_quietly(fd, buffer, n)
                source%done = source%done + n
                if (e == 0 .and. source%done < len(source%text, int64)) return
            end associate
            if (e == EAGAIN .or. e == EINTR) return
            event%kind = EVENT_WRITTEN
            if (e /= 0) then
                event%kind = EVENT_CLOSED
                if (e /= EPIPE) event%status%system_error = e
            end if
            call queue_drop(queue, k)
        end select
    end subroutine advance

    integer(c_int) function write_quietly(fd, buffer, n) result(e)
        !! Without the signal that ends the caller if nobody reads any more.
        integer(c_int), intent(in) :: fd
        character(kind=c_char), intent(in) :: buffer(*)
        integer(c_size_t), intent(inout) :: n
#ifdef FORTSTD_LINUX
        integer(c_int64_t) :: signals(16), old(16), pending(16)
        integer(c_int) :: rc
        logical :: was_pending
        rc = c_sigemptyset(pending)
        rc = c_sigpending(pending)
        was_pending = c_sigismember(pending, SIGPIPE) == 1
        rc = c_sigemptyset(signals)
        rc = c_sigaddset(signals, SIGPIPE)
        rc = c_sigprocmask(SIG_BLOCK, signals, old)
#endif
        e = 0
        n = c_write(fd, buffer, n)
        if (n < 0) then
            e = last_error()
            n = 0
        end if
#ifdef FORTSTD_LINUX
        if (e == EPIPE .and. .not. was_pending) rc = c_sigtimedwait(signals, c_null_ptr, [0_c_int64_t, 0_c_int64_t])
        rc = c_sigprocmask(SIG_SETMASK, old, signals)
#endif
    end function write_quietly
#endif
#endif
#endif
end module fortstd_program_posix
