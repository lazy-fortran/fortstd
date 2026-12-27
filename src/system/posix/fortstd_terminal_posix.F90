module fortstd_terminal_posix
#ifndef FORTSTD_WINDOWS
#ifndef FORTSTD_WEB
#ifdef FORTSTD_POSIX
    !! The terminal on Linux and macOS through their C library. Each function
    !! returns 0, the error number of the system or a negative number of
    !! `fortstd_terminal_types`.
    use iso_c_binding
    use iso_fortran_env, only: int64
    use fortstd_terminal_types
    use fortstd_system_types, only: NO_HANDLE
    use fortstd_host_posix, only: last_error
    use fortstd_pipe_posix, only: make_pipe, close_fd, keep_from_waiting, keep_private, &
        pollfd_t, c_poll, milliseconds, POLLIN, POLLOUT
    implicit none
    private

    public :: term_open, term_close, term_size, term_write, term_read, term_resized
    public :: term_create, term_set_size

    integer, parameter :: BLOCK = 65536
    integer(c_int), parameter :: O_RDWR = 2, SIGWINCH = 28, EINTR = 4, EIO = 5
    integer(c_int), parameter :: AFTER_OUTPUT = 1, AFTER_OUTPUT_NO_INPUT = 2    ! TCSADRAIN, TCSAFLUSH
#ifdef FORTSTD_LINUX
    integer(c_int), parameter :: O_NOCTTY = int(o'400'), O_CLOEXEC = int(o'2000000'), EAGAIN = 11
    integer(c_long), parameter :: GET_SIZE = int(z'5413', c_long), SET_SIZE = int(z'5414', c_long)
#endif
#ifdef FORTSTD_MACOS
    integer(c_int), parameter :: O_NOCTTY = int(z'20000'), O_CLOEXEC = int(z'1000000'), EAGAIN = 35
    integer(c_long), parameter :: GET_SIZE = int(z'40087468', c_long), SET_SIZE = int(z'80087467', c_long)
#endif

    ! A program has one terminal, and the system calls the procedures below
    ! without an argument that could carry these.
    integer(c_int), save :: open_fd = -1, notice_fd = -1
    integer(c_int), volatile, save :: is_noted = 0
    integer(c_int64_t), save :: former_mode(16)     ! struct termios, at most 72 bytes
    type(c_funptr), save :: former_handler
    logical, save :: is_registered = .false.

    interface
        function c_open(path, flags, mode) bind(C, name='open') result(fd)
            import :: c_int, c_char
            character(kind=c_char), intent(in) :: path(*)
            integer(c_int), value :: flags, mode
            integer(c_int) :: fd
        end function c_open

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

        function c_signal(number, handler) bind(C, name='signal') result(before)
            import :: c_int, c_funptr
            integer(c_int), value :: number
            type(c_funptr), value :: handler
            type(c_funptr) :: before
        end function c_signal

        function c_atexit(procedure) bind(C, name='atexit') result(rc)
            import :: c_int, c_funptr
            type(c_funptr), value :: procedure
            integer(c_int) :: rc
        end function c_atexit

        function c_get_mode(fd, mode) bind(C, name='tcgetattr') result(rc)
            import :: c_int, c_int64_t
            integer(c_int), value :: fd
            integer(c_int64_t), intent(inout) :: mode(*)
            integer(c_int) :: rc
        end function c_get_mode

        function c_set_mode(fd, when, mode) bind(C, name='tcsetattr') result(rc)
            import :: c_int, c_int64_t
            integer(c_int), value :: fd, when
            integer(c_int64_t), intent(in) :: mode(*)
            integer(c_int) :: rc
        end function c_set_mode

        subroutine c_make_raw(mode) bind(C, name='cfmakeraw')
            import :: c_int64_t
            integer(c_int64_t), intent(inout) :: mode(*)
        end subroutine c_make_raw

        function c_new_terminal(flags) bind(C, name='posix_openpt') result(fd)
            import :: c_int
            integer(c_int), value :: flags
            integer(c_int) :: fd
        end function c_new_terminal

        function c_grant(fd) bind(C, name='grantpt') result(rc)
            import :: c_int
            integer(c_int), value :: fd
            integer(c_int) :: rc
        end function c_grant

        function c_unlock(fd) bind(C, name='unlockpt') result(rc)
            import :: c_int
            integer(c_int), value :: fd
            integer(c_int) :: rc
        end function c_unlock

        function c_other_end(fd, name, n) bind(C, name='ptsname_r') result(rc)
            import :: c_int, c_char, c_size_t
            integer(c_int), value :: fd
            character(kind=c_char), intent(inout) :: name(*)
            integer(c_size_t), value :: n
            integer(c_int) :: rc
        end function c_other_end

#ifdef FORTSTD_LINUX
        function c_window(fd, request, window) bind(C, name='ioctl') result(rc)
            import :: c_int, c_long, c_short
            integer(c_int), value :: fd
            integer(c_long), value :: request
            integer(c_short), intent(inout) :: window(4)
            integer(c_int) :: rc
        end function c_window
#endif

#ifdef FORTSTD_MACOS
        ! as `fcntl` in fortstd_pipe_posix
        function c_window_apple(fd, request, r3, r4, r5, r6, r7, r8, window) bind(C, name='ioctl') &
                result(rc)
            import :: c_int, c_long, c_ptr
            integer(c_int), value :: fd
            integer(c_long), value :: request, r3, r4, r5, r6, r7, r8
            type(c_ptr), value :: window
            integer(c_int) :: rc
        end function c_window_apple

        function c_getpid() bind(C, name='getpid') result(pid)
            import :: c_int
            integer(c_int) :: pid
        end function c_getpid

        ! declared as in fortstd_family_posix
        function c_process_facts(pid, what, detail, facts, size) bind(C, name='proc_pidinfo') result(n)
            import :: c_int, c_int64_t
            integer(c_int), value :: pid, what, size
            integer(c_int64_t), value :: detail
            integer(c_int64_t), intent(out) :: facts(*)
            integer(c_int) :: n
        end function c_process_facts

        function c_device_name(device, kind, name, n) bind(C, name='devname_r') result(p)
            import :: c_int, c_char, c_ptr
            integer(c_int), value :: device, kind, n
            character(kind=c_char), intent(inout) :: name(*)
            type(c_ptr) :: p
        end function c_device_name
#endif
    end interface

contains

    integer(c_int) function term_open(terminal) result(e)
        type(terminal_t), intent(inout) :: terminal
        integer(c_int64_t) :: mode(16)
        character(len=:), allocatable :: name
        integer(c_int) :: fd, notice(2)
        e = TERMINAL_TAKEN
        if (open_fd >= 0) return
        call own_name(name)
        e = TERMINAL_NONE
        if (len(name) == 0) return
        fd = c_open(name // c_null_char, ior(ior(O_RDWR, O_NOCTTY), O_CLOEXEC), 0_c_int)
        if (fd < 0) return
        former_mode = 0
        notice = -1
        e = 0
        if (c_get_mode(fd, former_mode) /= 0) e = last_error()
        if (e == 0) e = make_pipe(notice)
        if (e == 0) then
            call keep_from_waiting(notice(1))
            call keep_from_waiting(notice(2))
            is_noted = 0
            notice_fd = notice(2)
            former_handler = c_signal(SIGWINCH, c_funloc(note_size))
            mode = former_mode
            call c_make_raw(mode)
            ! what was typed ahead is kept
            if (c_set_mode(fd, AFTER_OUTPUT, mode) /= 0) e = last_error()
        end if
        if (e /= 0) then
            call forget_notice(notice(1))
            call close_fd(fd)
            return
        end if
        open_fd = fd
        if (.not. is_registered) is_registered = c_atexit(c_funloc(restore)) == 0
        terminal%input = fd
        terminal%output = fd
        terminal%notice = notice(1)
    end function term_open

    subroutine own_name(name)
        !! `poll` of macOS knows a terminal by its own name only, not by the
        !! one that stands for the terminal of the asking program.
        character(len=:), allocatable, intent(out) :: name
#ifdef FORTSTD_LINUX
        name = '/dev/tty'
#endif
#ifdef FORTSTD_MACOS
        integer(c_int), parameter :: ALL_FACTS = 3, CHARACTER_DEVICE = int(o'020000')
        integer, parameter :: DEVICE = 28       ! e_tdev in struct proc_bsdinfo, in units of 4 bytes
        integer(c_int64_t) :: facts(17)
        integer(c_int) :: words(34)
        character(len=128) :: found
        name = ''
        if (c_process_facts(c_getpid(), ALL_FACTS, 0_c_int64_t, facts, 136_c_int) /= 136) return
        words = transfer(facts, words)
        if (words(DEVICE) == -1 .or. words(DEVICE) == 0) return
        if (.not. c_associated(c_device_name(words(DEVICE), CHARACTER_DEVICE, found, 128_c_int))) return
        name = '/dev/' // found(1:index(found, c_null_char) - 1)
#endif
    end subroutine own_name

    subroutine forget_notice(read_end)
        integer(c_int), intent(inout) :: read_end
        type(c_funptr) :: before
        if (notice_fd < 0) return
        before = c_signal(SIGWINCH, former_handler)
        call close_fd(notice_fd)
        notice_fd = -1
        call close_fd(read_end)
    end subroutine forget_notice

    subroutine note_size(number) bind(C)
        !! May run between any two instructions, so it does only what C allows.
        !! One byte waits at most, so the call never fails and leaves the
        !! error number alone.
        integer(c_int), value :: number
        integer(c_size_t) :: done
        if (is_noted /= 0) return
        is_noted = 1
        done = c_write(notice_fd, '!', 1_c_size_t)
    end subroutine note_size

    subroutine restore() bind(C)
        !! At the end of a program that left the terminal open.
        integer(c_int) :: rc
        if (open_fd >= 0) rc = c_set_mode(open_fd, AFTER_OUTPUT_NO_INPUT, former_mode)
        open_fd = -1
    end subroutine restore

    integer(c_int) function term_close(terminal) result(e)
        type(terminal_t), intent(in) :: terminal
        integer(c_int) :: fd
        e = 0
        if (c_set_mode(open_fd, AFTER_OUTPUT_NO_INPUT, former_mode) /= 0) e = last_error()
        open_fd = -1
        fd = int(terminal%notice, c_int)
        call forget_notice(fd)
        fd = int(terminal%input, c_int)
        call close_fd(fd)
    end function term_close

    integer(c_int) function term_size(terminal, size) result(e)
        type(terminal_t), intent(in) :: terminal
        type(terminal_size_t), intent(inout) :: size
        integer(c_short) :: window(4)
        integer :: words(4)
        e = 0
        window = 0
        if (c_window(int(terminal%output, c_int), GET_SIZE, window) /= 0) e = last_error()
        words = iand(int(window), 65535)
        size = terminal_size_t(columns=words(2), rows=words(1), width=words(3), height=words(4))
    end function term_size

    integer(c_int) function term_set_size(fd, size) result(e)
        integer(c_int), intent(in) :: fd
        type(terminal_size_t), intent(in) :: size
        integer(c_short) :: window(4)
        integer :: words(4), k
        words = min(max(0, [size%rows, size%columns, size%width, size%height]), 65535)
        do k = 1, 4
            window(k) = int(merge(words(k), words(k) - 65536, words(k) < 32768), c_short)
        end do
        e = 0
        if (c_window(fd, SET_SIZE, window) /= 0) e = last_error()
    end function term_set_size

#ifdef FORTSTD_MACOS
    integer(c_int) function c_window(fd, request, window) result(rc)
        integer(c_int), intent(in) :: fd
        integer(c_long), intent(in) :: request
        integer(c_short), intent(inout), target :: window(4)
        rc = c_window_apple(fd, request, 0_c_long, 0_c_long, 0_c_long, 0_c_long, 0_c_long, 0_c_long, &
            c_loc(window))
    end function c_window
#endif

    integer(c_int) function term_write(terminal, text) result(e)
        type(terminal_t), intent(in) :: terminal
        character(*), intent(in) :: text
        type(pollfd_t) :: ready(1)
        integer(c_size_t) :: n
        integer(int64) :: done
        integer(c_int) :: rc
        e = 0
        done = 0
        do while (done < len(text, int64))
            n = c_write(int(terminal%output, c_int), text(done + 1:), len(text, int64) - done)
            if (n >= 0) then
                done = done + n
                cycle
            end if
            e = last_error()
            if (e /= EINTR .and. e /= EAGAIN) return
            if (e == EAGAIN) then
                ready(1)%fd = int(terminal%output, c_int)
                ready(1)%events = POLLOUT
                rc = c_poll(ready, 1_c_long, -1_c_int)
            end if
            e = 0
        end do
    end function term_write

    integer(c_int) function term_read(terminal, limit, text, resized) result(e)
        !! Nothing after `limit` nanoseconds or earlier.
        type(terminal_t), intent(in) :: terminal
        integer(int64), intent(in) :: limit
        character(len=:), allocatable, intent(inout) :: text
        logical, intent(inout) :: resized
        type(pollfd_t) :: ready(2)
        character(len=BLOCK) :: buffer
        integer(c_size_t) :: n
        integer(c_int) :: rc
        ready%fd = [int(terminal%input, c_int), int(terminal%notice, c_int)]
        ready%events = POLLIN
        e = 0
        rc = c_poll(ready, 2_c_long, milliseconds(limit))
        if (rc < 0) then
            e = last_error()
            if (e == EINTR) e = 0
        else if (ready(2)%revents /= 0) then
            call term_resized(ready(2)%fd)
            resized = .true.
        else if (ready(1)%revents /= 0) then
            n = c_read(ready(1)%fd, buffer, int(BLOCK, c_size_t))
            if (n > 0) then
                text = buffer(1:n)
                return
            end if
            e = EIO         ! the terminal is gone
            if (n < 0) e = last_error()
            if (e == EINTR .or. e == EAGAIN) e = 0
        end if
    end function term_read

    subroutine term_resized(notice)
        !! Takes the notice. The size is asked for afterwards, so it is the
        !! newest one, whenever the next notice comes.
        integer(c_int), intent(in) :: notice
        character(kind=c_char) :: bytes(16)
        integer(c_size_t) :: n
        is_noted = 0
        n = c_read(notice, bytes, 16_c_size_t)
    end subroutine term_resized

    integer(c_int) function term_create(size, own, given, name) result(e)
        !! A new terminal with the ends of the caller and of the program in it,
        !! which opens it by its name. The end `given` stays open meanwhile, as
        !! macOS sets the size there only, and closing the last one would end
        !! the terminal.
        type(terminal_size_t), intent(in) :: size
        integer(c_int), intent(out) :: own, given
        character(len=:), allocatable, intent(out) :: name
        character(len=128) :: found
        given = -1
        name = ''
        e = 0
        own = c_new_terminal(ior(O_RDWR, O_NOCTTY))
        if (own < 0) then
            e = last_error()
            return
        end if
        call keep_private(own)
        found = ''
        if (c_grant(own) /= 0) then
            e = last_error()
        else if (c_unlock(own) /= 0) then
            e = last_error()
        else if (c_other_end(own, found, len(found, c_size_t)) /= 0) then
            e = last_error()
        end if
        if (e == 0) then
            name = found(1:index(found, c_null_char) - 1)
            given = c_open(name // c_null_char, ior(ior(O_RDWR, O_NOCTTY), O_CLOEXEC), 0_c_int)
            if (given < 0) e = last_error()
        end if
        if (e == 0) e = term_set_size(given, size)
        if (e /= 0) then
            call close_fd(own)
            call close_fd(given)
        end if
    end function term_create
#endif
#endif
#endif
end module fortstd_terminal_posix
