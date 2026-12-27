module fortstd_pipe_posix
#ifndef FORTSTD_WINDOWS
#ifndef FORTSTD_WEB
#ifdef FORTSTD_POSIX
    !! Pipes and the properties of open files on Linux and macOS.
    use iso_c_binding
    use iso_fortran_env, only: int64
    use fortstd_host_posix, only: host_close, last_error
    implicit none
    private

    public :: make_pipe, close_fd, keep_from_waiting, keep_private, write_at_end, duplicate
    public :: pollfd_t, c_poll, milliseconds, POLLIN, POLLOUT

    integer(c_short), parameter :: POLLIN = 1, POLLOUT = 4

    integer(c_int), parameter :: F_SETFD = 2, F_GETFL = 3, F_SETFL = 4, FD_CLOEXEC = 1
#ifdef FORTSTD_LINUX
    integer(c_int), parameter :: O_NONBLOCK = 2048, O_APPEND = 1024, F_DUPFD_CLOEXEC = 1030
#endif
#ifdef FORTSTD_MACOS
    integer(c_int), parameter :: O_NONBLOCK = 4, O_APPEND = 8, F_SETNOSIGPIPE = 73, F_DUPFD_CLOEXEC = 67
#endif

    type, bind(C) :: pollfd_t
        integer(c_int) :: fd = -1
        integer(c_short) :: events = 0, revents = 0
    end type pollfd_t

    interface
        function c_poll(fds, n, timeout) bind(C, name='poll') result(rc)
            import :: c_int, c_long, pollfd_t
            type(pollfd_t), intent(inout) :: fds(*)
            integer(c_long), value :: n
            integer(c_int), value :: timeout
            integer(c_int) :: rc
        end function c_poll

#ifdef FORTSTD_LINUX
        function c_pipe(fds, flags) bind(C, name='pipe2') result(rc)
            import :: c_int
            integer(c_int), intent(out) :: fds(2)
            integer(c_int), value :: flags
            integer(c_int) :: rc
        end function c_pipe

        function c_control(fd, command, value) bind(C, name='fcntl') result(rc)
            import :: c_int
            integer(c_int), value :: fd, command, value
            integer(c_int) :: rc
        end function c_control
#endif

#ifdef FORTSTD_MACOS
        function c_pipe_plain(fds) bind(C, name='pipe') result(rc)
            import :: c_int
            integer(c_int), intent(out) :: fds(2)
            integer(c_int) :: rc
        end function c_pipe_plain

        ! The value is a variable argument, which Apple's ARM processors take
        ! from memory, so unused arguments fill the remaining registers.
        function c_control_apple(fd, command, r3, r4, r5, r6, r7, r8, value) bind(C, name='fcntl') &
                result(rc)
            import :: c_int, c_long
            integer(c_int), value :: fd, command
            integer(c_long), value :: r3, r4, r5, r6, r7, r8, value
            integer(c_int) :: rc
        end function c_control_apple
#endif
    end interface

contains

#ifdef FORTSTD_MACOS
    integer(c_int) function c_control(fd, command, value) result(rc)
        integer(c_int), intent(in) :: fd, command, value
        rc = c_control_apple(fd, command, 0_c_long, 0_c_long, 0_c_long, 0_c_long, 0_c_long, 0_c_long, &
            int(value, c_long))
    end function c_control
#endif

    integer(c_int) function make_pipe(fds) result(e)
        !! Both ends stay with this program unless `start` passes one on.
        integer(c_int), intent(out) :: fds(2)
#ifdef FORTSTD_LINUX
        integer(c_int), parameter :: O_CLOEXEC = int(o'2000000')
        e = 0
        if (c_pipe(fds, O_CLOEXEC) /= 0) e = last_error()
#endif
#ifdef FORTSTD_MACOS
        integer(c_int) :: rc
        e = 0
        if (c_pipe_plain(fds) /= 0) then
            e = last_error()
        else
            rc = c_control(fds(1), F_SETFD, FD_CLOEXEC)
            rc = c_control(fds(2), F_SETFD, FD_CLOEXEC)
            rc = c_control(fds(2), F_SETNOSIGPIPE, 1_c_int)
        end if
#endif
        if (e /= 0) fds = -1
    end function make_pipe

    pure integer(c_int) function milliseconds(time)
        !! At least `time` nanoseconds, or -1 to wait without a limit.
        integer(int64), intent(in) :: time
        milliseconds = -1
        if (time >= 0) milliseconds = int(min(time / 1000000 + merge(1, 0, modulo(time, 1000000_int64) > 0), &
            2147483647_int64), c_int)
    end function milliseconds

    subroutine close_fd(fd)
        integer(c_int), intent(inout) :: fd
        integer(c_int) :: e
        if (fd >= 0) e = host_close(int(fd, int64))
        fd = -1
    end subroutine close_fd

    subroutine keep_from_waiting(fd)
        !! Reading and writing return at once.
        integer(c_int), intent(in) :: fd
        integer(c_int) :: rc
        rc = c_control(fd, F_SETFL, ior(c_control(fd, F_GETFL, 0_c_int), O_NONBLOCK))
    end subroutine keep_from_waiting

    subroutine write_at_end(fd)
        !! Also after others have added to the file.
        integer(c_int), intent(in) :: fd
        integer(c_int) :: rc
        rc = c_control(fd, F_SETFL, ior(c_control(fd, F_GETFL, 0_c_int), O_APPEND))
    end subroutine write_at_end

    integer(c_int) function duplicate(fd) result(copy)
        !! -1 if the system refuses. Started programs do not receive it.
        integer(c_int), intent(in) :: fd
        copy = c_control(fd, F_DUPFD_CLOEXEC, 0_c_int)
    end function duplicate

    subroutine keep_private(fd)
        !! Started programs do not receive it.
        integer(c_int), intent(in) :: fd
        integer(c_int) :: rc
        rc = c_control(fd, F_SETFD, FD_CLOEXEC)
    end subroutine keep_private
#endif
#endif
#endif
end module fortstd_pipe_posix
