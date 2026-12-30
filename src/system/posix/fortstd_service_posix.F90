module fortstd_service_posix
#ifndef FORTSTD_WINDOWS
#ifndef FORTSTD_WEB
#ifdef FORTSTD_POSIX
    !! What a running service tells systemd. launchd asks for nothing.
    use iso_c_binding
    use iso_fortran_env, only: int64
    use fortstd_host_posix, only: last_error
    use fortstd_network_posix, only: addrinfo_t, make_socket, c_send_to, MSG_NOSIGNAL
    use fortstd_pipe_posix, only: close_fd
    use fortstd_service_types
    implicit none
    private

    public :: host_service_begin, host_service_tell, host_service_end
    public :: host_service_install, host_service_remove, host_service_switch, host_service_state

    integer(c_int), parameter :: AF_UNIX = 1, SOCK_DGRAM = 2, ENOTSUP = 95, ENAMETOOLONG = 36

contains

    integer(c_int) function host_service_begin(name, is_service) result(e)
        character(*), intent(in) :: name
        logical, intent(out) :: is_service
        integer :: n
        associate (unused => name); end associate
        ! both managers of services say so, each with a variable of its own
        call get_environment_variable('INVOCATION_ID', length=n)
        is_service = n > 0
        if (.not. is_service) then
            call get_environment_variable('XPC_SERVICE_NAME', length=n)
            is_service = n > 1          ! "0" in a terminal of macOS
        end if
        e = 0
    end function host_service_begin

    subroutine host_service_tell(is_ready, text)
        logical, intent(in) :: is_ready
        character(*), intent(in) :: text
        integer(c_int) :: ignored
        if (is_ready) ignored = notify('READY=1' // new_line('a') // 'STATUS=' // text)
        if (.not. is_ready) ignored = notify('STATUS=' // text)
    end subroutine host_service_tell

    subroutine host_service_end(code)
        integer, intent(in) :: code
        integer(c_int) :: ignored
        associate (unused => code); end associate
        ignored = notify('STOPPING=1')
    end subroutine host_service_end

    integer(c_int) function notify(text) result(e)
        !! One message to the socket in the environment, see sd_notify(3).
        character(*), intent(in) :: text
        character(len=107) :: name
        character(kind=c_char), target :: address(110)
        type(addrinfo_t) :: item
        integer(c_int) :: fd
        integer :: k, n, outcome
        e = 0
        call get_environment_variable('NOTIFY_SOCKET', name, length=n, status=outcome)
        if (outcome == 1 .or. n == 0) return
        e = ENAMETOOLONG
        if (outcome /= 0) return
        address = c_null_char
        address(1) = achar(AF_UNIX)
        do k = 1, n
            address(k + 2) = name(k:k)
        end do
        if (name(1:1) == '@') address(3) = c_null_char      ! a name without a file
        item%family = AF_UNIX
        item%kind = SOCK_DGRAM
        item%length = n + 2
        item%address = c_loc(address)
        e = make_socket(item, fd)
        if (e /= 0) return
        if (c_send_to(fd, text, len(text, c_size_t), MSG_NOSIGNAL, item%address, item%length) < 0) e = last_error()
        call close_fd(fd)
    end function notify

    ! done by the programs of the system, see fortstd_service

    integer(c_int) function host_service_install(service, command) result(e)
        type(service_t), intent(in) :: service
        character(*), intent(in) :: command
        associate (unused => service, unused_too => command); end associate
        e = ENOTSUP
    end function host_service_install

    integer(c_int) function host_service_remove(name) result(e)
        character(*), intent(in) :: name
        associate (unused => name); end associate
        e = ENOTSUP
    end function host_service_remove

    integer(c_int) function host_service_switch(name, on, patience) result(e)
        character(*), intent(in) :: name
        logical, intent(in) :: on
        integer, intent(in) :: patience
        associate (unused => name, unused_too => on, unused_3 => patience); end associate
        e = ENOTSUP
    end function host_service_switch

    integer(c_int) function host_service_state(name, state) result(e)
        character(*), intent(in) :: name
        integer, intent(out) :: state
        associate (unused => name); end associate
        state = SERVICE_MISSING
        e = ENOTSUP
    end function host_service_state
#endif
#endif
#endif
end module fortstd_service_posix
