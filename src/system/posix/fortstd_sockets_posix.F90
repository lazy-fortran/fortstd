module fortstd_sockets_posix
#ifndef FORTSTD_WINDOWS
#ifndef FORTSTD_WEB
#ifdef FORTSTD_POSIX
    !! Operations on connections that return at once, and the search for
    !! addresses. Each function returns 0, the error number of the system or
    !! one of NET_...
    use iso_c_binding
    use iso_fortran_env, only: int64
    use fortstd_host_posix, only: last_error
    use fortstd_network_posix, only: addrinfo_t, find, make_socket, socket_error, c_connect, c_freeaddrinfo, c_send, &
        c_receive, c_getnameinfo, EINTR, EAGAIN, EINPROGRESS, ECONNREFUSED, MSG_NOSIGNAL, AS_NUMBERS
    use fortstd_network_types
    use fortstd_pipe_posix, only: close_fd
    use fortstd_string, only: string_list_t
    implicit none
    private

    public :: net_connect_begin, net_connect_end, net_send_now, net_receive_now, net_addresses, net_partner_address, &
        net_allow

    integer(c_int), parameter :: AI_NUMERICHOST = 4, ONLY_HOST = 0
#ifdef FORTSTD_LINUX
    integer(c_int), parameter :: LIMIT_FILES = 7, NO_NAME(2) = [-2, -5]          ! EAI_NONAME, EAI_NODATA
#endif
#ifdef FORTSTD_MACOS
    ! macOS says EAI_NONAME without a network and without a free file too
    integer(c_int), parameter :: LIMIT_FILES = 8, NO_NAME(2) = [8, 7]
#endif

    interface
        function c_partner_address(fd, address, length) bind(C, name='getpeername') result(rc)
            import :: c_int, c_int8_t
            integer(c_int), value :: fd
            integer(c_int8_t), intent(out) :: address(*)
            integer(c_int), intent(inout) :: length
            integer(c_int) :: rc
        end function c_partner_address

        function c_get_limit(which, values) bind(C, name='getrlimit') result(rc)
            import :: c_int, c_int64_t
            integer(c_int), value :: which
            integer(c_int64_t), intent(out) :: values(2)
            integer(c_int) :: rc
        end function c_get_limit

        function c_set_limit(which, values) bind(C, name='setrlimit') result(rc)
            import :: c_int, c_int64_t
            integer(c_int), value :: which
            integer(c_int64_t), intent(in) :: values(2)
            integer(c_int) :: rc
        end function c_set_limit
    end interface

contains

    integer(c_int) function net_connect_begin(address, port, handle) result(e)
        !! Only numbers, since a search for a name would wait.
        character(*), intent(in) :: address
        integer, intent(in) :: port
        integer(int64), intent(inout) :: handle
        type(addrinfo_t), pointer :: item
        type(c_ptr) :: list
        integer(c_int) :: fd
        e = find(address, port, addrinfo_t(flags=AI_NUMERICHOST), list)
        if (e /= 0) return
        call c_f_pointer(list, item)
        e = make_socket(item, fd)
        if (e == 0) then
            if (c_connect(fd, item%address, item%length) /= 0) e = last_error()
            if (e == EINPROGRESS .or. e == EINTR) e = 0
            if (e == 0) then
                handle = fd
            else
                call close_fd(fd)
            end if
        end if
        call c_freeaddrinfo(list)
        if (e == ECONNREFUSED) e = NET_NOBODY
    end function net_connect_begin

    integer(c_int) function net_connect_end(handle) result(e)
        integer(int64), intent(in) :: handle
        e = socket_error(int(handle, c_int))
        if (e == ECONNREFUSED) e = NET_NOBODY
    end function net_connect_end

    integer(c_int) function net_send_now(handle, text, sent) result(e)
        integer(int64), intent(in) :: handle
        character(*), intent(in) :: text
        integer(int64), intent(out) :: sent
        integer(int64) :: n
        sent = 0
        e = 0
        do while (sent < len(text, int64))
            n = c_send(int(handle, c_int), text(sent + 1:), len(text, int64) - sent, MSG_NOSIGNAL)
            if (n >= 0) then
                sent = sent + n
                if (n > 0) return           ! the rest would not fit either
            else
                e = last_error()
                if (e == EINTR) cycle
                if (e == EAGAIN) e = 0
                return
            end if
        end do
    end function net_send_now

    integer(c_int) function net_receive_now(handle, buffer, got) result(e)
        !! NET_LATE if nothing has arrived.
        integer(int64), intent(in) :: handle
        character(*), intent(inout) :: buffer
        integer(int64), intent(out) :: got
        do
            got = c_receive(int(handle, c_int), buffer, len(buffer, c_size_t), 0_c_int)
            e = 0
            if (got >= 0) return
            e = last_error()
            if (e == EINTR) cycle
            got = 0
            if (e == EAGAIN) e = NET_LATE
            return
        end do
    end function net_receive_now

    integer(c_int) function net_addresses(host, list) result(e)
        character(*), intent(in) :: host
        type(string_list_t), intent(inout) :: list
        type(addrinfo_t), pointer :: item
        type(c_ptr) :: first, next
        integer(c_int8_t), pointer :: address(:)
        character(len=:), allocatable :: text
        integer(c_int) :: reason
        e = find(host, 0, addrinfo_t(), first, reason)
        if (e /= 0) then
            if (all(reason /= NO_NAME)) e = NET_ASK_LATER
            return
        end if
        next = first
        do while (c_associated(next))
            call c_f_pointer(next, item)
            next = item%next
            call c_f_pointer(item%address, address, [item%length])
            call numbers_of(address, text)
            if (len(text) > 0) call list%push(text)
        end do
        call c_freeaddrinfo(first)
        if (list%n == 0) e = NET_UNKNOWN_HOST
    end function net_addresses

    integer(c_int) function net_partner_address(handle, text) result(e)
        integer(int64), intent(in) :: handle
        character(len=:), allocatable, intent(out) :: text
        integer(c_int8_t) :: address(128)
        integer(c_int) :: length
        text = ''
        length = size(address)
        address = 0
        e = 0
        if (c_partner_address(int(handle, c_int), address, length) /= 0) then
            e = last_error()
        else
            call numbers_of(address(:length), text)
        end if
    end function net_partner_address

    subroutine numbers_of(address, text)
        !! Empty for a local connection, which has none.
        integer(c_int8_t), intent(in) :: address(:)
        character(len=:), allocatable, intent(out) :: text
        character(kind=c_char) :: host(64), service(1)
        integer :: k
        text = ''
        if (size(address) < 16) return
        host = c_null_char
        if (c_getnameinfo(address, size(address, kind=c_int), host, size(host, kind=c_int), service, ONLY_HOST, &
            AS_NUMBERS) /= 0) return
        do k = 1, size(host)
            if (host(k) == c_null_char) exit
            text = text // host(k)
        end do
    end subroutine numbers_of

    integer(c_int) function net_allow(count) result(e)
        !! Raises the number of open files as far as the user may.
        integer(int64), intent(in) :: count
        integer(c_int64_t) :: limits(2)
        e = 0
        if (c_get_limit(LIMIT_FILES, limits) /= 0) then
            e = last_error()
            return
        end if
        ! a negative number stands for no limit
        if (limits(1) < 0 .or. limits(1) >= count) return
        limits(1) = count
        if (limits(2) >= 0) limits(1) = min(count, limits(2))
        if (c_set_limit(LIMIT_FILES, limits) /= 0) e = last_error()
        if (e == 0 .and. limits(1) < count) e = NET_LATE
    end function net_allow
#endif
#endif
#endif
end module fortstd_sockets_posix
