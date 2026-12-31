module fortstd_sockets_windows
#ifdef FORTSTD_WINDOWS
    !! Operations on connections that return at once, and the search for
    !! addresses. Each function returns 0, the error number of the system or
    !! one of NET_...
    use iso_c_binding
    use iso_fortran_env, only: int64
    use fortstd_network_types
    use fortstd_network_windows
    use fortstd_string, only: string_list_t
    implicit none
    private

    public :: net_connect_begin, net_connect_end, net_send_now, net_receive_now, net_addresses, net_partner_address, &
        net_allow

    integer, parameter :: HND = c_intptr_t
    integer(c_int), parameter :: AI_NUMERICHOST = 4, NO_NAME(2) = [11001, 11004]    ! HOST_NOT_FOUND, NO_DATA

contains

    integer(c_int) function net_connect_begin(address, port, handle) result(e)
        !! Only numbers, since a search for a name would wait.
        character(*), intent(in) :: address
        integer, intent(in) :: port
        integer(int64), intent(inout) :: handle
        type(addrinfo_t), pointer :: item
        type(c_ptr) :: list
        integer(HND) :: s
        integer(c_int) :: ignored
        e = find(address, port, addrinfo_t(flags=AI_NUMERICHOST), list)
        if (e /= 0) return
        call c_f_pointer(list, item)
        e = make_socket(item%family, s)
        if (e == 0) then
            if (s_connect(s, item%address, int(item%length, c_int)) /= 0) e = s_error()
            if (e == WOULD_BLOCK) e = 0
            if (e == 0) then
                handle = s
            else
                ignored = net_close(int(s, int64))
            end if
        end if
        call s_freeaddrinfo(list)
        if (e == REFUSED) e = NET_NOBODY
    end function net_connect_begin

    integer(c_int) function net_connect_end(handle) result(e)
        integer(int64), intent(in) :: handle
        e = socket_error(int(handle, HND))
        if (e == REFUSED) e = NET_NOBODY
    end function net_connect_end

    integer(c_int) function net_send_now(handle, text, sent) result(e)
        integer(int64), intent(in) :: handle
        character(*), intent(in) :: text
        integer(int64), intent(out) :: sent
        integer(c_int) :: n
        sent = 0
        e = 0
        if (len(text) == 0) return
        n = s_send(int(handle, HND), text, int(min(len(text, int64), 1048576_int64), c_int), 0_c_int)
        if (n >= 0) then
            sent = n
        else
            e = s_error()
            if (e == WOULD_BLOCK) e = 0
        end if
    end function net_send_now

    integer(c_int) function net_receive_now(handle, buffer, got) result(e)
        !! NET_LATE if nothing has arrived.
        integer(int64), intent(in) :: handle
        character(*), intent(inout) :: buffer
        integer(int64), intent(out) :: got
        got = s_receive(int(handle, HND), buffer, len(buffer, c_int), 0_c_int)
        e = 0
        if (got >= 0) return
        got = 0
        e = s_error()
        if (e == WOULD_BLOCK) e = NET_LATE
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
            if (e == NET_UNKNOWN_HOST .and. all(reason /= NO_NAME)) e = NET_ASK_LATER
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
        call s_freeaddrinfo(first)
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
        if (s_partner(int(handle, HND), address, length) /= 0) then
            e = s_error()
        else
            call numbers_of(address(:length), text)
        end if
    end function net_partner_address

    subroutine numbers_of(address, text)
        !! Empty for a local connection, which has none.
        integer(c_int8_t), intent(in) :: address(:)
        character(len=:), allocatable, intent(out) :: text
        character(kind=c_char) :: host(64), service(12)
        integer :: k
        text = ''
        if (size(address) < 16) return
        host = c_null_char
        if (s_getnameinfo(address, size(address, kind=c_int), host, size(host, kind=c_int), service, &
            size(service, kind=c_int), AS_NUMBERS) /= 0) return
        do k = 1, size(host)
            if (host(k) == c_null_char) exit
            text = text // host(k)
        end do
    end subroutine numbers_of

    integer(c_int) function net_allow(count) result(e)
        !! Windows limits connections by memory only.
        integer(int64), intent(in) :: count
        associate (unused => count); end associate
        e = 0
    end function net_allow
#endif
end module fortstd_sockets_windows
