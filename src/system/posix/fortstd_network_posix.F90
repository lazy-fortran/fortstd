module fortstd_network_posix
#ifndef FORTSTD_WINDOWS
#ifndef FORTSTD_WEB
#ifdef FORTSTD_POSIX
    !! Connections on Linux and macOS through their C library. Each function
    !! returns 0, the error number of the system or one of NET_... No socket
    !! makes its caller wait: `poll` does, up to the deadline.
    use iso_c_binding
    use iso_fortran_env, only: int64
    use fortstd_host_posix, only: net_close => host_close, last_error
    use fortstd_network_types
    use fortstd_pipe_posix, only: close_fd, keep_from_waiting, keep_private, pollfd_t, c_poll, &
        milliseconds, POLLIN, POLLOUT
    use fortstd_host_posix, only: host_set_permissions, host_read_link
    use fortstd_system, only: time_steady, time_sleep
    use fortstd_system_types, only: NO_HANDLE
    implicit none
    private

    public :: net_connect_local, net_listen_local, net_partner
    public :: net_connect, net_listen, net_accept, net_send, net_receive, net_finish, net_close
    public :: net_open_datagrams, net_send_to, net_receive_from
    ! for fortstd_sockets_posix
    public :: addrinfo_t, find, make_socket, socket_error, c_connect, c_freeaddrinfo, c_send, c_receive, c_getnameinfo, &
        c_send_to
    public :: EINTR, EAGAIN, EINPROGRESS, ECONNREFUSED, MSG_NOSIGNAL, AS_NUMBERS

    integer(c_int), parameter :: SOCK_STREAM = 1, SOCK_DGRAM = 2, AF_INET = 2, IPPROTO_IP = 0, AI_PASSIVE = 1, SHUT_WR = 1, IPPROTO_IPV6 = 41, &
        IPPROTO_TCP = 6, TCP_NODELAY = 1, BACKLOG = 4096, EINTR = 4, AF_UNIX = 1, ENOENT = 2
#ifdef FORTSTD_LINUX
    integer(c_int), parameter :: AF_INET6 = 10, SOL_SOCKET = 1, SO_REUSEADDR = 2, SO_ERROR = 4, &
        IPV6_V6ONLY = 26, EAGAIN = 11, EINPROGRESS = 115, ECONNABORTED = 103, MSG_NOSIGNAL = 16384, ECONNREFUSED = 111, &
        SOCK_CLOEXEC = int(o'2000000'), AS_NUMBERS = 3, &
        SO_PEERCRED = 17, SO_REUSEPORT = 15, IP_ADD_MEMBERSHIP = 35
#endif
#ifdef FORTSTD_MACOS
    ! A broken connection raises no signal because of SO_NOSIGPIPE.
    integer(c_int), parameter :: AF_INET6 = 30, SOL_SOCKET = 65535, SO_REUSEADDR = 4, SO_ERROR = 4103, &
        IPV6_V6ONLY = 27, EAGAIN = 35, EINPROGRESS = 36, ECONNABORTED = 53, MSG_NOSIGNAL = 0, ECONNREFUSED = 61, &
        SO_NOSIGPIPE = 4130, SOCK_CLOEXEC = 0, AS_NUMBERS = 10, &
        SO_REUSEPORT = 512, IP_ADD_MEMBERSHIP = 12
#endif

    type, bind(C) :: addrinfo_t
        integer(c_int) :: flags = 0, family = 0, kind = SOCK_STREAM, protocol = 0, length = 0
#ifdef FORTSTD_LINUX
        type(c_ptr) :: address = c_null_ptr, name = c_null_ptr
#endif
#ifdef FORTSTD_MACOS
        type(c_ptr) :: name = c_null_ptr, address = c_null_ptr
#endif
        type(c_ptr) :: next = c_null_ptr
    end type addrinfo_t

    interface
        function c_getaddrinfo(host, service, hints, list) bind(C, name='getaddrinfo') result(rc)
            import :: c_int, c_char, c_ptr, addrinfo_t
            character(kind=c_char), intent(in) :: host(*), service(*)
            type(addrinfo_t), intent(in) :: hints
            type(c_ptr), intent(out) :: list
            integer(c_int) :: rc
        end function c_getaddrinfo

        subroutine c_freeaddrinfo(list) bind(C, name='freeaddrinfo')
            import :: c_ptr
            type(c_ptr), value :: list
        end subroutine c_freeaddrinfo

        function c_socket(family, kind, protocol) bind(C, name='socket') result(fd)
            import :: c_int
            integer(c_int), value :: family, kind, protocol
            integer(c_int) :: fd
        end function c_socket

        function c_connect(fd, address, length) bind(C, name='connect') result(rc)
            import :: c_int, c_ptr
            integer(c_int), value :: fd, length
            type(c_ptr), value :: address
            integer(c_int) :: rc
        end function c_connect

        function c_bind(fd, address, length) bind(C, name='bind') result(rc)
            import :: c_int, c_ptr
            integer(c_int), value :: fd, length
            type(c_ptr), value :: address
            integer(c_int) :: rc
        end function c_bind

        function c_listen(fd, backlog) bind(C, name='listen') result(rc)
            import :: c_int
            integer(c_int), value :: fd, backlog
            integer(c_int) :: rc
        end function c_listen

#ifdef FORTSTD_LINUX
        function c_accept(fd, address, length, flags) bind(C, name='accept4') result(accepted)
            import :: c_int, c_ptr
            integer(c_int), value :: fd, flags
            type(c_ptr), value :: address, length
            integer(c_int) :: accepted
        end function c_accept
#endif
#ifdef FORTSTD_MACOS
        function c_accept_plain(fd, address, length) bind(C, name='accept') result(accepted)
            import :: c_int, c_ptr
            integer(c_int), value :: fd
            type(c_ptr), value :: address, length
            integer(c_int) :: accepted
        end function c_accept_plain
#endif

        function c_own_address(fd, address, length) bind(C, name='getsockname') result(rc)
            import :: c_int, c_int8_t
            integer(c_int), value :: fd
            integer(c_int8_t), intent(out) :: address(*)
            integer(c_int), intent(inout) :: length
            integer(c_int) :: rc
        end function c_own_address

        function c_set_option(fd, level, name, value, length) bind(C, name='setsockopt') result(rc)
            import :: c_int
            integer(c_int), value :: fd, level, name, length
            integer(c_int), intent(in) :: value
            integer(c_int) :: rc
        end function c_set_option

        function c_set_record(fd, level, name, record, length) bind(C, name='setsockopt') result(rc)
            import :: c_int, c_ptr
            integer(c_int), value :: fd, level, name, length
            type(c_ptr), value :: record
            integer(c_int) :: rc
        end function c_set_record

        function c_get_numbers(fd, level, name, values, length) bind(C, name='getsockopt') result(rc)
            import :: c_int
            integer(c_int), value :: fd, level, name
            integer(c_int), intent(inout) :: values(*), length
            integer(c_int) :: rc
        end function c_get_numbers

        function c_get_option(fd, level, name, value, length) bind(C, name='getsockopt') result(rc)
            import :: c_int
            integer(c_int), value :: fd, level, name
            integer(c_int), intent(inout) :: value, length
            integer(c_int) :: rc
        end function c_get_option

        function c_send(fd, buffer, n, flags) bind(C, name='send') result(done)
            import :: c_int, c_char, c_size_t
            integer(c_int), value :: fd, flags
            character(kind=c_char), intent(in) :: buffer(*)
            integer(c_size_t), value :: n
            integer(c_size_t) :: done
        end function c_send

        function c_receive(fd, buffer, n, flags) bind(C, name='recv') result(got)
            import :: c_int, c_char, c_size_t
            integer(c_int), value :: fd, flags
            character(kind=c_char), intent(out) :: buffer(*)
            integer(c_size_t), value :: n
            integer(c_size_t) :: got
        end function c_receive

        function c_send_to(fd, buffer, n, flags, address, length) bind(C, name='sendto') result(done)
            import :: c_int, c_char, c_ptr, c_size_t
            integer(c_int), value :: fd, flags, length
            character(kind=c_char), intent(in) :: buffer(*)
            integer(c_size_t), value :: n
            type(c_ptr), value :: address
            integer(c_size_t) :: done
        end function c_send_to

        function c_receive_from(fd, buffer, n, flags, address, length) bind(C, name='recvfrom') result(got)
            import :: c_int, c_int8_t, c_char, c_size_t
            integer(c_int), value :: fd, flags
            character(kind=c_char), intent(out) :: buffer(*)
            integer(c_size_t), value :: n
            integer(c_int8_t), intent(out) :: address(*)
            integer(c_int), intent(inout) :: length
            integer(c_size_t) :: got
        end function c_receive_from

        function c_getnameinfo(address, length, host, host_room, service, service_room, flags) &
                bind(C, name='getnameinfo') result(rc)
            import :: c_int, c_int8_t, c_char
            integer(c_int8_t), intent(in) :: address(*)
            integer(c_int), value :: length, host_room, service_room, flags
            character(kind=c_char), intent(out) :: host(*), service(*)
            integer(c_int) :: rc
        end function c_getnameinfo

        function c_shutdown(fd, how) bind(C, name='shutdown') result(rc)
            import :: c_int
            integer(c_int), value :: fd, how
            integer(c_int) :: rc
        end function c_shutdown
    end interface

contains

#ifdef FORTSTD_MACOS
    integer(c_int) function c_accept(fd, address, length, flags)
        integer(c_int), intent(in) :: fd, flags
        type(c_ptr), intent(in) :: address, length
        c_accept = c_accept_plain(fd, address, length)
    end function c_accept
#endif

    integer(c_int) function net_connect(host, port, deadline, handle) result(e)
        character(*), intent(in) :: host
        integer, intent(in) :: port
        integer(int64), intent(in) :: deadline
        integer(int64), intent(inout) :: handle
        type(addrinfo_t), pointer :: item
        type(c_ptr) :: list, next
        integer(int64) :: now, until
        integer(c_int) :: fd
        integer :: left
        e = find(host, port, addrinfo_t(), list)
        if (e /= 0) return
        left = 0
        next = list
        do while (c_associated(next))
            call c_f_pointer(next, item)
            next = item%next
            left = left + 1
        end do
        next = list
        do while (c_associated(next))
            call c_f_pointer(next, item)
            next = item%next
            until = deadline
            if (deadline >= 0) then
                ! an address that does not answer leaves time for the others
                now = time_steady()
                until = now + max(0_int64, deadline - now) / left
            end if
            left = left - 1
            e = make_socket(item, fd)
            if (e /= 0) cycle
            if (c_connect(fd, item%address, item%length) /= 0) e = last_error()
            if (e == EINPROGRESS .or. e == EINTR) then
                e = wait_for(fd, POLLOUT, until)
                if (e == 0) e = socket_error(fd)
            end if
            if (e == 0) then
                handle = fd
                exit
            end if
            call close_fd(fd)
        end do
        call c_freeaddrinfo(list)
        if (e == ECONNREFUSED) e = NET_NOBODY
    end function net_connect

    integer(c_int) function net_listen(address, port, handle, actual_port) result(e)
        character(*), intent(in) :: address
        integer, intent(in) :: port
        integer(int64), intent(inout) :: handle
        integer, intent(inout) :: actual_port
        if (len(address) > 0) then
            e = listen_at(address, port, handle, actual_port)
            return
        end if
        e = listen_at('::', port, handle, actual_port)      ! takes IPv4 too
        if (e /= 0) e = listen_at('0.0.0.0', port, handle, actual_port)
    end function net_listen

    integer(c_int) function listen_at(address, port, handle, actual_port) result(e)
        character(*), intent(in) :: address
        integer, intent(in) :: port
        integer(int64), intent(inout) :: handle
        integer, intent(inout) :: actual_port
        type(addrinfo_t), pointer :: item
        type(c_ptr) :: list
        integer(c_int8_t) :: own(128)
        integer(c_int) :: fd, rc, length
        e = find(address, port, addrinfo_t(flags=AI_PASSIVE), list)
        if (e /= 0) return
        call c_f_pointer(list, item)
        e = make_socket(item, fd)
        if (e == 0) then
            ! otherwise the port of an ended program is taken for a minute
            rc = c_set_option(fd, SOL_SOCKET, SO_REUSEADDR, 1_c_int, 4_c_int)
            if (item%family == AF_INET6) rc = c_set_option(fd, IPPROTO_IPV6, IPV6_V6ONLY, 0_c_int, 4_c_int)
            length = size(own)
            if (c_bind(fd, item%address, item%length) /= 0) then
                e = last_error()
            else if (c_listen(fd, BACKLOG) /= 0) then
                e = last_error()
            else if (c_own_address(fd, own, length) /= 0) then
                e = last_error()
            end if
            if (e == 0) then
                handle = fd
                actual_port = 256 * iand(int(own(3)), 255) + iand(int(own(4)), 255)
            else
                call close_fd(fd)
            end if
        end if
        call c_freeaddrinfo(list)
    end function listen_at

    integer(c_int) function net_connect_local(name, deadline, handle) result(e)
        character(*), intent(in) :: name
        integer(int64), intent(in) :: deadline
        integer(int64), intent(inout) :: handle
        type(addrinfo_t) :: item
        character(kind=c_char), target :: address(110)
        integer(c_int) :: fd
        call name_address(name, address, item)
        e = make_socket(item, fd)
        if (e /= 0) return
        do
            if (c_connect(fd, item%address, item%length) == 0) exit
            e = last_error()
            if (e == EINPROGRESS .or. e == EINTR) then
                e = wait_for(fd, POLLOUT, deadline)
                if (e == 0) e = socket_error(fd)
            else if (e == EAGAIN) then
                ! so Linux tells that too many wait to be accepted
                e = NET_LATE
                if (deadline < 0 .or. time_steady() < deadline) then
                    call time_sleep(1000000_int64)
                    cycle
                end if
            end if
            exit
        end do
        if (e == ENOENT .or. e == ECONNREFUSED) e = NET_NOBODY
        if (e == 0) then
            handle = fd
        else
            call close_fd(fd)
        end if
    end function net_connect_local

    integer(c_int) function net_partner(handle, name) result(e)
        !! The file of the program that the process runs, which it cannot change
        !! as easily as its name.
        integer(int64), intent(in) :: handle
        character(len=:), allocatable, intent(inout) :: name
#ifdef FORTSTD_LINUX
        character(len=*), parameter :: DELETED = ' (deleted)'
        integer(c_int) :: who(3), length        ! process, user, group
        character(len=30) :: path
        who = 0
        length = 12
        e = 0
        if (c_get_numbers(int(handle, c_int), SOL_SOCKET, SO_PEERCRED, who, length) /= 0) e = last_error()
        if (e /= 0) return
        write (path, '("/proc/", i0, "/exe")') who(1)
        e = host_read_link(trim(path), name)
        if (e == ENOENT) e = NET_NOBODY
        if (index(name, DELETED, back=.true.) == len(name) - len(DELETED) + 1 .and. len(name) > len(DELETED)) &
            name = name(:len(name) - len(DELETED))
#else
        associate (unused => handle, unused_too => name); end associate
        e = NET_UNSAID
#endif
    end function net_partner

    integer(c_int) function net_listen_local(name, handle) result(e)
        character(*), intent(in) :: name
        integer(int64), intent(inout) :: handle
        type(addrinfo_t) :: item
        character(kind=c_char), target :: address(110)
        integer(c_int) :: fd
        call name_address(name, address, item)
        e = make_socket(item, fd)
        if (e /= 0) return
        if (c_bind(fd, item%address, item%length) /= 0) e = last_error()
        ! before anyone can connect
        if (e == 0) e = host_set_permissions(name, int(o'600'))
        if (e == 0) then
            if (c_listen(fd, BACKLOG) /= 0) e = last_error()
        end if
        if (e == 0) then
            handle = fd
        else
            call close_fd(fd)
        end if
    end function net_listen_local

    subroutine name_address(name, address, item)
        !! struct sockaddr_un. The name ends with a NUL.
        character(*), intent(in) :: name
        character(kind=c_char), intent(out), target :: address(110)
        type(addrinfo_t), intent(out) :: item
        integer :: k
        address = c_null_char
#ifdef FORTSTD_LINUX
        address(1) = achar(AF_UNIX)
#endif
#ifdef FORTSTD_MACOS
        address(1) = achar(len(name) + 3)
        address(2) = achar(AF_UNIX)
#endif
        do k = 1, len(name)
            address(k + 2) = name(k:k)
        end do
        item%family = AF_UNIX
        item%length = len(name) + 3
        item%address = c_loc(address)
    end subroutine name_address

    integer(c_int) function net_accept(listener, deadline, handle) result(e)
        integer(int64), intent(in) :: listener, deadline
        integer(int64), intent(inout) :: handle
        integer(c_int) :: fd
        do
            fd = c_accept(int(listener, c_int), c_null_ptr, c_null_ptr, SOCK_CLOEXEC)
            e = 0
            if (fd < 0) e = last_error()
            if (e == EINTR .or. e == ECONNABORTED) cycle
            if (e /= EAGAIN) exit
            e = wait_for(int(listener, c_int), POLLIN, deadline)
            if (e /= 0) return
        end do
        if (e /= 0) return
        call prepare(fd)
        handle = fd
    end function net_accept

    integer(c_int) function net_send(handle, text, deadline) result(e)
        integer(int64), intent(in) :: handle, deadline
        character(*), intent(in) :: text
        integer(int64) :: done, n
        done = 0
        e = 0
        do while (done < len(text, int64))
            n = c_send(int(handle, c_int), text(done + 1:), len(text, int64) - done, MSG_NOSIGNAL)
            if (n >= 0) then
                done = done + n
                cycle
            end if
            e = last_error()
            if (e == EINTR) cycle
            if (e == EAGAIN) e = wait_for(int(handle, c_int), POLLOUT, deadline)
            if (e /= 0) return
        end do
        e = 0
    end function net_send

    integer(c_int) function net_receive(handle, buffer, deadline, got) result(e)
        integer(int64), intent(in) :: handle, deadline
        character(*), intent(inout) :: buffer
        integer(int64), intent(inout) :: got
        do
            got = c_receive(int(handle, c_int), buffer, len(buffer, c_size_t), 0_c_int)
            e = 0
            if (got >= 0) return
            e = last_error()
            if (e == EINTR) cycle
            if (e == EAGAIN) e = wait_for(int(handle, c_int), POLLIN, deadline)
            if (e /= 0) return
        end do
    end function net_receive

    integer(c_int) function net_open_datagrams(address, group, port, handle, actual_port, family) result(e)
        character(*), intent(in) :: address, group
        integer, intent(in) :: port
        integer(int64), intent(inout) :: handle
        integer, intent(inout) :: actual_port, family
        type(addrinfo_t), pointer :: item
        type(c_ptr) :: list
        integer(c_int8_t) :: own(128)
        integer(c_int) :: fd, length, ignored
        e = find(address, port, addrinfo_t(flags=AI_PASSIVE, kind=SOCK_DGRAM), list)
        if (e /= 0) return
        call c_f_pointer(list, item)
        e = make_socket(item, fd)
        if (e == 0 .and. len(group) > 0) then
            ignored = c_set_option(fd, SOL_SOCKET, SO_REUSEADDR, 1_c_int, 4_c_int)
            ignored = c_set_option(fd, SOL_SOCKET, SO_REUSEPORT, 1_c_int, 4_c_int)
            e = join(fd, group)
            if (e /= 0) call close_fd(fd)
        end if
        if (e == 0) then
            length = size(own)
            if (c_bind(fd, item%address, item%length) /= 0) then
                e = last_error()
            else if (c_own_address(fd, own, length) /= 0) then
                e = last_error()
            end if
            if (e == 0) then
                handle = fd
                actual_port = 256 * iand(int(own(3)), 255) + iand(int(own(4)), 255)
                family = item%family
            else
                call close_fd(fd)
            end if
        end if
        call c_freeaddrinfo(list)
    end function net_open_datagrams

    integer(c_int) function join(fd, group) result(e)
        integer(c_int), intent(in) :: fd
        character(*), intent(in) :: group
        type(addrinfo_t), pointer :: item
        type(c_ptr) :: list
        integer(c_int8_t), pointer :: address(:)
        integer(c_int8_t), target :: request(8)
        e = find(group, 0, addrinfo_t(family=AF_INET, kind=SOCK_DGRAM), list)
        if (e /= 0) return
        call c_f_pointer(list, item)
        call c_f_pointer(item%address, address, [8])
        request = 0                 ! the network of the usual route
        request(:4) = address(5:)
        if (c_set_record(fd, IPPROTO_IP, IP_ADD_MEMBERSHIP, c_loc(request), 8_c_int) /= 0) e = last_error()
        call c_freeaddrinfo(list)
    end function join

    integer(c_int) function net_send_to(handle, family, host, port, text, deadline) result(e)
        integer(int64), intent(in) :: handle, deadline
        integer, intent(in) :: family, port
        character(*), intent(in) :: host, text
        type(addrinfo_t), pointer :: item
        type(c_ptr) :: list
        e = find(host, port, addrinfo_t(family=family, kind=SOCK_DGRAM), list)
        if (e /= 0) return
        call c_f_pointer(list, item)
        do
            e = 0
            if (c_send_to(int(handle, c_int), text, len(text, c_size_t), MSG_NOSIGNAL, item%address, &
                item%length) >= 0) exit
            e = last_error()
            if (e == EINTR) cycle
            if (e == EAGAIN) e = wait_for(int(handle, c_int), POLLOUT, deadline)
            if (e /= 0) exit
        end do
        call c_freeaddrinfo(list)
    end function net_send_to

    integer(c_int) function net_receive_from(handle, buffer, deadline, got, host, port) result(e)
        integer(int64), intent(in) :: handle, deadline
        character(*), intent(inout) :: buffer, host
        integer(int64), intent(inout) :: got
        integer, intent(inout) :: port
        integer(c_int8_t) :: address(128)
        character(kind=c_char) :: name(64), service(12)
        character(len=12) :: digits
        integer(c_int) :: length
        integer :: k
        do
            length = size(address)
            got = c_receive_from(int(handle, c_int), buffer, len(buffer, c_size_t), 0_c_int, address, length)
            e = 0
            if (got >= 0) exit
            e = last_error()
            if (e == EINTR) cycle
            if (e == EAGAIN) e = wait_for(int(handle, c_int), POLLIN, deadline)
            if (e /= 0) return
        end do
        if (c_getnameinfo(address, length, name, size(name, kind=c_int), service, size(service, kind=c_int), &
            AS_NUMBERS) /= 0) return
        host = ''
        do k = 1, size(name)
            if (name(k) == c_null_char) exit
            host(k:k) = name(k)
        end do
        digits = ''
        do k = 1, size(service)
            if (service(k) == c_null_char) exit
            digits(k:k) = service(k)
        end do
        read (digits, *) port
    end function net_receive_from

    integer(c_int) function net_finish(handle) result(e)
        integer(int64), intent(in) :: handle
        e = 0
        if (c_shutdown(int(handle, c_int), SHUT_WR) /= 0) e = last_error()
    end function net_finish

    integer(c_int) function find(host, port, hints, list, reason) result(e)
        character(*), intent(in) :: host
        integer, intent(in) :: port
        type(addrinfo_t), intent(in) :: hints
        type(c_ptr), intent(out) :: list
        integer(c_int), intent(out), optional :: reason
        character(len=12) :: service
        write (service, '(i0)') port
        list = c_null_ptr
        e = c_getaddrinfo(host // c_null_char, trim(service) // c_null_char, hints, list)
        if (present(reason)) reason = e
        if (e /= 0) e = NET_UNKNOWN_HOST
    end function find

    integer(c_int) function make_socket(item, fd) result(e)
        type(addrinfo_t), intent(in) :: item
        integer(c_int), intent(out) :: fd
        e = 0
        fd = c_socket(item%family, ior(item%kind, SOCK_CLOEXEC), item%protocol)
        if (fd < 0) then
            e = last_error()
        else
            call prepare(fd)
        end if
    end function make_socket

    subroutine prepare(fd)
        !! Small messages leave at once, and started programs do not get it.
        integer(c_int), intent(in) :: fd
        integer(c_int) :: rc
        call keep_private(fd)
        call keep_from_waiting(fd)
        rc = c_set_option(fd, IPPROTO_TCP, TCP_NODELAY, 1_c_int, 4_c_int)
#ifdef FORTSTD_MACOS
        rc = c_set_option(fd, SOL_SOCKET, SO_NOSIGPIPE, 1_c_int, 4_c_int)
#endif
    end subroutine prepare

    integer(c_int) function socket_error(fd) result(e)
        !! How the attempt to connect ended.
        integer(c_int), intent(in) :: fd
        integer(c_int) :: length
        length = 4
        e = 0
        if (c_get_option(fd, SOL_SOCKET, SO_ERROR, e, length) /= 0) e = last_error()
    end function socket_error

    integer(c_int) function wait_for(fd, events, deadline) result(e)
        integer(c_int), intent(in) :: fd
        integer(c_short), intent(in) :: events
        integer(int64), intent(in) :: deadline
        type(pollfd_t) :: item(1)
        integer(int64) :: rest
        integer(c_int) :: rc
        item(1)%fd = fd
        item(1)%events = events
        do
            rest = -1
            if (deadline >= 0) rest = max(0_int64, deadline - time_steady())
            rc = c_poll(item, 1_c_long, milliseconds(rest))
            e = 0
            if (rc > 0) return
            if (rc < 0) then
                e = last_error()
                if (e /= EINTR) return
            else if (rest == 0) then
                e = NET_LATE
                return
            end if
        end do
    end function wait_for
#endif
#endif
#endif
end module fortstd_network_posix
