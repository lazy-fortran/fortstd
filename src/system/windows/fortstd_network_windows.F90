module fortstd_network_windows
#ifdef FORTSTD_WINDOWS
    !! Connections on Windows. The library ws2_32 is loaded at the first use,
    !! so that programs need no option for the linker. Each function returns 0,
    !! the error number of the system or one of NET_... No socket makes its
    !! caller wait: `WSAPoll` does, up to the deadline. In a queue the system
    !! reads, writes and accepts by itself, see fortstd_program_windows.
    use iso_c_binding
    use iso_fortran_env, only: int64
    use fortstd_network_types
    use fortstd_system, only: time_steady
    use fortstd_system_types, only: NO_HANDLE
    implicit none
    private

    public :: net_connect_local, net_listen_local, net_partner
    public :: net_connect, net_listen, net_accept, net_send, net_receive, net_finish, net_close, &
        net_accept_begin, net_accept_end
    public :: net_open_datagrams, net_send_to, net_receive_from
    ! for fortstd_sockets_windows
    public :: addrinfo_t, find, make_socket, socket_error, load, s_connect, s_freeaddrinfo, s_send, s_receive, &
        s_getnameinfo, s_error, s_control_block, s_partner
    public :: WOULD_BLOCK, REFUSED, AS_NUMBERS

    integer, parameter :: DW = c_int32_t, HND = c_intptr_t
    integer(HND), parameter :: INVALID = -1
    integer(c_int), parameter :: AF_INET6 = 23, SOCK_STREAM = 1, SOCK_DGRAM = 2, AF_INET = 2, IPPROTO_IP = 0, IP_ADD_MEMBERSHIP = 12, &
        SO_REUSEADDR = 4, AS_NUMBERS = 10, AI_PASSIVE = 1, SD_SEND = 1, BACKLOG = 4096, &
        SOL_SOCKET = 65535, SO_EXCLUSIVEADDRUSE = -5, SO_ERROR = 4103, SO_UPDATE_ACCEPT_CONTEXT = 28683, &
        IPPROTO_IPV6 = 41, IPV6_V6ONLY = 27, IPPROTO_TCP = 6, TCP_NODELAY = 1, AF_UNIX = 1
    integer(c_int), parameter :: WOULD_BLOCK = 10035, RESET = 10054, REFUSED = 10061, IO_PENDING = 997, OLD_SYSTEM = 127
    integer(c_long), parameter :: FIONBIO = -2147195266_c_long
    integer(DW), parameter :: OVERLAPPED_PRIVATE = 129, SYSTEM_FOLDER_ONLY = 2048
    integer(c_short), parameter :: POLL_READ = 256, POLL_WRITE = 16
    integer(DW), parameter :: ADDRESS_ROOM = 144        ! the longest is that of a local connection

    type, bind(C) :: addrinfo_t
        integer(c_int) :: flags = 0, family = 0, kind = SOCK_STREAM, protocol = 0
        integer(c_size_t) :: length = 0
        type(c_ptr) :: name = c_null_ptr, address = c_null_ptr, next = c_null_ptr
    end type addrinfo_t

    type, bind(C) :: pollfd_t
        integer(HND) :: socket = INVALID
        integer(c_short) :: events = 0, revents = 0
    end type pollfd_t

    abstract interface
        integer(c_int) function startup_i(version, data) bind(C)
            import :: c_int, c_short, c_char
            integer(c_short), value :: version
            character(kind=c_char), intent(out) :: data(*)
        end function startup_i

        integer(c_int) function error_i() bind(C)
            import :: c_int
        end function error_i

        integer(c_int) function getaddrinfo_i(host, service, hints, list) bind(C)
            import :: c_int, c_char, c_ptr, addrinfo_t
            character(kind=c_char), intent(in) :: host(*), service(*)
            type(addrinfo_t), intent(in) :: hints
            type(c_ptr), intent(out) :: list
        end function getaddrinfo_i

        subroutine freeaddrinfo_i(list) bind(C)
            import :: c_ptr
            type(c_ptr), value :: list
        end subroutine freeaddrinfo_i

        integer(HND) function socket_i(family, kind, protocol, info, group, flags) bind(C)
            import :: c_int, c_ptr, DW, HND
            integer(c_int), value :: family, kind, protocol, group
            type(c_ptr), value :: info
            integer(DW), value :: flags
        end function socket_i

        integer(c_int) function address_i(s, address, length) bind(C)
            import :: c_int, c_ptr, HND
            integer(HND), value :: s
            type(c_ptr), value :: address
            integer(c_int), value :: length
        end function address_i

        integer(c_int) function number_i(s, number) bind(C)
            import :: c_int, HND
            integer(HND), value :: s
            integer(c_int), value :: number
        end function number_i

        integer(HND) function accept_i(s, address, length) bind(C)
            import :: c_ptr, HND
            integer(HND), value :: s
            type(c_ptr), value :: address, length
        end function accept_i

        integer(c_int) function name_i(s, address, length) bind(C)
            import :: c_int, c_int8_t, HND
            integer(HND), value :: s
            integer(c_int8_t), intent(out) :: address(*)
            integer(c_int), intent(inout) :: length
        end function name_i

        integer(c_int) function set_option_i(s, level, name, value, length) bind(C)
            import :: c_int, c_ptr, HND
            integer(HND), value :: s
            integer(c_int), value :: level, name, length
            type(c_ptr), value :: value
        end function set_option_i

        integer(c_int) function get_option_i(s, level, name, value, length) bind(C)
            import :: c_int, HND
            integer(HND), value :: s
            integer(c_int), value :: level, name
            integer(c_int), intent(inout) :: value, length
        end function get_option_i

        integer(c_int) function control_i(s, command, value) bind(C)
            import :: c_int, c_long, HND
            integer(HND), value :: s
            integer(c_long), value :: command
            integer(c_long), intent(inout) :: value
        end function control_i

        integer(c_int) function control_block_i(s, command, input, n_input, output, n_output, got, token, done) bind(C)
            import :: c_int, c_ptr, DW, HND
            integer(HND), value :: s
            integer(DW), value :: command, n_input, n_output
            type(c_ptr), value :: input, output, token, done
            integer(DW), intent(out) :: got
        end function control_block_i

        integer(c_int) function send_i(s, buffer, n, flags) bind(C)
            import :: c_int, c_char, HND
            integer(HND), value :: s
            character(kind=c_char), intent(in) :: buffer(*)
            integer(c_int), value :: n, flags
        end function send_i

        integer(c_int) function receive_i(s, buffer, n, flags) bind(C)
            import :: c_int, c_char, HND
            integer(HND), value :: s
            character(kind=c_char), intent(inout) :: buffer(*)
            integer(c_int), value :: n, flags
        end function receive_i

        integer(c_int) function send_to_i(s, buffer, n, flags, address, length) bind(C)
            import :: c_int, c_char, c_ptr, HND
            integer(HND), value :: s
            character(kind=c_char), intent(in) :: buffer(*)
            integer(c_int), value :: n, flags, length
            type(c_ptr), value :: address
        end function send_to_i

        integer(c_int) function receive_from_i(s, buffer, n, flags, address, length) bind(C)
            import :: c_int, c_int8_t, c_char, HND
            integer(HND), value :: s
            character(kind=c_char), intent(inout) :: buffer(*)
            integer(c_int), value :: n, flags
            integer(c_int8_t), intent(out) :: address(*)
            integer(c_int), intent(inout) :: length
        end function receive_from_i

        integer(c_int) function getnameinfo_i(address, length, host, host_room, service, service_room, flags) bind(C)
            import :: c_int, c_int8_t, c_char
            integer(c_int8_t), intent(in) :: address(*)
            integer(c_int), value :: length, host_room, service_room, flags
            character(kind=c_char), intent(out) :: host(*), service(*)
        end function getnameinfo_i

        integer(c_int) function close_i(s) bind(C)
            import :: c_int, HND
            integer(HND), value :: s
        end function close_i

        integer(c_int) function poll_i(items, n, ms) bind(C)
            import :: c_int, c_long, pollfd_t
            type(pollfd_t), intent(inout) :: items(*)
            integer(c_long), value :: n
            integer(c_int), value :: ms
        end function poll_i

        integer(c_int) function accept_ex_i(listener, accepted, buffer, data_room, own_room, other_room, got, &
                token) bind(C)
            import :: c_int, c_ptr, DW, HND
            integer(HND), value :: listener, accepted
            type(c_ptr), value :: buffer, token
            integer(DW), value :: data_room, own_room, other_room
            integer(DW), intent(out) :: got
        end function accept_ex_i
    end interface

    interface
        function w_load(name, file, flags) bind(C, name='LoadLibraryExA') result(h)
            import :: c_char, DW, HND
            character(kind=c_char), intent(in) :: name(*)
            integer(HND), value :: file
            integer(DW), value :: flags
            integer(HND) :: h
        end function w_load

        function w_address(library, name) bind(C, name='GetProcAddress') result(address)
            import :: c_char, HND, c_funptr
            integer(HND), value :: library
            character(kind=c_char), intent(in) :: name(*)
            type(c_funptr) :: address
        end function w_address

        function w_last_error() bind(C, name='GetLastError') result(e)
            import :: DW
            integer(DW) :: e
        end function w_last_error
    end interface

    procedure(error_i), pointer, save :: s_error => null()
    procedure(getaddrinfo_i), pointer, save :: s_getaddrinfo => null()
    procedure(freeaddrinfo_i), pointer, save :: s_freeaddrinfo => null()
    procedure(socket_i), pointer, save :: s_socket => null()
    procedure(address_i), pointer, save :: s_connect => null(), s_bind => null()
    procedure(number_i), pointer, save :: s_listen => null(), s_shutdown => null()
    procedure(accept_i), pointer, save :: s_accept => null()
    procedure(name_i), pointer, save :: s_name => null(), s_partner => null()
    procedure(set_option_i), pointer, save :: s_set_option => null()
    procedure(get_option_i), pointer, save :: s_get_option => null()
    procedure(control_i), pointer, save :: s_control => null()
    procedure(control_block_i), pointer, save :: s_control_block => null()
    procedure(send_i), pointer, save :: s_send => null()
    procedure(receive_i), pointer, save :: s_receive => null()
    procedure(send_to_i), pointer, save :: s_send_to => null()
    procedure(receive_from_i), pointer, save :: s_receive_from => null()
    procedure(getnameinfo_i), pointer, save :: s_getnameinfo => null()
    procedure(close_i), pointer, save :: s_close => null()
    procedure(poll_i), pointer, save :: s_poll => null()
    procedure(accept_ex_i), pointer, save :: s_accept_ex => null()

contains

    integer(c_int) function load() result(e)
        !! Every socket begins here. Two threads that load at the same time
        !! store the same addresses.
        logical, save :: is_ready = .false.
        procedure(startup_i), pointer :: startup
        character(kind=c_char) :: data(512)
        integer(HND) :: sockets, extension
        logical :: complete
        e = 0
        if (is_ready) return
        complete = .true.
        sockets = w_load('ws2_32.dll' // c_null_char, 0_HND, SYSTEM_FOLDER_ONLY)
        if (sockets == 0) then
            e = w_last_error()
            return
        end if
        extension = w_load('mswsock.dll' // c_null_char, 0_HND, SYSTEM_FOLDER_ONLY)
        if (extension == 0) then
            e = w_last_error()
            return
        end if
        call c_f_procpointer(address('WSAGetLastError'), s_error)
        call c_f_procpointer(address('getaddrinfo'), s_getaddrinfo)
        call c_f_procpointer(address('freeaddrinfo'), s_freeaddrinfo)
        call c_f_procpointer(address('WSASocketW'), s_socket)
        call c_f_procpointer(address('connect'), s_connect)
        call c_f_procpointer(address('bind'), s_bind)
        call c_f_procpointer(address('listen'), s_listen)
        call c_f_procpointer(address('shutdown'), s_shutdown)
        call c_f_procpointer(address('accept'), s_accept)
        call c_f_procpointer(address('getsockname'), s_name)
        call c_f_procpointer(address('getpeername'), s_partner)
        call c_f_procpointer(address('WSAIoctl'), s_control_block)
        call c_f_procpointer(address('setsockopt'), s_set_option)
        call c_f_procpointer(address('getsockopt'), s_get_option)
        call c_f_procpointer(address('ioctlsocket'), s_control)
        call c_f_procpointer(address('send'), s_send)
        call c_f_procpointer(address('recv'), s_receive)
        call c_f_procpointer(address('sendto'), s_send_to)
        call c_f_procpointer(address('recvfrom'), s_receive_from)
        call c_f_procpointer(address('getnameinfo'), s_getnameinfo)
        call c_f_procpointer(address('closesocket'), s_close)
        call c_f_procpointer(address('WSAPoll'), s_poll)
        call c_f_procpointer(address('WSAStartup'), startup)
        sockets = extension
        call c_f_procpointer(address('AcceptEx'), s_accept_ex)
        if (.not. complete) then
            e = OLD_SYSTEM
            return
        end if
        e = startup(514_c_short, data)
        is_ready = e == 0
    contains
        type(c_funptr) function address(name)
            character(*), intent(in) :: name
            address = w_address(sockets, name // c_null_char)
            if (.not. c_associated(address)) complete = .false.
        end function address
    end function load

    integer(c_int) function net_connect(host, port, deadline, handle) result(e)
        character(*), intent(in) :: host
        integer, intent(in) :: port
        integer(int64), intent(in) :: deadline
        integer(int64), intent(inout) :: handle
        type(addrinfo_t), pointer :: item
        type(c_ptr) :: list, next
        integer(int64) :: now, until
        integer(HND) :: s
        integer(c_int) :: ignored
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
            e = make_socket(item%family, s)
            if (e /= 0) cycle
            if (s_connect(s, item%address, int(item%length, c_int)) /= 0) e = s_error()
            if (e == WOULD_BLOCK) then
                e = wait_for(s, POLL_WRITE, until)
                if (e == 0) e = socket_error(s)
            end if
            if (e == 0) then
                handle = s
                exit
            end if
            ignored = s_close(s)
        end do
        call s_freeaddrinfo(list)
        if (e == REFUSED) e = NET_NOBODY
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
        integer(HND) :: s
        integer(c_int) :: ignored
        integer(c_int), target :: on
        integer(c_int8_t) :: own(128)
        e = find(address, port, addrinfo_t(flags=AI_PASSIVE), list)
        if (e /= 0) return
        call c_f_pointer(list, item)
        e = make_socket(item%family, s)
        if (e == 0) then
            ! otherwise another program could take the port over
            on = 1
            ignored = s_set_option(s, SOL_SOCKET, SO_EXCLUSIVEADDRUSE, c_loc(on), 4_c_int)
            on = 0
            if (item%family == AF_INET6) ignored = s_set_option(s, IPPROTO_IPV6, IPV6_V6ONLY, c_loc(on), 4_c_int)
            if (s_bind(s, item%address, int(item%length, c_int)) /= 0) then
                e = s_error()
            else if (s_listen(s, BACKLOG) /= 0) then
                e = s_error()
            else
                e = own_address(s, own)
            end if
            if (e == 0) then
                handle = s
                actual_port = 256 * iand(int(own(3)), 255) + iand(int(own(4)), 255)
            else
                ignored = s_close(s)
            end if
        end if
        call s_freeaddrinfo(list)
    end function listen_at

    integer(c_int) function net_connect_local(name, deadline, handle) result(e)
        character(*), intent(in) :: name
        integer(int64), intent(in) :: deadline
        integer(int64), intent(inout) :: handle
        character(kind=c_char), target :: address(110)
        integer(HND) :: s
        integer(c_int) :: ignored
        e = load()
        if (e == 0) e = make_socket(AF_UNIX, s)
        if (e /= 0) return
        call name_address(name, address)
        if (s_connect(s, c_loc(address), size(address, kind=c_int)) /= 0) e = s_error()
        if (e == WOULD_BLOCK) then
            e = wait_for(s, POLL_WRITE, deadline)
            if (e == 0) e = socket_error(s)
        end if
        if (e == REFUSED) e = NET_NOBODY
        if (e == 0) then
            handle = s
        else
            ignored = s_close(s)
        end if
    end function net_connect_local

    integer(c_int) function net_listen_local(name, handle) result(e)
        character(*), intent(in) :: name
        integer(int64), intent(inout) :: handle
        character(kind=c_char), target :: address(110)
        integer(HND) :: s
        integer(c_int) :: ignored
        e = load()
        if (e == 0) e = make_socket(AF_UNIX, s)
        if (e /= 0) return
        call name_address(name, address)
        if (s_bind(s, c_loc(address), size(address, kind=c_int)) /= 0) then
            e = s_error()
        else if (s_listen(s, BACKLOG) /= 0) then
            e = s_error()
        end if
        if (e == 0) then
            handle = s
        else
            ignored = s_close(s)
        end if
    end function net_listen_local

    integer(c_int) function net_partner(handle, name) result(e)
        integer(int64), intent(in) :: handle
        character(len=:), allocatable, intent(inout) :: name
        associate (unused => handle, unused_too => name); end associate
        e = NET_UNSAID
    end function net_partner

    subroutine name_address(name, address)
        !! struct sockaddr_un. The name is UTF-8 and ends with a NUL.
        character(*), intent(in) :: name
        character(kind=c_char), intent(out) :: address(110)
        integer :: k
        address = c_null_char
        address(1) = achar(AF_UNIX)
        do k = 1, len(name)
            address(k + 2) = name(k:k)
        end do
    end subroutine name_address

    integer(c_int) function net_accept(listener, deadline, handle) result(e)
        integer(int64), intent(in) :: listener, deadline
        integer(int64), intent(inout) :: handle
        integer(HND) :: s
        do
            s = s_accept(int(listener, HND), c_null_ptr, c_null_ptr)
            e = 0
            if (s == INVALID) e = s_error()
            if (e == RESET) cycle               ! the other side has given up
            if (e /= WOULD_BLOCK) exit
            e = wait_for(int(listener, HND), POLL_READ, deadline)
            if (e /= 0) return
        end do
        if (e /= 0) return
        call prepare(s)
        handle = s
    end function net_accept

    integer(c_int) function net_accept_begin(listener, accepted, buffer, token) result(e)
        !! Accepts for a queue. The buffer takes the two addresses.
        integer(int64), intent(in) :: listener
        integer(int64), intent(inout) :: accepted
        type(c_ptr), intent(in) :: buffer, token
        integer(c_int8_t) :: own(128)
        integer(HND) :: s
        integer(DW) :: got
        integer(c_int) :: ignored
        e = own_address(int(listener, HND), own)
        if (e /= 0) return
        e = make_socket(iand(int(own(1), c_int), 255), s)
        if (e /= 0) return
        accepted = s
        if (s_accept_ex(int(listener, HND), s, buffer, 0_DW, ADDRESS_ROOM, ADDRESS_ROOM, got, token) /= 0) return
        e = s_error()
        if (e == IO_PENDING) then
            e = 0
            return
        end if
        ignored = s_close(s)
        accepted = NO_HANDLE
    end function net_accept_begin

    integer(c_int) function net_accept_end(listener, accepted) result(e)
        integer(int64), intent(in) :: listener, accepted
        integer(HND), target :: s
        s = int(listener, HND)
        e = 0
        if (s_set_option(int(accepted, HND), SOL_SOCKET, SO_UPDATE_ACCEPT_CONTEXT, c_loc(s), 8_c_int) /= 0) &
            e = s_error()
        if (e == 0) call prepare(int(accepted, HND))
    end function net_accept_end

    integer(c_int) function net_send(handle, text, deadline) result(e)
        integer(int64), intent(in) :: handle, deadline
        character(*), intent(in) :: text
        integer(int64) :: done
        integer(c_int) :: n
        done = 0
        e = 0
        do while (done < len(text, int64))
            n = int(min(len(text, int64) - done, 1048576_int64), c_int)
            n = s_send(int(handle, HND), text(done + 1:done + n), n, 0_c_int)
            if (n >= 0) then
                done = done + n
                cycle
            end if
            e = s_error()
            if (e == WOULD_BLOCK) e = wait_for(int(handle, HND), POLL_WRITE, deadline)
            if (e /= 0) return
        end do
        e = 0
    end function net_send

    integer(c_int) function net_receive(handle, buffer, deadline, got) result(e)
        integer(int64), intent(in) :: handle, deadline
        character(*), intent(inout) :: buffer
        integer(int64), intent(inout) :: got
        do
            got = s_receive(int(handle, HND), buffer, len(buffer, c_int), 0_c_int)
            e = 0
            if (got >= 0) return
            e = s_error()
            if (e == WOULD_BLOCK) e = wait_for(int(handle, HND), POLL_READ, deadline)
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
        integer(HND) :: s
        integer(c_int) :: ignored
        integer(c_int), target :: on
        integer(c_int8_t) :: own(128)
        e = find(address, port, addrinfo_t(flags=AI_PASSIVE, kind=SOCK_DGRAM), list)
        if (e /= 0) return
        call c_f_pointer(list, item)
        e = make_socket(item%family, s, SOCK_DGRAM)
        if (e == 0) then
            ! without a group another program must not take the port over
            on = 1
            ignored = s_set_option(s, SOL_SOCKET, merge(SO_REUSEADDR, SO_EXCLUSIVEADDRUSE, len(group) > 0), &
                c_loc(on), 4_c_int)
            if (s_bind(s, item%address, int(item%length, c_int)) /= 0) then
                e = s_error()
            else
                e = own_address(s, own)
            end if
            if (e == 0 .and. len(group) > 0) e = join(s, group)
            if (e == 0) then
                handle = s
                actual_port = 256 * iand(int(own(3)), 255) + iand(int(own(4)), 255)
                family = item%family
            else
                ignored = s_close(s)
            end if
        end if
        call s_freeaddrinfo(list)
    end function net_open_datagrams

    integer(c_int) function join(s, group) result(e)
        integer(HND), intent(in) :: s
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
        if (s_set_option(s, IPPROTO_IP, IP_ADD_MEMBERSHIP, c_loc(request), 8_c_int) /= 0) e = s_error()
        call s_freeaddrinfo(list)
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
            if (s_send_to(int(handle, HND), text, len(text, c_int), 0_c_int, item%address, &
                int(item%length, c_int)) >= 0) exit
            e = s_error()
            if (e == WOULD_BLOCK) e = wait_for(int(handle, HND), POLL_WRITE, deadline)
            if (e /= 0) exit
        end do
        call s_freeaddrinfo(list)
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
            got = s_receive_from(int(handle, HND), buffer, len(buffer, c_int), 0_c_int, address, length)
            e = 0
            if (got >= 0) exit
            e = s_error()
            ! only says that nobody took an earlier message
            if (e == RESET) cycle
            if (e == WOULD_BLOCK) e = wait_for(int(handle, HND), POLL_READ, deadline)
            if (e /= 0) return
        end do
        if (s_getnameinfo(address, length, name, size(name, kind=c_int), service, size(service, kind=c_int), &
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
        if (s_shutdown(int(handle, HND), SD_SEND) /= 0) e = s_error()
    end function net_finish

    integer(c_int) function net_close(handle) result(e)
        integer(int64), intent(in) :: handle
        e = 0
        if (s_close(int(handle, HND)) /= 0) e = s_error()
    end function net_close

    integer(c_int) function find(host, port, hints, list, reason) result(e)
        character(*), intent(in) :: host
        integer, intent(in) :: port
        type(addrinfo_t), intent(in) :: hints
        type(c_ptr), intent(out) :: list
        integer(c_int), intent(out), optional :: reason
        character(len=12) :: service
        list = c_null_ptr
        if (present(reason)) reason = 0
        e = load()
        if (e /= 0) return
        write (service, '(i0)') port
        e = s_getaddrinfo(host // c_null_char, trim(service) // c_null_char, hints, list)
        if (present(reason)) reason = e
        if (e /= 0) e = NET_UNKNOWN_HOST
    end function find

    integer(c_int) function make_socket(family, s, kind) result(e)
        !! For connections, unless `kind` says otherwise.
        integer(c_int), intent(in) :: family
        integer(HND), intent(out) :: s
        integer(c_int), intent(in), optional :: kind
        integer(c_int) :: which, protocol
        which = SOCK_STREAM
        if (present(kind)) which = kind
        protocol = 0
        if (which == SOCK_STREAM .and. family /= AF_UNIX) protocol = IPPROTO_TCP
        e = 0
        s = s_socket(family, which, protocol, c_null_ptr, 0_c_int, OVERLAPPED_PRIVATE)
        if (s == INVALID) then
            e = s_error()
        else
            call prepare(s)
        end if
    end function make_socket

    subroutine prepare(s)
        !! Small messages leave at once.
        integer(HND), intent(in) :: s
        integer(c_int), target :: on
        integer(c_long) :: mode
        integer(c_int) :: ignored
        on = 1
        mode = 1
        ignored = s_control(s, FIONBIO, mode)
        ignored = s_set_option(s, IPPROTO_TCP, TCP_NODELAY, c_loc(on), 4_c_int)
    end subroutine prepare

    integer(c_int) function own_address(s, own) result(e)
        integer(HND), intent(in) :: s
        integer(c_int8_t), intent(out) :: own(128)
        integer(c_int) :: length
        length = size(own)
        e = 0
        if (s_name(s, own, length) /= 0) e = s_error()
    end function own_address

    integer(c_int) function socket_error(s) result(e)
        !! How the attempt to connect ended.
        integer(HND), intent(in) :: s
        integer(c_int) :: length
        length = 4
        e = 0
        if (s_get_option(s, SOL_SOCKET, SO_ERROR, e, length) /= 0) e = s_error()
    end function socket_error

    integer(c_int) function wait_for(s, events, deadline) result(e)
        integer(HND), intent(in) :: s
        integer(c_short), intent(in) :: events
        integer(int64), intent(in) :: deadline
        type(pollfd_t) :: item(1)
        integer(int64) :: rest
        integer(c_int) :: rc, ms
        item(1)%socket = s
        item(1)%events = events
        do
            rest = -1
            ms = -1
            if (deadline >= 0) then
                rest = max(0_int64, deadline - time_steady())
                ms = int(min((rest + 999999) / 1000000, 2147483647_int64), c_int)
            end if
            rc = s_poll(item, 1_c_long, ms)
            e = 0
            if (rc > 0) return
            if (rc < 0) then
                e = s_error()
                return
            else if (rest == 0) then
                e = NET_LATE
                return
            end if
        end do
    end function wait_for
#endif
end module fortstd_network_windows
