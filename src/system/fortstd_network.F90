module fortstd_network
    !! Connections over TCP, and with a file as their name between programs on
    !! this computer. Single messages over UDP. Every operation that waits takes a limit in
    !! nanoseconds and gives STD_ERR_BUSY after it. To wait for several
    !! connections, programs and other sources at once, give them to a queue of
    !! `fortstd_program`. Nothing is encrypted.
    use iso_c_binding, only: c_int
    use iso_fortran_env, only: int64
    use fortstd_status
    use fortstd_system, only: system_can, time_steady, file_open, file_close, file_lock, file_info, file_remove, &
        CAN_USE_NETWORK, OPEN_READ_WRITE, CREATE_IF_MISSING, KIND_OTHER
    use fortstd_system_types, only: NO_HANDLE, file_info_t
    use fortstd_network_types
    use fortstd_host, only: report, usable
    use fortstd_shared, only: shared_memory_t
    ! As in fortstd_host, one of the three has contents.
    use fortstd_network_posix
    use fortstd_network_windows
    use fortstd_network_fortos
    use fortstd_network_none
    implicit none
    private

    public :: connection_t, datagrams_t, listener_t
    public :: network_connect, network_listen, network_accept, network_send, network_receive, &
        network_finish, network_close, network_connect_local, network_listen_local, &
        network_partner
    public :: datagrams_open, datagrams_send, datagrams_receive
    public :: conclude, deadline_of, is_open, possible      ! for fortstd_ready

    integer(int64), parameter :: LONGEST = 2_int64**62     ! 146 years, so that no deadline overflows

    interface network_close
        module procedure close_connection, close_datagrams, close_listener
    end interface network_close

contains

    subroutine network_connect(connection, host, port, status, limit)
        !! To a name or an address such as 127.0.0.1 or ::1. All addresses of a
        !! name are tried in turn. The limit does not cover the search for the
        !! name, which only the system can end. STD_ERR_NOT_FOUND if it has no
        !! address or no program listens there.
        type(connection_t), intent(out) :: connection
        character(*), intent(in) :: host
        integer, intent(in) :: port
        type(status_t), intent(out) :: status
        integer(int64), intent(in), optional :: limit
        if (.not. possible(port, 1, 'connect', status)) return
        if (.not. usable(host, 'connect', status)) return
        call conclude(net_connect(host, port, deadline_of(limit), connection%handle), &
            'connect to ' // host, status)
    end subroutine network_connect

    subroutine network_listen(listener, port, status, address)
        !! Port 0 stands for a free one, which is then in `listener%port`. Only
        !! programs on this computer can connect, unless `address` is one of its
        !! addresses in the network, or empty for all of them.
        type(listener_t), intent(out) :: listener
        integer, intent(in) :: port
        type(status_t), intent(out) :: status
        character(*), intent(in), optional :: address
        character(len=:), allocatable :: from
        from = '127.0.0.1'
        if (present(address)) from = address
        if (.not. possible(port, 0, 'listen', status)) return
        if (len(from) > 0) then
            if (.not. usable(from, 'listen', status)) return
        end if
        call conclude(net_listen(from, port, listener%handle, listener%port), 'listen', status)
    end subroutine network_listen

    subroutine network_connect_local(connection, name, status, limit)
        !! To the program of this computer that listens at the file `name`.
        !! STD_ERR_NOT_FOUND if none does.
        type(connection_t), intent(out) :: connection
        character(*), intent(in) :: name
        type(status_t), intent(out) :: status
        integer(int64), intent(in), optional :: limit
        if (.not. is_name(name, 'connect', status)) return
        call conclude(net_connect_local(name, deadline_of(limit), connection%handle), &
            'connect to ' // name, status)
    end subroutine network_connect_local

    subroutine network_listen_local(listener, name, status)
        !! Creates `name`, at most 103 bytes long, for programs of the same
        !! user, on Windows for all who may use the folder. STD_ERR_BUSY if
        !! another program listens there. What a program left that has crashed
        !! is replaced. An empty file `name`.lock stays in the folder. On FortOS
        !! `name` is no file but one of at most 32 bytes that the kernel keeps.
        type(listener_t), intent(out) :: listener
        character(*), intent(in) :: name
        type(status_t), intent(out) :: status
        type(file_info_t) :: info
        type(status_t) :: other
        if (.not. is_name(name, 'listen', status)) return
#ifdef FORTSTD_FORTOS
        ! The kernel keeps the names and forgets them with their program
        call conclude(net_listen_local(name, listener%handle), 'listen at ' // name, status)
#else
        call file_open(listener%lock, name // '.lock', OPEN_READ_WRITE, status, CREATE_IF_MISSING, &
            permissions=int(o'600'))
        if (.not. status%ok()) return
        call file_lock(listener%lock, status, wait=.false.)
        if (status%ok()) then
            call file_info(name, info, other, follow=.false.)
            if (other%ok() .and. info%kind /= KIND_OTHER) then
                status = status_fail(STD_ERR_EXISTS, 'listen at ' // name // ': there is another file')
            else
                if (other%ok()) call file_remove(name, status)
                if (status%ok()) call conclude(net_listen_local(name, listener%handle), &
                    'listen at ' // name, status)
            end if
        end if
        if (status%ok()) then
            listener%name = name
        else
            call file_close(listener%lock, other)
        end if
#endif
    end subroutine network_listen_local

    subroutine network_partner(connection, name, status)
        !! The name of the program that has opened an accepted local connection,
        !! without folders, from the system and not from the program. STD_ERR_NOT_FOUND
        !! if it has ended, STD_ERR_UNSUPPORTED where the system does not say.
        type(connection_t), intent(in) :: connection
        character(len=:), allocatable, intent(out) :: name
        type(status_t), intent(out) :: status
        name = ''
        if (.not. possible(1, 1, 'name of the partner', status)) return
        call conclude(net_partner(connection%handle, name), 'name of the partner', status)
        name = name(index(name, '/', back=.true.) + 1:)
    end subroutine network_partner

    logical function is_name(name, action, status)
        character(*), intent(in) :: name, action
        type(status_t), intent(out) :: status
        is_name = possible(1, 1, action, status)
        if (is_name) is_name = usable(name, action, status)
        if (is_name .and. len(name) > LONGEST_NAME) then
            is_name = .false.
            status = status_fail(STD_ERR_ARGUMENT, action // ': the name has more than 103 bytes')
        end if
    end function is_name

    subroutine network_accept(connection, listener, status, limit)
        type(connection_t), intent(out) :: connection
        type(listener_t), intent(in) :: listener
        type(status_t), intent(out) :: status
        integer(int64), intent(in), optional :: limit
        if (.not. is_open(listener%handle, 'accept', status)) return
        call conclude(net_accept(listener%handle, deadline_of(limit), connection%handle), 'accept', status)
    end subroutine network_accept

    subroutine network_send(connection, text, status, limit, memory)
        !! Returns once the system has taken all of `text`. That does not mean
        !! that the other side has it. After an error or the limit a part may
        !! have been sent, so the connection is only good for closing. A local
        !! connection takes the right to `memory` along, which arrives with the
        !! text (`event%memory`). Elsewhere than on FortOS its name is enough.
        type(connection_t), intent(in) :: connection
        character(*), intent(in) :: text
        type(status_t), intent(out) :: status
        integer(int64), intent(in), optional :: limit
        type(shared_memory_t), intent(in), optional :: memory
        if (.not. is_open(connection%handle, 'send', status)) return
#ifdef FORTSTD_FORTOS
        if (present(memory)) then
            call conclude(net_send(connection%handle, text, deadline_of(limit), memory%handle), 'send', status)
            return
        end if
#endif
        call conclude(net_send(connection%handle, text, deadline_of(limit)), 'send', status)
    end subroutine network_send

    subroutine network_receive(connection, text, status, limit)
        !! What has arrived, at most 64 KiB, as soon as there is something. An
        !! empty text with a good status means that the other side has finished.
        type(connection_t), intent(in) :: connection
        character(len=:), allocatable, intent(out) :: text
        type(status_t), intent(out) :: status
        integer(int64), intent(in), optional :: limit
        character(len=65536) :: buffer
        integer(int64) :: got
        text = ''
        if (.not. is_open(connection%handle, 'receive', status)) return
        got = 0
        call conclude(net_receive(connection%handle, buffer, deadline_of(limit), got), 'receive', status)
        if (got > 0) text = buffer(1:got)
    end subroutine network_receive

    subroutine network_finish(connection, status)
        !! The other side sees the end of what this one sends. Receiving goes on.
        type(connection_t), intent(in) :: connection
        type(status_t), intent(out) :: status
        if (.not. is_open(connection%handle, 'finish', status)) return
        call conclude(net_finish(connection%handle), 'finish', status)
    end subroutine network_finish

    subroutine close_connection(connection, status)
        !! What was sent before still arrives, unless something of the other side
        !! was left unread. Take the connection out of its queue first.
        type(connection_t), intent(inout) :: connection
        type(status_t), intent(out) :: status
        if (connection%handle == NO_HANDLE) return
        call conclude(net_close(connection%handle), 'close', status)
        connection%handle = NO_HANDLE
    end subroutine close_connection

    subroutine close_listener(listener, status)
        type(listener_t), intent(inout) :: listener
        type(status_t), intent(out) :: status
        type(status_t) :: other
        if (listener%handle == NO_HANDLE) return
        if (allocated(listener%name)) call file_remove(listener%name, other)
        call conclude(net_close(listener%handle), 'close', status)
        ! only now another program may take the name
        if (allocated(listener%name)) call file_close(listener%lock, other)
        listener = listener_t()
    end subroutine close_listener

    subroutine datagrams_open(datagrams, status, port, address, group)
        !! Without `port` the system chooses one, which is then in
        !! `datagrams%port`. Only programs on this computer can be reached,
        !! unless `address` is one of its addresses in the network, or 0.0.0.0
        !! for all IPv4 addresses, or :: for all IPv6 addresses. With `group`,
        !! such as 224.0.0.251, what others send to this IPv4 address of many
        !! computers arrives too, and several programs can have the port, so
        !! what is sent to one of them alone may reach another.
        type(datagrams_t), intent(out) :: datagrams
        type(status_t), intent(out) :: status
        integer, intent(in), optional :: port
        character(*), intent(in), optional :: address, group
        character(len=:), allocatable :: own, joined
        integer :: wanted
        own = '127.0.0.1'
        if (present(address)) own = address
        joined = ''
        if (present(group)) joined = group
        wanted = 0
        if (present(port)) wanted = port
        if (.not. possible(wanted, 0, 'open', status)) return
        call conclude(net_open_datagrams(own, joined, wanted, datagrams%handle, datagrams%port, datagrams%family), &
            'open', status)
    end subroutine datagrams_open

    subroutine datagrams_send(datagrams, text, host, port, status, limit)
        !! One message, at most 65507 bytes long. Nobody says whether it
        !! arrives. The host can stand for a group of computers, such as
        !! 224.0.0.251.
        type(datagrams_t), intent(in) :: datagrams
        character(*), intent(in) :: text, host
        integer, intent(in) :: port
        type(status_t), intent(out) :: status
        integer(int64), intent(in), optional :: limit
        if (.not. is_open(datagrams%handle, 'send', status)) return
        if (.not. possible(port, 1, 'send', status)) return
        call conclude(net_send_to(datagrams%handle, datagrams%family, host, port, text, deadline_of(limit)), &
            'send', status)
    end subroutine datagrams_send

    subroutine datagrams_receive(datagrams, text, host, port, status, limit)
        !! The next message and where it comes from, for an answer. It can be
        !! empty.
        type(datagrams_t), intent(in) :: datagrams
        character(len=:), allocatable, intent(out) :: text, host
        integer, intent(out) :: port
        type(status_t), intent(out) :: status
        integer(int64), intent(in), optional :: limit
        character(len=65536) :: buffer
        character(len=64) :: address
        integer(int64) :: got
        text = ''
        host = ''
        port = 0
        if (.not. is_open(datagrams%handle, 'receive', status)) return
        got = 0
        address = ''
        call conclude(net_receive_from(datagrams%handle, buffer, deadline_of(limit), got, address, port), &
            'receive', status)
        if (.not. status%ok()) return
        text = buffer(:got)
        host = trim(address)
    end subroutine datagrams_receive

    subroutine close_datagrams(datagrams, status)
        type(datagrams_t), intent(inout) :: datagrams
        type(status_t), intent(out) :: status
        if (datagrams%handle == NO_HANDLE) return
        call conclude(net_close(datagrams%handle), 'close', status)
        datagrams = datagrams_t()
    end subroutine close_datagrams

    logical function possible(port, least, action, status)
        integer, intent(in) :: port, least
        character(*), intent(in) :: action
        type(status_t), intent(out) :: status
        possible = .false.
        if (.not. system_can(CAN_USE_NETWORK)) then
            status = status_fail(STD_ERR_UNSUPPORTED, action // ': this system has no connections')
        else if (port < least .or. port > 65535) then
            status = status_fail(STD_ERR_ARGUMENT, action // ': no such port')
        else
            possible = .true.
        end if
    end function possible

    logical function is_open(handle, action, status)
        integer(int64), intent(in) :: handle
        character(*), intent(in) :: action
        type(status_t), intent(out) :: status
        is_open = handle /= NO_HANDLE
        if (.not. is_open) status = status_fail(STD_ERR_ARGUMENT, action // ': not open')
    end function is_open

    integer(int64) function deadline_of(limit)
        !! On the steady clock, or -1 for none.
        integer(int64), intent(in), optional :: limit
        deadline_of = -1
        if (present(limit)) deadline_of = time_steady() + min(max(0_int64, limit), LONGEST)
    end function deadline_of

    subroutine conclude(e, action, status)
        integer(c_int), intent(in) :: e
        character(*), intent(in) :: action
        type(status_t), intent(out) :: status
        select case (e)
        case (NET_UNKNOWN_HOST)
            status = status_fail(STD_ERR_NOT_FOUND, action // ': no address found for this name')
        case (NET_NOBODY)
            status = status_fail(STD_ERR_NOT_FOUND, action // ': no program listens there')
        case (NET_UNSAID)
            status = status_fail(STD_ERR_UNSUPPORTED, action // ': this system does not say')
        case (NET_ASK_LATER)
            status = status_fail(STD_ERR_BUSY, action // ': nobody could be asked for this name')
        case (NET_LATE)
            status = status_fail(STD_ERR_BUSY, action // ': not done within the time limit')
        case default
            call report(status, e, action)
        end select
    end subroutine conclude

end module fortstd_network
