module fortstd_network
    !! Connections over TCP. Every operation that waits takes a limit in
    !! nanoseconds and gives STD_ERR_BUSY after it. To wait for several
    !! connections, programs and other sources at once, give them to a queue of
    !! `fortstd_program`. Nothing is encrypted.
    use iso_c_binding, only: c_int
    use iso_fortran_env, only: int64
    use fortstd_status
    use fortstd_system, only: system_can, time_steady, CAN_USE_NETWORK
    use fortstd_system_types, only: NO_HANDLE
    use fortstd_network_types
    use fortstd_host, only: report, usable
    ! As in fortstd_host, one of the three has contents.
    use fortstd_network_posix
    use fortstd_network_windows
    use fortstd_network_none
    implicit none
    private

    public :: connection_t, listener_t
    public :: network_connect, network_listen, network_accept, network_send, network_receive, &
        network_finish, network_close

    integer(int64), parameter :: LONGEST = 2_int64**62     ! 146 years, so that no deadline overflows

    interface network_close
        module procedure close_connection, close_listener
    end interface network_close

contains

    subroutine network_connect(connection, host, port, status, limit)
        !! To a name or an address such as 127.0.0.1 or ::1. All addresses of a
        !! name are tried in turn. The limit does not cover the search for the
        !! name, which only the system can end. STD_ERR_NOT_FOUND if it has no
        !! address.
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

    subroutine network_accept(connection, listener, status, limit)
        type(connection_t), intent(out) :: connection
        type(listener_t), intent(in) :: listener
        type(status_t), intent(out) :: status
        integer(int64), intent(in), optional :: limit
        if (.not. is_open(listener%handle, 'accept', status)) return
        call conclude(net_accept(listener%handle, deadline_of(limit), connection%handle), 'accept', status)
    end subroutine network_accept

    subroutine network_send(connection, text, status, limit)
        !! Returns once the system has taken all of `text`. That does not mean
        !! that the other side has it. After an error or the limit a part may
        !! have been sent, so the connection is only good for closing.
        type(connection_t), intent(in) :: connection
        character(*), intent(in) :: text
        type(status_t), intent(out) :: status
        integer(int64), intent(in), optional :: limit
        if (.not. is_open(connection%handle, 'send', status)) return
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
        if (listener%handle == NO_HANDLE) return
        call conclude(net_close(listener%handle), 'close', status)
        listener = listener_t()
    end subroutine close_listener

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
        case (NET_LATE)
            status = status_fail(STD_ERR_BUSY, action // ': not done within the time limit')
        case default
            call report(status, e, action)
        end select
    end subroutine conclude

end module fortstd_network
