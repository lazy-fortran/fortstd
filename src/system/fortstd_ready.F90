module fortstd_ready
    !! Many connections in one thread. `ready_wait` tells which of them can be
    !! read or written, and the operations here take what there is and return
    !! at once. Whatever is still there is told again by the next wait.
    !!
    !! One thread adds, changes, removes and waits. Every thread may call
    !! `ready_wake`. For programs, pipes and folders there is the queue of
    !! `fortstd_program`, which reads and writes by itself.
    use iso_fortran_env, only: int64
    use fortstd_network, only: connection_t, listener_t, conclude, deadline_of, is_open, possible
    use fortstd_ready_types
    use fortstd_host, only: usable
    use fortstd_network_types, only: NET_LATE
    use fortstd_status
    use fortstd_string, only: string_list_t
    use fortstd_system_types, only: NO_HANDLE
    ! As in fortstd_host, one of them has contents.
    use fortstd_ready_posix
    use fortstd_ready_windows
    use fortstd_ready_none
    use fortstd_sockets_posix
    use fortstd_sockets_windows
    implicit none
    private

    public :: ready_t, ready_event_t
    public :: ready_open, ready_add, ready_change, ready_remove, ready_wait, ready_wake, ready_close
    public :: network_connect_begin, network_connect_end, network_send_now, network_receive_now
    public :: network_addresses, network_partner_address, network_allow

    interface ready_add
        module procedure add_connection, add_listener
    end interface ready_add

    interface ready_remove
        module procedure remove_connection, remove_listener
    end interface ready_remove

contains

    subroutine ready_open(ready, status)
        type(ready_t), intent(out) :: ready
        type(status_t), intent(out) :: status
        if (.not. possible(1, 1, 'open a set of connections', status)) return
        call conclude(ready_make(ready), 'open a set of connections', status)
        if (.not. status%ok()) call ready_destroy(ready)
    end subroutine ready_open

    subroutine ready_close(ready)
        !! The connections stay open.
        type(ready_t), intent(inout) :: ready
        if (ready%handle /= NO_HANDLE) call ready_destroy(ready)
    end subroutine ready_close

    subroutine add_connection(ready, connection, tag, status, reads, writes)
        !! `tag` is a number of the caller that comes with each event.
        type(ready_t), intent(in) :: ready
        type(connection_t), intent(in) :: connection
        integer(int64), intent(in) :: tag
        type(status_t), intent(out) :: status
        logical, intent(in) :: reads, writes
        if (.not. are_open(ready, connection%handle, status)) return
        call conclude(ready_put(ready, connection%handle, tag, reads, writes, .true.), 'wait for a connection', status)
    end subroutine add_connection

    subroutine add_listener(ready, listener, tag, status)
        !! It can be read when somebody wants to connect.
        type(ready_t), intent(in) :: ready
        type(listener_t), intent(in) :: listener
        integer(int64), intent(in) :: tag
        type(status_t), intent(out) :: status
        if (.not. are_open(ready, listener%handle, status)) return
        call conclude(ready_put(ready, listener%handle, tag, .true., .false., .true.), 'wait for connections', status)
    end subroutine add_listener

    subroutine ready_change(ready, connection, tag, status, reads, writes)
        !! With neither of the two, only its end by an error is told.
        type(ready_t), intent(in) :: ready
        type(connection_t), intent(in) :: connection
        integer(int64), intent(in) :: tag
        type(status_t), intent(out) :: status
        logical, intent(in) :: reads, writes
        if (.not. are_open(ready, connection%handle, status)) return
        call conclude(ready_put(ready, connection%handle, tag, reads, writes, .false.), 'wait for a connection', status)
    end subroutine ready_change

    subroutine remove_connection(ready, connection)
        !! Before it is closed. Events of the last wait may still have its tag.
        type(ready_t), intent(in) :: ready
        type(connection_t), intent(in) :: connection
        type(status_t) :: ignored
        if (.not. are_open(ready, connection%handle, ignored)) return
        call conclude(ready_drop(ready, connection%handle), 'forget a connection', ignored)
    end subroutine remove_connection

    subroutine remove_listener(ready, listener)
        type(ready_t), intent(in) :: ready
        type(listener_t), intent(in) :: listener
        type(status_t) :: ignored
        if (.not. are_open(ready, listener%handle, ignored)) return
        call conclude(ready_drop(ready, listener%handle), 'forget a listener', ignored)
    end subroutine remove_listener

    subroutine ready_wait(ready, events, n, status, limit)
        !! Gives `n` events, at most 256 and the size of `events`. None and a
        !! good status mean that `limit` nanoseconds have passed, `ready_wake`
        !! was called or a signal came. A connection that can be read and
        !! written may come as two events.
        type(ready_t), intent(in) :: ready
        type(ready_event_t), intent(inout) :: events(:)
        integer, intent(out) :: n
        type(status_t), intent(out) :: status
        integer(int64), intent(in), optional :: limit
        n = 0
        if (.not. is_open(ready%handle, 'wait for connections', status)) return
        call conclude(ready_take(ready, events, n, deadline_of(limit)), 'wait for connections', status)
    end subroutine ready_wait

    subroutine ready_wake(ready)
        !! The present wait returns, or the next one if nobody waits.
        type(ready_t), intent(in) :: ready
        type(status_t) :: ignored
        if (ready%handle == NO_HANDLE) return
        call conclude(ready_signal(ready), 'wake', ignored)
    end subroutine ready_wake

    logical function are_open(ready, handle, status)
        type(ready_t), intent(in) :: ready
        integer(int64), intent(in) :: handle
        type(status_t), intent(out) :: status
        are_open = is_open(ready%handle, 'wait for a connection', status)
        if (are_open) are_open = is_open(handle, 'wait for a connection', status)
    end function are_open

    ! operations that return at once

    subroutine network_connect_begin(connection, address, port, status)
        !! To an address in numbers, see `network_addresses`. When the
        !! connection can be written, `network_connect_end` tells the outcome.
        type(connection_t), intent(out) :: connection
        character(*), intent(in) :: address
        integer, intent(in) :: port
        type(status_t), intent(out) :: status
        if (.not. possible(port, 1, 'connect', status)) return
        if (.not. usable(address, 'connect', status)) return
        call conclude(net_connect_begin(address, port, connection%handle), 'connect to ' // address, status)
    end subroutine network_connect_begin

    subroutine network_connect_end(connection, status)
        !! After an error the connection is only good for closing.
        type(connection_t), intent(in) :: connection
        type(status_t), intent(out) :: status
        if (.not. is_open(connection%handle, 'connect', status)) return
        call conclude(net_connect_end(connection%handle), 'connect', status)
    end subroutine network_connect_end

    subroutine network_send_now(connection, text, sent, status)
        !! The first `sent` bytes, as many as the system takes now. None and a
        !! good status mean that the other side has to read first.
        type(connection_t), intent(in) :: connection
        character(*), intent(in) :: text
        integer(int64), intent(out) :: sent
        type(status_t), intent(out) :: status
        sent = 0
        if (.not. is_open(connection%handle, 'send', status)) return
        call conclude(net_send_now(connection%handle, text, sent), 'send', status)
    end subroutine network_send_now

    subroutine network_receive_now(connection, buffer, got, has_finished, status)
        !! What has arrived, into the first `got` characters. The other side
        !! sends no more after `has_finished`.
        type(connection_t), intent(in) :: connection
        character(*), intent(inout) :: buffer
        integer(int64), intent(out) :: got
        logical, intent(out) :: has_finished
        type(status_t), intent(out) :: status
        integer :: e
        got = 0
        has_finished = .false.
        if (.not. is_open(connection%handle, 'receive', status)) return
        if (len(buffer) == 0) return
        e = net_receive_now(connection%handle, buffer, got)
        if (e == NET_LATE) return
        has_finished = e == 0 .and. got == 0
        call conclude(e, 'receive', status)
    end subroutine network_receive_now

    subroutine network_addresses(host, addresses, status)
        !! All addresses of a name in numbers, in the order in which to try
        !! them. It waits for other computers, and `fortstd_lookup` does this
        !! in the background. STD_ERR_NOT_FOUND if there is none, STD_ERR_BUSY
        !! if nobody could be asked now.
        character(*), intent(in) :: host
        type(string_list_t), intent(out) :: addresses
        type(status_t), intent(out) :: status
        if (.not. possible(1, 1, 'find ' // host, status)) return
        if (.not. usable(host, 'find', status)) return
        call conclude(net_addresses(host, addresses), 'find ' // host, status)
    end subroutine network_addresses

    subroutine network_partner_address(connection, address, status)
        !! Of the other side, in numbers. Empty for a local connection. An IPv4
        !! address looks the same however the listener was opened.
        type(connection_t), intent(in) :: connection
        character(len=:), allocatable, intent(out) :: address
        type(status_t), intent(out) :: status
        address = ''
        if (.not. is_open(connection%handle, 'address', status)) return
        call conclude(net_partner_address(connection%handle, address), 'address', status)
        if (index(address, '::ffff:') == 1 .and. index(address, '.') > 0) address = address(8:)
    end subroutine network_partner_address

    subroutine network_allow(count, status)
        !! Linux and macOS first allow a program few open files and connections.
        !! This asks for `count`. STD_ERR_BUSY if the user may only have fewer,
        !! which the program then has.
        integer(int64), intent(in) :: count
        type(status_t), intent(out) :: status
        call conclude(net_allow(count), 'allow more connections', status)
    end subroutine network_allow

end module fortstd_ready
