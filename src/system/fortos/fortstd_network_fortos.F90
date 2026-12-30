module fortstd_network_fortos
#ifdef FORTSTD_FORTOS
    !! Local connections and queues on FortOS (kernel operations 51..53, 57..58).
    use iso_c_binding, only: c_int, c_loc
    use iso_fortran_env, only: int64
    use fortstd_network_types, only: NET_LATE, NET_NOBODY
    use fortstd_system, only: time_steady
    use fortstd_wait_fortos, only: system_call, sleep_fortos, wait_among, ITEM_READ
    implicit none
    private

    public :: net_connect_local, net_listen_local, net_partner
    public :: net_connect, net_listen, net_accept, net_send, net_receive, net_finish, net_close
    public :: net_open_datagrams, net_send_to, net_receive_from

    integer(c_int), parameter :: MISSING = 1, IN_USE = 98, CLOSED = 32
    integer(int64), parameter :: PROCESSES = 5, AT_ONCE = 1, NOT_YET = -2
    integer(int64), parameter :: PART = 65536, MILLISECOND = 1000000_int64

contains

    integer(c_int) function net_connect(host, port, deadline, handle) result(e)
        character(*), intent(in) :: host
        integer, intent(in) :: port
        integer(int64), intent(in) :: deadline
        integer(int64), intent(inout) :: handle
        e = MISSING
    end function net_connect

    integer(c_int) function net_listen(address, port, handle, actual_port) result(e)
        character(*), intent(in) :: address
        integer, intent(in) :: port
        integer(int64), intent(inout) :: handle
        integer, intent(inout) :: actual_port
        e = MISSING
    end function net_listen

    integer(c_int) function net_connect_local(name, deadline, handle) result(e)
        character(*), intent(in), target :: name
        integer(int64), intent(in) :: deadline
        integer(int64), intent(inout) :: handle
        integer(int64) :: answer
        associate (unused => deadline); end associate
        answer = system_call(58, PROCESSES, transfer(c_loc(name), 0_int64), len(name, int64))
        e = NET_NOBODY
        if (answer < 16) return
        handle = answer
        e = 0
    end function net_connect_local

    integer(c_int) function net_listen_local(name, handle) result(e)
        character(*), intent(in), target :: name
        integer(int64), intent(inout) :: handle
        integer(int64) :: answer
        answer = system_call(57, PROCESSES, transfer(c_loc(name), 0_int64), len(name, int64))
        e = IN_USE
        if (answer < 16) return
        handle = answer
        e = 0
    end function net_listen_local

    integer(c_int) function net_partner(handle, name) result(e)
        integer(int64), intent(in) :: handle
        character(len=:), allocatable, intent(inout) :: name
        integer, parameter :: NUMBERS = 40, LENGTH = 60
        character(len=NUMBERS + LENGTH), target :: about
        about = ''
        e = NET_NOBODY
        if (system_call(45, PROCESSES, -handle, transfer(c_loc(about), 0_int64)) <= 0) return
        name = trim(about(NUMBERS + 1:))
        e = 0
    end function net_partner

    logical function has_come(handle, deadline)
        !! Something to read, also the end. No: the time is over.
        integer(int64), intent(in) :: handle, deadline
        integer(int64) :: time
        time = -1
        if (deadline >= 0) time = max(0_int64, deadline - time_steady())
        has_come = wait_among(reshape([ITEM_READ, handle], [2, 1]), time) > 0
    end function has_come

    integer(c_int) function net_accept(listener, deadline, handle) result(e)
        integer(int64), intent(in) :: listener, deadline
        integer(int64), intent(inout) :: handle
        integer(int64), target :: passed
        character(len=1), target :: nothing
        integer(int64) :: answer
        e = NET_LATE
        if (.not. has_come(listener, deadline)) return
        passed = 0
        answer = system_call(52, listener, transfer(c_loc(nothing), 0_int64), 0_int64, &
            transfer(c_loc(passed), 0_int64), AT_ONCE)
        e = CLOSED
        if (answer < 0 .or. passed < 16) return
        handle = passed
        e = 0
    end function net_accept

    integer(c_int) function net_send(handle, text, deadline, memory) result(e)
        !! `memory` goes with the first bytes.
        integer(int64), intent(in) :: handle, deadline
        character(*), intent(in), target :: text
        integer(int64), intent(in), optional :: memory
        integer(int64) :: sent, done, n, passed
        done = 0
        passed = 0
        if (present(memory)) passed = memory
        n = PART
        do while (done < len(text, int64))
            n = min(n, len(text, int64) - done)
            sent = system_call(51, handle, transfer(c_loc(text), 0_int64) + done, n, passed, AT_ONCE)
            if (sent == NOT_YET) then
                ! A part may fit where the whole one does not
                if (n > 1) n = n / 2
                if (n > 1) cycle
                e = NET_LATE
                if (deadline >= 0 .and. time_steady() >= deadline) return
                call sleep_fortos(MILLISECOND)
                n = PART
                cycle
            end if
            e = CLOSED
            if (sent < 0) return
            done = done + sent
            passed = 0
        end do
        e = 0
    end function net_send

    integer(c_int) function net_receive(handle, buffer, deadline, got) result(e)
        integer(int64), intent(in) :: handle, deadline
        character(*), intent(inout), target :: buffer
        integer(int64), intent(inout) :: got
        e = NET_LATE
        if (.not. has_come(handle, deadline)) return
        got = system_call(52, handle, transfer(c_loc(buffer), 0_int64), len(buffer, int64), 0_int64, AT_ONCE)
        e = 0
        if (got >= 0) return
        got = 0
        e = CLOSED
    end function net_receive

    integer(c_int) function net_open_datagrams(address, group, port, handle, actual_port, family) result(e)
        character(*), intent(in) :: address, group
        integer, intent(in) :: port
        integer(int64), intent(inout) :: handle
        integer, intent(inout) :: actual_port, family
        e = MISSING
    end function net_open_datagrams

    integer(c_int) function net_send_to(handle, family, host, port, text, deadline) result(e)
        integer(int64), intent(in) :: handle, deadline
        integer, intent(in) :: family, port
        character(*), intent(in) :: host, text
        e = MISSING
    end function net_send_to

    integer(c_int) function net_receive_from(handle, buffer, deadline, got, host, port) result(e)
        integer(int64), intent(in) :: handle, deadline
        character(*), intent(inout) :: buffer, host
        integer(int64), intent(inout) :: got
        integer, intent(inout) :: port
        buffer = ''
        e = MISSING
    end function net_receive_from

    integer(c_int) function net_finish(handle) result(e)
        integer(int64), intent(in) :: handle
        e = 0
    end function net_finish

    integer(c_int) function net_close(handle) result(e)
        integer(int64), intent(in) :: handle
        e = 0
        if (system_call(53, handle) /= 0) e = CLOSED
    end function net_close
#endif
end module fortstd_network_fortos
