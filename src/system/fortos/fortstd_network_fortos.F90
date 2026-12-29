module fortstd_network_fortos
#ifdef FORTSTD_FORTOS
    !! Local connections and queues on FortOS (kernel operations 51..53, 57..58).
    use iso_c_binding, only: c_int, c_loc
    use iso_fortran_env, only: int64
    implicit none
    private

    public :: net_connect_local, net_listen_local
    public :: net_connect, net_listen, net_accept, net_send, net_receive, net_finish, net_close
    public :: net_open_datagrams, net_send_to, net_receive_from

    integer(c_int), parameter :: MISSING = 1, BUSY = 11, CLOSED = 32

    interface
        subroutine fortrt_system_call(number, a, b, c, d, e, f, result)
            import :: int64
            integer(int64), intent(in) :: number, a, b, c, d, e, f
            integer(int64), intent(out) :: result
        end subroutine fortrt_system_call
    end interface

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
        integer(int64) :: r
        call fortrt_system_call(58_int64, 5_int64, transfer(c_loc(name), 0_int64), &
            len(name, int64), 0_int64, 0_int64, 0_int64, r)
        if (r < 16) then
            e = MISSING
            return
        end if
        handle = r
        e = 0
    end function net_connect_local

    integer(c_int) function net_listen_local(name, handle) result(e)
        character(*), intent(in), target :: name
        integer(int64), intent(inout) :: handle
        integer(int64) :: r
        call fortrt_system_call(57_int64, 5_int64, transfer(c_loc(name), 0_int64), &
            len(name, int64), 0_int64, 0_int64, 0_int64, r)
        if (r < 16) then
            e = MISSING
            return
        end if
        handle = r
        e = 0
    end function net_listen_local

    integer(c_int) function net_accept(listener, deadline, handle) result(e)
        integer(int64), intent(in) :: listener, deadline
        integer(int64), intent(inout) :: handle
        integer(int64), target :: recvh(1)
        character(len=1), target :: dummy(1)
        integer(int64) :: r, flags
        recvh(1) = 0
        flags = merge(1_int64, 0_int64, deadline == 0)
        call fortrt_system_call(52_int64, listener, transfer(c_loc(dummy), 0_int64), 0_int64, &
            transfer(c_loc(recvh), 0_int64), flags, 0_int64, r)
        if (r == -2) then
            e = BUSY
            return
        end if
        if (recvh(1) < 16) then
            e = CLOSED
            return
        end if
        handle = recvh(1)
        e = 0
    end function net_accept

    integer(c_int) function net_send(handle, text, deadline) result(e)
        integer(int64), intent(in) :: handle, deadline
        character(*), intent(in), target :: text
        integer(int64) :: r, done, chunk, flags
        done = 0
        flags = merge(1_int64, 0_int64, deadline == 0)
        do while (done < len(text, int64))
            chunk = min(len(text, int64) - done, 65536_int64)
            call fortrt_system_call(51_int64, handle, transfer(c_loc(text), 0_int64) + done, &
                chunk, 0_int64, flags, 0_int64, r)
            if (r == -2) then
                e = BUSY
                return
            else if (r < 0) then
                e = CLOSED
                return
            end if
            done = done + r
        end do
        e = 0
    end function net_send

    integer(c_int) function net_receive(handle, buffer, deadline, got) result(e)
        integer(int64), intent(in) :: handle, deadline
        character(*), intent(inout), target :: buffer
        integer(int64), intent(inout) :: got
        integer(int64) :: r, flags
        flags = merge(1_int64, 0_int64, deadline == 0)
        call fortrt_system_call(52_int64, handle, transfer(c_loc(buffer), 0_int64), &
            len(buffer, int64), 0_int64, flags, 0_int64, r)
        if (r == -2) then
            got = 0
            e = BUSY
            return
        else if (r < 0) then
            got = 0
            e = CLOSED
            return
        end if
        got = r
        e = 0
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
        e = MISSING
    end function net_receive_from

    integer(c_int) function net_finish(handle) result(e)
        integer(int64), intent(in) :: handle
        e = 0
    end function net_finish

    integer(c_int) function net_close(handle) result(e)
        integer(int64), intent(in) :: handle
        integer(int64) :: r
        call fortrt_system_call(53_int64, handle, 0_int64, 0_int64, 0_int64, 0_int64, 0_int64, r)
        e = 0
    end function net_close
#endif
end module fortstd_network_fortos
