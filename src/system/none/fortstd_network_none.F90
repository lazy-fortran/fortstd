#ifdef FORTSTD_WEB
#define FORTSTD_NO_NETWORK
#endif
#ifndef FORTSTD_POSIX
#ifndef FORTSTD_WINDOWS
#ifndef FORTSTD_FORTOS
#define FORTSTD_NO_NETWORK
#endif
#endif
#endif
module fortstd_network_none
#ifdef FORTSTD_NO_NETWORK
    !! Systems without connections, such as the browser.
    use iso_c_binding, only: c_int
    use iso_fortran_env, only: int64
    implicit none
    private

    public :: net_connect_local, net_listen_local, net_partner
    public :: net_connect, net_listen, net_accept, net_send, net_receive, net_finish, net_close

    public :: net_open_datagrams, net_send_to, net_receive_from

    integer(c_int), parameter :: MISSING = 1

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
        character(*), intent(in) :: name
        integer(int64), intent(in) :: deadline
        integer(int64), intent(inout) :: handle
        e = MISSING
    end function net_connect_local

    integer(c_int) function net_listen_local(name, handle) result(e)
        character(*), intent(in) :: name
        integer(int64), intent(inout) :: handle
        e = MISSING
    end function net_listen_local

    integer(c_int) function net_partner(handle, name) result(e)
        integer(int64), intent(in) :: handle
        character(len=:), allocatable, intent(inout) :: name
        e = MISSING
    end function net_partner

    integer(c_int) function net_accept(listener, deadline, handle) result(e)
        integer(int64), intent(in) :: listener, deadline
        integer(int64), intent(inout) :: handle
        e = MISSING
    end function net_accept

    integer(c_int) function net_send(handle, text, deadline) result(e)
        integer(int64), intent(in) :: handle, deadline
        character(*), intent(in) :: text
        e = MISSING
    end function net_send

    integer(c_int) function net_receive(handle, buffer, deadline, got) result(e)
        integer(int64), intent(in) :: handle, deadline
        character(*), intent(inout) :: buffer
        integer(int64), intent(inout) :: got
        e = MISSING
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
        e = MISSING
    end function net_finish

    integer(c_int) function net_close(handle) result(e)
        integer(int64), intent(in) :: handle
        e = MISSING
    end function net_close
#endif
end module fortstd_network_none
