#ifdef FORTSTD_WEB
#define FORTSTD_NO_READY
#endif
#ifndef FORTSTD_POSIX
#ifndef FORTSTD_WINDOWS
#define FORTSTD_NO_READY
#endif
#endif
module fortstd_ready_none
#ifdef FORTSTD_NO_READY
    !! Systems without connections to other computers, such as the browser and,
    !! so far, FortOS.
    use iso_c_binding, only: c_int
    use iso_fortran_env, only: int64
    use fortstd_network_types, only: NET_UNSAID
    use fortstd_ready_types
    use fortstd_string, only: string_list_t
    implicit none
    private

    public :: ready_make, ready_put, ready_drop, ready_take, ready_signal, ready_destroy
    public :: net_connect_begin, net_connect_end, net_send_now, net_receive_now, net_addresses, net_partner_address, &
        net_allow

contains

    integer(c_int) function ready_make(ready) result(e)
        type(ready_t), intent(inout) :: ready
        e = NET_UNSAID
    end function ready_make

    integer(c_int) function ready_put(ready, handle, tag, reads, writes, is_new) result(e)
        type(ready_t), intent(in) :: ready
        integer(int64), intent(in) :: handle, tag
        logical, intent(in) :: reads, writes, is_new
        e = NET_UNSAID
    end function ready_put

    integer(c_int) function ready_drop(ready, handle) result(e)
        type(ready_t), intent(in) :: ready
        integer(int64), intent(in) :: handle
        e = NET_UNSAID
    end function ready_drop

    integer(c_int) function ready_take(ready, events, n, deadline) result(e)
        type(ready_t), intent(in) :: ready
        type(ready_event_t), intent(inout) :: events(:)
        integer, intent(out) :: n
        integer(int64), intent(in) :: deadline
        n = 0
        e = NET_UNSAID
    end function ready_take

    integer(c_int) function ready_signal(ready) result(e)
        type(ready_t), intent(in) :: ready
        e = NET_UNSAID
    end function ready_signal

    subroutine ready_destroy(ready)
        type(ready_t), intent(inout) :: ready
    end subroutine ready_destroy

    integer(c_int) function net_connect_begin(address, port, handle) result(e)
        character(*), intent(in) :: address
        integer, intent(in) :: port
        integer(int64), intent(inout) :: handle
        e = NET_UNSAID
    end function net_connect_begin

    integer(c_int) function net_connect_end(handle) result(e)
        integer(int64), intent(in) :: handle
        e = NET_UNSAID
    end function net_connect_end

    integer(c_int) function net_send_now(handle, text, sent) result(e)
        integer(int64), intent(in) :: handle
        character(*), intent(in) :: text
        integer(int64), intent(out) :: sent
        sent = 0
        e = NET_UNSAID
    end function net_send_now

    integer(c_int) function net_receive_now(handle, buffer, got) result(e)
        integer(int64), intent(in) :: handle
        character(*), intent(inout) :: buffer
        integer(int64), intent(out) :: got
        got = 0
        e = NET_UNSAID
    end function net_receive_now

    integer(c_int) function net_addresses(host, list) result(e)
        character(*), intent(in) :: host
        type(string_list_t), intent(inout) :: list
        e = NET_UNSAID
    end function net_addresses

    integer(c_int) function net_partner_address(handle, text) result(e)
        integer(int64), intent(in) :: handle
        character(len=:), allocatable, intent(out) :: text
        text = ''
        e = NET_UNSAID
    end function net_partner_address

    integer(c_int) function net_allow(count) result(e)
        integer(int64), intent(in) :: count
        e = NET_UNSAID
    end function net_allow
#endif
end module fortstd_ready_none
