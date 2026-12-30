#ifdef FORTSTD_WEB
#define FORTSTD_NO_SERVICE
#endif
#ifndef FORTSTD_POSIX
#ifndef FORTSTD_WINDOWS
#define FORTSTD_NO_SERVICE
#endif
#endif
module fortstd_service_none
#ifdef FORTSTD_NO_SERVICE
    !! Systems that start no programs by themselves.
    use iso_c_binding, only: c_int
    use fortstd_service_types
    implicit none
    private

    public :: host_service_begin, host_service_tell, host_service_end
    public :: host_service_install, host_service_remove, host_service_switch, host_service_state

    integer(c_int), parameter :: MISSING = 1

contains

    integer(c_int) function host_service_begin(name, is_service) result(e)
        character(*), intent(in) :: name
        logical, intent(out) :: is_service
        is_service = .false.
        e = 0
    end function host_service_begin

    subroutine host_service_tell(is_ready, text)
        logical, intent(in) :: is_ready
        character(*), intent(in) :: text
    end subroutine host_service_tell

    subroutine host_service_end(code)
        integer, intent(in) :: code
    end subroutine host_service_end

    integer(c_int) function host_service_install(service, command) result(e)
        type(service_t), intent(in) :: service
        character(*), intent(in) :: command
        e = MISSING
    end function host_service_install

    integer(c_int) function host_service_remove(name) result(e)
        character(*), intent(in) :: name
        e = MISSING
    end function host_service_remove

    integer(c_int) function host_service_switch(name, on, patience) result(e)
        character(*), intent(in) :: name
        logical, intent(in) :: on
        integer, intent(in) :: patience
        e = MISSING
    end function host_service_switch

    integer(c_int) function host_service_state(name, state) result(e)
        character(*), intent(in) :: name
        integer, intent(out) :: state
        state = SERVICE_MISSING
        e = MISSING
    end function host_service_state
#endif
end module fortstd_service_none
