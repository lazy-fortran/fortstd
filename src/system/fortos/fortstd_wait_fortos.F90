module fortstd_wait_fortos
#ifdef FORTSTD_FORTOS
    use iso_c_binding, only: c_loc
    use iso_fortran_env, only: int64
    implicit none
    private
    public :: sleep_fortos

    integer(int64), parameter :: TICK = 10000000_int64

    interface
        subroutine fortrt_system_call(number, a, b, c, d, e, f, result)
            import :: int64
            integer(int64), intent(in) :: number, a, b, c, d, e, f
            integer(int64), intent(out) :: result
        end subroutine fortrt_system_call
    end interface

contains

    subroutine sleep_fortos(time)
        integer(int64), intent(in) :: time
        integer(int64), target :: unused
        integer(int64) :: ticks, result
        ! The first clock tick may come before a full tick has elapsed.
        ticks = 2 + (time - 1) / TICK
        call fortrt_system_call(59_int64, 5_int64, transfer(c_loc(unused), 0_int64), &
            0_int64, ticks, 0_int64, 0_int64, result)
    end subroutine sleep_fortos
#endif
end module fortstd_wait_fortos
