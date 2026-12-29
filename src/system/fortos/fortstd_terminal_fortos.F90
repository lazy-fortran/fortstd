module fortstd_terminal_fortos
#ifdef FORTSTD_FORTOS
    !! Console terminal on FortOS (operations 17 look and 2 write).
    use iso_c_binding, only: c_int, c_loc
    use iso_fortran_env, only: int64
    use fortstd_terminal_types
    implicit none
    private

    public :: term_open, term_close, term_size, term_write, term_read

    interface
        subroutine fortrt_system_call(number, a, b, c, d, e, f, result)
            import :: int64
            integer(int64), intent(in) :: number, a, b, c, d, e, f
            integer(int64), intent(out) :: result
        end subroutine fortrt_system_call
    end interface

contains

    integer(c_int) function term_open(terminal) result(e)
        type(terminal_t), intent(inout) :: terminal
        terminal%input = 1
        terminal%output = 2
        e = 0
    end function term_open

    integer(c_int) function term_close(terminal) result(e)
        type(terminal_t), intent(in) :: terminal
        e = 0
    end function term_close

    integer(c_int) function term_size(terminal, size) result(e)
        type(terminal_t), intent(in) :: terminal
        type(terminal_size_t), intent(inout) :: size
        size%columns = 80
        size%rows = 25
        e = 0
    end function term_size

    integer(c_int) function term_write(terminal, text) result(e)
        type(terminal_t), intent(in) :: terminal
        character(*), intent(in), target :: text
        integer(int64) :: r
        call fortrt_system_call(2_int64, terminal%output, transfer(c_loc(text), 0_int64), &
            len(text, int64), 0_int64, 0_int64, 0_int64, r)
        e = 0
    end function term_write

    integer(c_int) function term_read(terminal, limit, text, resized) result(e)
        type(terminal_t), intent(in) :: terminal
        integer(int64), intent(in) :: limit
        character(len=:), allocatable, intent(inout) :: text
        logical, intent(inout) :: resized
        integer(int64) :: b
        resized = .false.
        call fortrt_system_call(17_int64, terminal%input, 0_int64, 0_int64, 0_int64, 0_int64, 0_int64, b)
        if (b >= 0) then
            text = achar(int(b))
        else
            text = ''
        end if
        e = 0
    end function term_read
#endif
end module fortstd_terminal_fortos
